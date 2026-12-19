//
//   Copyright 2026 Jeff Bush
//
//   Licensed under the Apache License, Version 2.0 (the "License");
//   you may not use this file except in compliance with the License.
//   You may obtain a copy of the License at
//
//       http://www.apache.org/licenses/LICENSE-2.0
//
//   Unless required by applicable law or agreed to in writing, software
//   distributed under the License is distributed on an "AS IS" BASIS,
//   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
//   See the License for the specific language governing permissions and
//   limitations under the License.
//

package gpu

import chisel3._
import chisel3.util._

object ControlRegIndex {
  val width = 8

  val ClearColor            = 0.U
  val ClearDepth            = 1.U
  val TileWritebackFlags    = 2.U
  val FragmentShaderAddrL   = 4.U
  val FragmentShaderAddrH   = 5.U
  val NumVaryings           = 6.U
  val TileOffsetX           = 7.U
  val TileOffsetY           = 8.U
  val TileWritebackAddressL = 9.U
  val TileWritebackAddressH = 10.U
  val TileWritebackStride   = 11.U // bytes between the start of two adjacent rows
  val TileWritebackStart    = 12.U
  val TileClearStart        = 13.U
  val VertexVpmAddr         = 14.U
  val Fence                 = 15.U
  val AttrBase              = 32.U // Each entry is 16 bytes, up to 16 entries (32-96)
}

/** This is driven by the CommandProcessor and fans out to all of the functional
  * units in the pipeline to control them.
  */
class ControlRegWrite extends Bundle {
  val address = UInt(ControlRegIndex.width.W)
  val data = UInt(32.W)
}

/** Internal interface between execution pipeline and the memory-mapped I/O
  * subsystem.
  */
class CpMmio extends Bundle {
  val regWrite = Valid(new Bundle {
    val address = UInt(32.W)
    val data    = UInt(32.W)
  })

  val regReadAddr = Valid(UInt(32.W))
  val regReadData = Input(UInt(32.W))
}

/** Interfaces between the host CPU and the GPU.
  * This reads commands from shared memory, and coordinates activity on the GPU
  * pipeline units
  *
  * This contains a small RISC pipeline running firmware that is dynamically
  * loaded from the host. Command packets are variable length, starting with a
  * single byte opcode. These are documented in [[docs/command-format.md]]
  */
class CommandProcessor(implicit cfg: GpuConfig) extends Module {
  val io = IO(new Bundle {
    val memReadPort = new MemReadPort
    val controlRegWrite = Valid(new ControlRegWrite)
    val halt = Input(Bool())
    val loadProgram = Flipped(Valid(UInt(32.W)))
    val tileWriterDone = Input(Bool())
    val triangleSetupReady = Input(Bool())
    val fenceEvent = Input(Bool())

    // To HostInterface
    val readScratchpadAddr = Output(UInt(2.W))
    val readScratchpadData = Input(UInt(32.W))
    val writeScratchpad = Valid(new Bundle {
      val addr = UInt(2.W)
      val data = UInt(32.W)
    })
  })

  /** Internal MMIO registers for the command processor. */
  object RegAddresses {
    val DmaAddrL = 0xfffffe00L.U
    val DmaAddrH = 0xfffffe01L.U
    val DmaLength = 0xfffffe02L.U
    val DmaStatus = 0xfffffe03L.U
    val DmaData = 0xfffffe04L.U
    val PipelineFlags = 0xfffffe05L.U
    val FenceCounter = 0xfffffe06L.U
    val Scratchpad0 = 0xfffffe08L.U
    val Scratchpad1 = 0xfffffe09L.U
    val Scratchpad2 = 0xfffffe0aL.U
    val Scratchpad3 = 0xfffffe0bL.U
  }

  val pipeline = Module(new CpPipeline)
  val dma = Module(new CpDma)
  dma.io.memReadPort <> io.memReadPort

  val dmaStartAddressReg = Reg(Vec(cfg.busAddressBits / 32, UInt(32.W)))
  dma.io.startTransfer.bits.startAddress := dmaStartAddressReg.asUInt

  // The register specifies the number of 64-bit bus transfers minus one.
  dma.io.startTransfer.bits.length := pipeline.io.mmio.regWrite.bits.data(5, 0)

  pipeline.io.halt := io.halt
  pipeline.io.loadProgram := io.loadProgram
  val mmioWriteAddr = pipeline.io.mmio.regWrite.bits.address
  io.controlRegWrite.bits.address := mmioWriteAddr(ControlRegIndex.width - 1, 0)
  io.controlRegWrite.bits.data := pipeline.io.mmio.regWrite.bits.data
  io.controlRegWrite.valid := false.B
  dma.io.startTransfer.valid := false.B
  io.writeScratchpad.valid := false.B
  io.writeScratchpad.bits.addr := mmioWriteAddr(1, 0)
  io.writeScratchpad.bits.data := pipeline.io.mmio.regWrite.bits.data

  when (pipeline.io.mmio.regWrite.valid) {
    // MMIO writes
    when (mmioWriteAddr(31, 8) === 0xffffff.U) {
      io.controlRegWrite.valid := true.B
    }.otherwise {
      switch (mmioWriteAddr) {
        is(RegAddresses.DmaAddrL) {
          dmaStartAddressReg(0) := pipeline.io.mmio.regWrite.bits.data
        }
        is(RegAddresses.DmaAddrH) {
          dmaStartAddressReg(1) := pipeline.io.mmio.regWrite.bits.data
        }
        is(RegAddresses.DmaLength) {
          // A side effect of writing the DMA length is the start of a transfer.
          // The length is hardwired above.
          dma.io.startTransfer.valid := true.B
        }
        is(RegAddresses.Scratchpad0, RegAddresses.Scratchpad1, RegAddresses.Scratchpad2, RegAddresses.Scratchpad3) {
          io.writeScratchpad.valid := true.B
        }
      }
    }
  }

  val fenceCounter = RegInit(0.U(32.W))
  when (io.fenceEvent) {
    fenceCounter := fenceCounter + 1.U
  }

  io.readScratchpadAddr := pipeline.io.mmio.regReadAddr.bits(1, 0)
  val mmioReadResponseReg = Reg(UInt(32.W))
  dma.io.dmaData.ready := false.B
  when (pipeline.io.mmio.regReadAddr.valid) {
    switch (pipeline.io.mmio.regReadAddr.bits) {
      is (RegAddresses.DmaStatus) {
        mmioReadResponseReg := dma.io.dmaData.valid.asUInt
      }
      is (RegAddresses.DmaData) {
        mmioReadResponseReg := dma.io.dmaData.bits
        dma.io.dmaData.ready := true.B
      }
      is (RegAddresses.PipelineFlags) {
        mmioReadResponseReg := Cat(
          io.tileWriterDone,
          io.triangleSetupReady
        )
      }
      is (RegAddresses.FenceCounter) {
        mmioReadResponseReg := fenceCounter
      }
      is (RegAddresses.Scratchpad0, RegAddresses.Scratchpad1, RegAddresses.Scratchpad2, RegAddresses.Scratchpad3) {
        mmioReadResponseReg := io.readScratchpadData
      }
    }
  }

  pipeline.io.mmio.regReadData := mmioReadResponseReg
}

/** Reads data from system memory and provides a Decoupled interface.
 * @todo Add a second channel (with associated registers) to support indirect
 *  buffers.
 */
class CpDma(implicit cfg: GpuConfig) extends Module {
  val io = IO(new Bundle {
    val memReadPort = new MemReadPort
    val startTransfer = Flipped(Valid(new Bundle {
      val startAddress = UInt(cfg.busAddressBits.W)
      val length = UInt(8.W)
    }))

    val dmaData = Decoupled(UInt(32.W))
  })

  val maxBurstLength = 8

  val transferLengthReg = RegInit(0.U(8.W))
  val nextBurstAddrReg = RegInit(0.U(cfg.busAddressBits.W))
  val burstPendingReg = RegInit(false.B)
  val readFifo = Queue(io.memReadPort.data, entries = maxBurstLength)
  val downsizer = Module(new DecoupledDownsizer)
  downsizer.io.wide <> readFifo
  io.dmaData <> downsizer.io.narrow

  val nextBurstLength = Mux(transferLengthReg > maxBurstLength.U,
    maxBurstLength.U,
    transferLengthReg)

  when (io.startTransfer.valid && !readFifo.valid) {
    assert(transferLengthReg === 0.U,
      "DMA transfer started while a transfer is in progress")
    nextBurstAddrReg := io.startTransfer.bits.startAddress
    transferLengthReg := io.startTransfer.bits.length + 1.U
  }.elsewhen (io.memReadPort.burst.fire) {
    nextBurstAddrReg := nextBurstAddrReg + (nextBurstLength * 8.U)
    transferLengthReg := transferLengthReg - nextBurstLength
  }

  // Start a new burst if the FIFO is empty.
  io.memReadPort.burst.valid := !readFifo.valid && transferLengthReg =/= 0.U && !burstPendingReg
  io.memReadPort.burst.bits.address := nextBurstAddrReg
  io.memReadPort.burst.bits.length := nextBurstLength - 1.U

  when (io.memReadPort.data.fire) {
    burstPendingReg := false.B
  }
  when (io.memReadPort.burst.valid) {
    assert(!burstPendingReg, "Starting a new burst while another is pending")
    burstPendingReg := true.B
  }
}

/** Adapts the 64-bit data bus to a 32-bit Decoupled interface. */
class DecoupledDownsizer(implicit cfg: GpuConfig) extends Module {
  val io = IO(new Bundle {
    val wide = Flipped(Decoupled(UInt(cfg.busDataBits.W)))
    val narrow = Decoupled(UInt(32.W))
  })

  val selectUpperReg = RegInit(false.B)

  io.narrow.valid := io.wide.valid
  io.wide.ready := io.narrow.ready && selectUpperReg
  io.narrow.bits := Mux(selectUpperReg, io.wide.bits(63, 32), io.wide.bits(31, 0))
  when(io.narrow.fire) {
    selectUpperReg := !selectUpperReg
  }
}

// Note: In this encoding, arithmetic instrutions that have an immediate operand
// have the same four low bits of the opcode, with just the bit 3 set. This
// simplifies the inferred decoder logic.
object CpOpcode {
  val AND    = 0.U
  val OR     = 1.U
  val XOR    = 2.U
  val ADD    = 3.U
  val SUB    = 4.U
  val SLTU   = 5.U
  val SLL    = 6.U
  val SRL    = 7.U
  val BEQ    = 8.U
  val BNE    = 9.U
  val ANDI   = 16.U
  val ORI    = 17.U
  val XORI   = 18.U
  val ADDI   = 19.U
  val SUBI   = 20.U
  val SLTUI  = 21.U
  val SLLI   = 22.U
  val SRLI   = 23.U
  val LW     = 26.U
  val SW     = 27.U
  val MOVEHI = 28.U
  val JALR   = 31.U
}

/**
  * The command processor pipeline.
  * This is a four-stage RISC Processor.
  */
class CpPipeline extends Module {
  val io = IO(new Bundle {
    // Suspends instruction issue. Any in-flight instructions will run to completion.
    val halt = Input(Bool())

    // Each transfer on this interface will write a word to memory and increment
    // the next load instruction address. `halt`` must be high for this to work,
    // otherwise it will be ignored. The load address is reset to 0 when halt
    // is low.
    val loadProgram = Flipped(Valid(UInt(32.W)))

    // Reads/writes to external memory mapped registers.
    val mmio = new CpMmio
  })

  val enableTrace = false
  val memorySize: Int = 1024 // words
  val dataWidth: Int = 32
  val numRegisters: Int = 8
  val intAddressWidth: Int = log2Up(memorySize)

  class Instruction extends Bundle {
    val imm = SInt(18.W)   // 31-14
    val rs2 = UInt(3.W)    // 13-11
    val rs1 = UInt(3.W)    // 10-8
    val rd = UInt(3.W)     // 7-5
    val opcode = UInt(5.W) // 4-0

    def isImmediate: Bool = VecInit(CpOpcode.ANDI, CpOpcode.ORI,
      CpOpcode.XORI, CpOpcode.ADDI, CpOpcode.SUBI, CpOpcode.SLTUI,
      CpOpcode.SLLI, CpOpcode.SRLI).contains(opcode)

    def getExtendedImm: UInt = imm.pad(dataWidth).asUInt

    def hasAluResult: Bool = VecInit(CpOpcode.AND, CpOpcode.OR,
      CpOpcode.XOR, CpOpcode.ADD, CpOpcode.SUB, CpOpcode.SLTU,
      CpOpcode.SLL, CpOpcode.SRL, CpOpcode.ANDI, CpOpcode.ORI,
      CpOpcode.XORI, CpOpcode.ADDI, CpOpcode.SUBI, CpOpcode.SLTUI,
      CpOpcode.SLLI, CpOpcode.SRLI, CpOpcode.MOVEHI, CpOpcode.JALR).contains(opcode)

    def isLoad: Bool = opcode === CpOpcode.LW
    def isCall: Bool = opcode === CpOpcode.JALR
  }

  val internalMem = SyncReadMem(memorySize, UInt(dataWidth.W), SyncReadMem.Undefined)
  val regFile = Reg(Vec(numRegisters, UInt(dataWidth.W)))
  val pcReg = Reg(UInt(intAddressWidth.W))

  // This logic handles the host loading a program into instruction memory
  val imLoadAddressReg = RegInit(0.U(intAddressWidth.W))
  when (io.halt) {
    when (io.loadProgram.valid) {
      imLoadAddressReg := imLoadAddressReg + 1.U
    }
  }.otherwise {
    imLoadAddressReg := 0.U
  }

  val branchTaken = WireInit(false.B)
  val branchPc = WireInit(0.U(intAddressWidth.W))
  val exAluResult = WireInit(0.U(dataWidth.W))
  val writebackIndex = Wire(UInt(log2Up(numRegisters).W))
  val writebackData = WireInit(0.U(dataWidth.W))
  val writebackValid = WireInit(false.B)

  ///////////////////////////////////////////////////////////////////
  // Stage 1: Instruction fetch
  ///////////////////////////////////////////////////////////////////
  val ifNextPc = WireInit(pcReg + 1.U)
  when (io.halt) {
    ifNextPc := ~0.U(intAddressWidth.W)
  }.elsewhen(branchTaken) {
    ifNextPc := branchPc
  }

  val ifValidReg = RegNext(!io.halt, init = false.B)
  val ifInstruction = internalMem.read(ifNextPc).asTypeOf(new Instruction)
  pcReg := ifNextPc

  ///////////////////////////////////////////////////////////////////
  // Stage 2: Instruction decode/register fetch
  ///////////////////////////////////////////////////////////////////
  val idHasAluResultReg = Reg(Bool())

  def getForwardedOperand(regIndex: UInt): UInt = {
    val result = Wire(UInt(dataWidth.W))
    when (regIndex === 0.U) {
      result := 0.U
    }.elsewhen (idValidReg && idHasAluResultReg && idInstructionReg.rd === regIndex) {
      result := exAluResult
    }.elsewhen (writebackValid && writebackIndex === regIndex) {
      result := writebackData
    }.otherwise {
      result := regFile(regIndex)
    }

    result
  }

  idHasAluResultReg := ifInstruction.hasAluResult
  val idValidReg = RegNext(ifValidReg && !branchTaken, init = false.B)
  val idPcReg = RegNext(pcReg)
  val idInstructionReg = RegNext(ifInstruction)
  val idOperand0Reg = RegNext(getForwardedOperand(ifInstruction.rs1))
  val idOperand1Reg = RegNext(Mux(ifInstruction.isImmediate,
    ifInstruction.getExtendedImm,
    getForwardedOperand(ifInstruction.rs2)
  ))

  when (writebackValid) {
    regFile(writebackIndex) := writebackData
  }

  ///////////////////////////////////////////////////////////////////
  // Stage 3: Execute/data memory access
  ///////////////////////////////////////////////////////////////////
  branchPc := idInstructionReg.imm.asUInt(intAddressWidth - 1, 0)
  val exMemoryAddress = idOperand0Reg + idInstructionReg.getExtendedImm
  val addrIsMmio = exMemoryAddress(31)
  io.mmio.regWrite.bits.address := exMemoryAddress
  io.mmio.regWrite.bits.data := idOperand1Reg
  io.mmio.regWrite.valid := false.B
  io.mmio.regReadAddr.bits := exMemoryAddress
  io.mmio.regReadAddr.valid := false.B

  val exWritebackMmio = WireInit(false.B)
  val isLocalStore = WireInit(false.B)
  val isLocalLoad = WireInit(false.B)
  when (idValidReg) {
    switch (idInstructionReg.opcode) {
      is (CpOpcode.AND, CpOpcode.ANDI) { exAluResult := idOperand0Reg & idOperand1Reg }
      is (CpOpcode.OR, CpOpcode.ORI) { exAluResult := idOperand0Reg | idOperand1Reg }
      is (CpOpcode.XOR, CpOpcode.XORI) { exAluResult := idOperand0Reg ^ idOperand1Reg }
      is (CpOpcode.ADD, CpOpcode.ADDI) { exAluResult := idOperand0Reg + idOperand1Reg }
      is (CpOpcode.SUB, CpOpcode.SUBI) { exAluResult := idOperand0Reg - idOperand1Reg }
      is (CpOpcode.SLTU, CpOpcode.SLTUI) { exAluResult := (idOperand0Reg < idOperand1Reg).asUInt }
      is (CpOpcode.SLL, CpOpcode.SLLI) { exAluResult := idOperand0Reg << idOperand1Reg(4, 0) }
      is (CpOpcode.SRL, CpOpcode.SRLI) { exAluResult := idOperand0Reg >> idOperand1Reg(4, 0) }
      is (CpOpcode.MOVEHI) { exAluResult := idInstructionReg.imm.asUInt ## idOperand0Reg(13, 0) }
      is (CpOpcode.BEQ) {
        when (idOperand0Reg === idOperand1Reg) {
          branchTaken := true.B
        }
      }
      is (CpOpcode.BNE) {
        when (idOperand0Reg =/= idOperand1Reg) {
          branchTaken := true.B
        }
      }
      is (CpOpcode.LW) {
        when (addrIsMmio) {
          io.mmio.regReadAddr.valid := true.B
          exWritebackMmio := true.B
        }.otherwise {
          isLocalLoad := true.B
        }
      }
      is (CpOpcode.SW) {
        when (addrIsMmio) {
          io.mmio.regWrite.valid := true.B
        }.otherwise {
          isLocalStore := true.B
        }

        if (enableTrace) {
          printf(cf"${idPcReg}%x: mem[${exMemoryAddress}%x] = ${idOperand1Reg}%x\n")
        }
      }
      is (CpOpcode.JALR) {
        branchTaken := true.B
        branchPc := exMemoryAddress(intAddressWidth - 1, 0)
        exAluResult := idPcReg + 1.U
      }
    }
  }

  val memWriteEn = (io.halt && io.loadProgram.valid) || isLocalStore

  // Pipeline read/write port, for local load and stores, as well as for the
  // host to write into instruction memory
  val exMemoryResult = internalMem.readWrite(
    Mux(io.halt, imLoadAddressReg, exMemoryAddress),
    Mux(io.halt, io.loadProgram.bits, idOperand1Reg),
    isLocalLoad || memWriteEn,
    memWriteEn
  )

  val exValidReg = RegNext(idValidReg, init = false.B)
  val exPcReg = RegNext(idPcReg)
  val exWritebackMmioReg = RegNext(exWritebackMmio)
  val exInstructionReg = RegNext(idInstructionReg)
  val exAluResultReg = RegNext(exAluResult)

  ///////////////////////////////////////////////////////////////////
  // Stage 4: Writeback
  ///////////////////////////////////////////////////////////////////
  writebackIndex := exInstructionReg.rd
  writebackValid := exValidReg && (
    exInstructionReg.hasAluResult || exInstructionReg.isLoad
  )

  val wbMemLoadResult = Mux(exWritebackMmioReg, io.mmio.regReadData, exMemoryResult)
  writebackData := Mux(exInstructionReg.hasAluResult, exAluResultReg, wbMemLoadResult)

  if (enableTrace) {
    when (writebackValid) {
      printf(cf"${exPcReg}%x: r${writebackIndex} = ${writebackData}%x\n")
    }
  }

  // r0 is hardwired to zero. By assigning this last, CIRCT will optimize all
  // storage and logic for it away.
  regFile(0) := 0.U
}
