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

object ControlRegisterIndex {
  val width = 8

  val ClearColor          = 0.U
  val ClearDepth          = 1.U
  val TileWriteFlags      = 2.U
  val FragmentShaderAddrL = 4.U
  val FragmentShaderAddrH = 5.U
  val NumVaryings         = 6.U
  val TileOffsetX         = 7.U
  val TileOffsetY         = 8.U
  val TileWriteAddressL   = 9.U
  val TileWriteAddressH   = 10.U
  val TileWriteStride     = 11.U // bytes between the start of two adjacent rows
  val TileWriteStart      = 12.U
  val TileClearStart      = 13.U
  val VertexVpmAddr       = 14.U
  val Fence               = 15.U
  val AttrBase            = 32.U // Each entry is 16 bytes, up to 16 entries (32-96)
}

/** This is driven by the CommandProcessor and fans out to all of the functional
  * units in the pipeline to control them.
  */
class ControlBus extends Bundle {
  val regWrite = Valid(new Bundle {
    val address = UInt(ControlRegisterIndex.width.W)
    val data = UInt(32.W)
  })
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
  *
  * @note Loads must insert one cycle delay slot before the value can be used.
  */
class CommandProcessor(implicit cfg: GpuConfig) extends Module {
  val io = IO(new Bundle {
    val memReadPort = new MemReadPort
    val controlBus = new ControlBus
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

  val dmaStartAddressReg = RegInit(VecInit.fill(cfg.busAddressBits / 32)(0.U(32.W)))
  dma.io.startTransfer.bits.startAddress := dmaStartAddressReg.asUInt

  // The register specifies the number of 64-bit bus transfers minus one.
  dma.io.startTransfer.bits.length := pipeline.io.mmio.regWrite.bits.data(5, 0)

  pipeline.io.halt := io.halt
  pipeline.io.loadProgram := io.loadProgram
  val mmioAddr = pipeline.io.mmio.regWrite.bits.address
  io.controlBus.regWrite.bits.address := mmioAddr(ControlRegisterIndex.width - 1, 0)
  io.controlBus.regWrite.bits.data := pipeline.io.mmio.regWrite.bits.data
  io.controlBus.regWrite.valid := false.B
  dma.io.startTransfer.valid := false.B
  io.writeScratchpad.valid := false.B
  io.writeScratchpad.bits.addr := (mmioAddr(1, 0))
  io.writeScratchpad.bits.data := pipeline.io.mmio.regWrite.bits.data

  when (pipeline.io.mmio.regWrite.valid) {
    // MMIO writes
    when (mmioAddr(31, 8) === 0xffffff.U) {
      io.controlBus.regWrite.valid := true.B
    }.otherwise {
      switch (mmioAddr) {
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

  io.readScratchpadAddr := mmioAddr(1, 0)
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
 * @todo Break large transfers into smaller bursts for efficiency. The DMA can
 *  intelligently perform read ahead.
 * @todo Add a second channel (with associated registers) to support indirect
 *  buffers.
 */
class CpDma(implicit cfg: GpuConfig) extends Module {
  val io = IO(new Bundle {
    val memReadPort = new MemReadPort
    val startTransfer = Flipped(Valid(new Bundle {
      val startAddress = UInt(cfg.busAddressBits.W)
      val length = UInt(6.W)
    }))

    val dmaData = Decoupled(UInt(32.W))
  })

  // @note This is a pretty large FIFO because it has to accommodate the largest case
  // command buffer from our test program. This will be reworked.
  val readFifo = Queue(io.memReadPort.data, entries = 64)
  val downsizer = Module(new DecoupledDownsizer)
  downsizer.io.wide <> readFifo
  io.dmaData <> downsizer.io.narrow

  // If the FIFO is not empty, don't start a new burst.
  assert(!(io.startTransfer.valid && readFifo.valid), "Cannot start a new DMA transfer while the read FIFO is not empty")
  io.memReadPort.burst.valid := io.startTransfer.valid && !readFifo.valid
  io.memReadPort.burst.bits.address := io.startTransfer.bits.startAddress
  io.memReadPort.burst.bits.length := io.startTransfer.bits.length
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

// Note: we've chosen an encoding where arithmetic instrutions
// that have an immediate operand have the high bit set, and
// the immediate and register forms of instructions have the same
// four low bits. This basically makes immediate forms free
// in terms of decoder hardware.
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
  val BZ     = 10.U
  val BNZ    = 11.U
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
  val MOVEI  = 29.U
  val JAL    = 30.U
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
      CpOpcode.SLLI, CpOpcode.SRLI, CpOpcode.MOVEI,
      CpOpcode.MOVEHI).contains(opcode)

    def isLoad: Bool = opcode === CpOpcode.LW
    def isCall: Bool = VecInit(CpOpcode.JAL, CpOpcode.JALR).contains(opcode)
  }

  val intMem = SyncReadMem(memorySize, UInt(dataWidth.W), SyncReadMem.Undefined)
  val registerFileReg = Reg(Vec(numRegisters, UInt(dataWidth.W)))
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
  val writebackIndex = Wire(UInt(log2Up(numRegisters).W))
  val writebackData = WireInit(0.U(dataWidth.W))
  val writebackValid = WireInit(false.B)

  def bypassOperand(regIndex: UInt, regData: UInt): UInt = {
    Mux(writebackValid && writebackIndex === regIndex, writebackData, regData)
  }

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
  val ifInstruction = intMem.read(ifNextPc).asTypeOf(new Instruction)
  pcReg := ifNextPc

  ///////////////////////////////////////////////////////////////////
  // Stage 2: Instruction decode/register fetch
  ///////////////////////////////////////////////////////////////////
  val idValidReg = RegNext(ifValidReg && !branchTaken, init = false.B)
  val idPcReg = RegNext(pcReg)
  val idInstructionReg = RegNext(ifInstruction)
  val idOperand1Reg = RegNext(bypassOperand(ifInstruction.rs1, registerFileReg(ifInstruction.rs1)))
  val idOperand2Reg = RegNext(bypassOperand(ifInstruction.rs2, registerFileReg(ifInstruction.rs2)))
  when (writebackValid) {
    registerFileReg(writebackIndex) := writebackData
  }

  // r0 is hardwired to zero. By assigning this last, CIRCT will optimize all
  // r0 storage and logic away.
  registerFileReg(0) := 0.U

  ///////////////////////////////////////////////////////////////////
  // Stage 3: Execute/data memory access
  ///////////////////////////////////////////////////////////////////
  branchPc := idInstructionReg.imm.asUInt(intAddressWidth - 1, 0)
  val exAluOp1 = bypassOperand(idInstructionReg.rs1, idOperand1Reg)
  val exAluOp2 = Mux(idInstructionReg.isImmediate,
    idInstructionReg.getExtendedImm,
    bypassOperand(idInstructionReg.rs2, idOperand2Reg)
  )

  val exMemoryAddress = exAluOp1 + idInstructionReg.getExtendedImm
  val addrIsMmio = exMemoryAddress(31, intAddressWidth).orR
  io.mmio.regWrite.bits.address := exMemoryAddress
  io.mmio.regWrite.bits.data := exAluOp2
  io.mmio.regWrite.valid := false.B
  io.mmio.regReadAddr.bits := exMemoryAddress
  io.mmio.regReadAddr.valid := false.B

  val exAluResult = WireInit(0.U(dataWidth.W))
  val exWritebackMmio = WireInit(false.B)
  val isLocalStore = WireInit(false.B)
  val isLocalLoad = WireInit(false.B)
  when (idValidReg) {
    switch (idInstructionReg.opcode) {
      is (CpOpcode.AND, CpOpcode.ANDI) { exAluResult := exAluOp1 & exAluOp2 }
      is (CpOpcode.OR, CpOpcode.ORI) { exAluResult := exAluOp1 | exAluOp2 }
      is (CpOpcode.XOR, CpOpcode.XORI) { exAluResult := exAluOp1 ^ exAluOp2 }
      is (CpOpcode.ADD, CpOpcode.ADDI) { exAluResult := exAluOp1 + exAluOp2 }
      is (CpOpcode.SUB, CpOpcode.SUBI) { exAluResult := exAluOp1 - exAluOp2 }
      is (CpOpcode.SLTU, CpOpcode.SLTUI) { exAluResult := (exAluOp1 < exAluOp2).asUInt }
      is (CpOpcode.SLL, CpOpcode.SLLI) { exAluResult := exAluOp1 << exAluOp2(4, 0) }
      is (CpOpcode.SRL, CpOpcode.SRLI) { exAluResult := exAluOp1 >> exAluOp2(4, 0) }
      is (CpOpcode.BEQ) {
        when (exAluOp1 === exAluOp2) {
          branchTaken := true.B
        }
      }
      is (CpOpcode.BNE) {
        when (exAluOp1 =/= exAluOp2) {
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
      }
      is (CpOpcode.MOVEHI) { exAluResult := idInstructionReg.imm.asUInt ## exAluOp1(13, 0) }
      is (CpOpcode.MOVEI) { exAluResult := idInstructionReg.imm.pad(dataWidth).asUInt  }
      is (CpOpcode.JAL) {
        branchTaken := true.B
      }
      is (CpOpcode.JALR) {
        branchTaken := true.B
        branchPc := exMemoryAddress(intAddressWidth - 1, 0)
      }
    }
  }

  // Pipeline read/write report, for local load and stores, as well as for the
  // host to write into instruction memory
  val memWriteEn = (io.halt && io.loadProgram.valid) || isLocalStore
  val exMemoryResult = intMem.readWrite(
    Mux(io.halt, imLoadAddressReg, exMemoryAddress),
    Mux(io.halt, io.loadProgram.bits, exAluOp2),
    isLocalLoad || memWriteEn,
    memWriteEn
  )

  val exValidReg = RegNext(idValidReg, init = false.B)
  val exPcReg = RegNext(idPcReg)
  val exInstructionReg = RegNext(idInstructionReg)
  val exAluResultReg = RegNext(exAluResult)
  val exWritebackMmioReg = RegNext(exWritebackMmio)

  ///////////////////////////////////////////////////////////////////
  // Stage 4: Writeback
  ///////////////////////////////////////////////////////////////////
  writebackIndex := exInstructionReg.rd
  val wbMemLoadResult = Mux(exWritebackMmioReg, io.mmio.regReadData, exMemoryResult)

  writebackValid := exValidReg && (
    exInstructionReg.hasAluResult || exInstructionReg.isLoad || exInstructionReg.isCall
  )

  writebackData := Mux1H(Seq(
    exInstructionReg.hasAluResult -> exAluResultReg,
    exInstructionReg.isLoad       -> wbMemLoadResult,
    exInstructionReg.isCall       -> (exPcReg + 1.U)
  ))

  if (enableTrace) {
    when (writebackValid) {
      printf(cf"${exPcReg}%x: r${writebackIndex} = ${writebackData}%x\n")
    }

    when (io.mmio.regWrite.valid || isLocalStore) {
      printf(cf"${idPcReg}%x: mem[${exMemoryAddress}%x] = ${exAluOp2}%x\n")
    }
  }
}
