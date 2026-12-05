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

/** Copies data from the [[TileBuffer]] on-chip SRAM to external memory via
  * the memory interface.
  */
class TileWriter(implicit cfg: GpuConfig) extends Module {
  val io = IO(new Bundle {
    val writePort = new MemWritePort
    val writebackData = Flipped(Decoupled(new Bundle {
      val depth = Float32()
      val color = Color()
    }))
    val controlRegWrite = Flipped(Valid(new ControlRegWrite))
    val done = Output(Bool())
  })

  val pixelsPerWord = cfg.busDataBits / 32
  val wordsPerRow = cfg.tileSizePixels / pixelsPerWord

  val outputAddressReg = Reg(Vec(cfg.busAddressBits / 32, UInt(32.W)))
  val outputStrideReg = Reg(UInt(32.W))
  val writeStart = WireInit(false.B)
  val clearStart = WireInit(false.B)

  when (io.controlRegWrite.valid) {
    switch(io.controlRegWrite.bits.address) {
      is (ControlRegIndex.TileWritebackAddressL) {
        outputAddressReg(0) := io.controlRegWrite.bits.data
      }
      is (ControlRegIndex.TileWritebackAddressH) {
        outputAddressReg(1) := io.controlRegWrite.bits.data
      }
      is (ControlRegIndex.TileWritebackStride) {
        outputStrideReg := io.controlRegWrite.bits.data
      }
      is (ControlRegIndex.TileWritebackStart) {
        writeStart := true.B
      }
      is (ControlRegIndex.TileClearStart) {
        clearStart := true.B
      }
    }
  }

  object State extends ChiselEnum {
    val Idle, IssueBurst, WriteData, Clear = Value
  }

  val stateReg = RegInit(State.Idle)
  val rowReg = Reg(UInt(log2Ceil(cfg.tileSizePixels).W))
  val wordReg = Reg(UInt(log2Ceil(wordsPerRow).W)) // count of words written in current row.
  val burstAddressReg = Reg(UInt(cfg.busAddressBits.W))
  val activeStrideReg = Reg(UInt(32.W))
  val clearCountReg = Reg(UInt(log2Ceil(cfg.totalTilePixels).W))
  val upsizer = Module(new DecoupledUpsizer)

  io.writePort.burst.valid := stateReg === State.IssueBurst
  io.writePort.burst.bits.address := burstAddressReg
  io.writePort.burst.bits.length := (wordsPerRow - 1).U
  val writing = stateReg === State.WriteData

  // XXX: using the upsizer like this is an inefficient way to handle this,
  // since it only uses half the clock speed, during which it occupies
  // the bus. There should be probably be a burst FIFO here.
  upsizer.io.narrow.valid := io.writebackData.valid && writing
  upsizer.io.narrow.bits := io.writebackData.bits.color.toArgb32
  io.writebackData.ready := stateReg === State.Clear ||
    (writing && upsizer.io.narrow.ready)
  io.writePort.data <> upsizer.io.wide
  io.done := stateReg === State.Idle

  switch (stateReg) {
    is (State.Idle) {
      when (writeStart) {
        assert(outputAddressReg.asUInt(2, 0) === 0.U,
          "TileWriter output address must be 8-byte aligned")
        assert(outputStrideReg(2, 0) === 0.U,
          "TileWriter output stride must be 8-byte aligned")
        assert(outputStrideReg >= (cfg.tileSizePixels * 4).U,
          "TileWriter output stride must fit a complete tile row")
        rowReg := 0.U
        burstAddressReg := outputAddressReg.asUInt
        activeStrideReg := outputStrideReg
        stateReg := State.IssueBurst
      }.elsewhen (clearStart) {
        clearCountReg := 0.U
        stateReg := State.Clear
      }
    }
    is (State.IssueBurst) {
      wordReg := 0.U
      stateReg := State.WriteData
    }
    is (State.WriteData) {
      when (io.writePort.data.fire) {
        when (wordReg === (wordsPerRow - 1).U) {
          when (rowReg === (cfg.tileSizePixels - 1).U) {
            stateReg := State.Idle
          }.otherwise {
            rowReg := rowReg + 1.U
            burstAddressReg := burstAddressReg + activeStrideReg
            stateReg := State.IssueBurst
          }
        }.otherwise {
          wordReg := wordReg + 1.U
        }
      }
    }
    is (State.Clear) {
      when (io.writebackData.fire) {
        when (clearCountReg === (cfg.totalTilePixels - 1).U) {
          stateReg := State.Idle
        }.otherwise {
          clearCountReg := clearCountReg + 1.U
        }
      }
    }
  }

  when (stateReg =/= State.Idle) {
    assert(!writeStart && !clearStart, "TileWriter started while another operation is active")
  }
}

class DecoupledUpsizer(implicit val cfg: GpuConfig) extends Module {
  val io = IO(new Bundle {
    val narrow = Flipped(Decoupled(UInt(32.W)))
    val wide = Decoupled(UInt(cfg.busDataBits.W))
  })

  val lowReg = Reg(UInt(32.W))
  val hasLowReg = RegInit(false.B)

  io.narrow.ready := !hasLowReg || io.wide.ready

  io.wide.valid := hasLowReg && io.narrow.valid
  io.wide.bits := io.narrow.bits ## lowReg

  when(io.narrow.fire) {
    when(hasLowReg) {
      hasLowReg := false.B
    }.otherwise {
      lowReg := io.narrow.bits
      hasLowReg := true.B
    }
  }
}
