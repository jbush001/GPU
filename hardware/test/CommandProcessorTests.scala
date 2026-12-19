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

import chisel3.simulator.scalatest.ChiselSim
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import org.scalatest.funsuite.AnyFunSuite
import scala.collection.mutable.ArrayBuffer
import scala.sys.process.{Process, ProcessLogger}

class CommandProcessorTests extends AnyFunSuite with ChiselSim with TestHelpers {
  implicit val cfg: GpuConfig = GpuConfig()

  val CompletionAddress = 255

  case class ControlWrite(address: Int, data: BigInt)

  def assembleProgram(source: String): Seq[BigInt] = {
    val testDir = implementation.getDirectory
    val sourcePath = testDir.resolve("test.s")
    val hexPath = testDir.resolve("test.hex")
    val output = new StringBuilder
    val logger = ProcessLogger(
      line => output.append(line).append('\n'),
      line => output.append(line).append('\n')
    )

    Files.write(sourcePath, source.getBytes(StandardCharsets.UTF_8))
    val exitCode = Process(Seq("python3", "tools/assemble-command.py", sourcePath.toString)).!(logger)
    if (exitCode != 0) {
        fail(s"Assembler failed with exit code $exitCode:\n$output")
    }

    Files.readAllLines(hexPath).toArray.toSeq.map(_.toString).map(BigInt(_, 16))
  }

  def loadProgram(dut: CommandProcessor, program: Seq[BigInt]): Unit = {
    dut.io.halt.poke(true)
    dut.io.loadProgram.valid.poke(true)
    for (instr <- program) {
      dut.io.loadProgram.bits.poke(instr)
      dut.clock.step()
    }
    dut.io.loadProgram.valid.poke(false)
    dut.io.halt.poke(false)
  }

  def runProgram(dut: CommandProcessor, memory: Seq[Int] = Seq()): Seq[ControlWrite] = {
    dut.io.halt.poke(false)
    val writes = ArrayBuffer[ControlWrite]()
    var cycles = 0
    val maxCycles = 5000
    var readBurstActive = false
    var readBurstAddress = 0
    var readBurstCount = 0

    while (cycles < maxCycles) {
      if (dut.io.controlRegWrite.valid.peek().litToBoolean) {
        val writeAddress = dut.io.controlRegWrite.bits.address.peek().litValue.toInt
        if (writeAddress == CompletionAddress) {
          return writes.toSeq
        }

        writes += ControlWrite(
          writeAddress,
          dut.io.controlRegWrite.bits.data.peek().litValue
        )
      }

      if (dut.io.memReadPort.burst.valid.peek().litToBoolean) {
        // Handle memory read burst if needed
        assert(!readBurstActive,
          "New memory read burst started before the previous one completed")
        readBurstActive = true
        dut.io.memReadPort.data.valid.poke(true)
        readBurstCount = dut.io.memReadPort.burst.bits.length.peek().litValue.toInt + 1
        readBurstAddress = dut.io.memReadPort.burst.bits.address.peek().litValue.toInt
      }

      if (readBurstActive) {
        val upper = memory(readBurstAddress + 1).toLong
        val lower = memory(readBurstAddress).toLong & 0xFFFFFFFFL
        dut.io.memReadPort.data.bits.poke((upper << 32) | lower)
        dut.io.memReadPort.data.valid.poke(true)

        if (dut.io.memReadPort.data.ready.peek().litToBoolean) {
          readBurstCount -= 1
          readBurstAddress += 2
          if (readBurstCount == 0) {
            readBurstActive = false
          }
        }
      } else {
        dut.io.memReadPort.data.valid.poke(false)
      }

      dut.clock.step()
      cycles += 1
    }

    fail(s"Command processor timed out after $maxCycles cycles; writes observed: $writes")
  }

  // Exercises conditional branches, local memory loads/stores, forwarding, compares.
  test("bubble sort") {
    simulate(new CommandProcessor) { dut =>
      loadProgram(dut, assembleProgram(
        """
          |; Initialize list
          |           lea r2, data_end
          |
          |; Sort loop
          |outer:     lea r1, data
          |           addi r4, r1, 1
          |           beq r4, r2, sort_done
          |inner:     lw r3, (r1)
          |           lw r4, 1(r1)
          |           sltu r5, r4, r3
          |           bz r5, noswap
          |           ; swap
          |           sw r3, 1(r1)
          |           sw r4, (r1)
          |noswap:    addi r1, r1, 1
          |           addi r4, r1, 1
          |           bne r4, r2, inner
          |           addi r2, r2, -1
          |           b outer
          |sort_done:
          |
          |; Copy out
          |           lea r1, data        ; source pointer
          |           lea r2, data_end    ; end pointer
          |out_loop:  lw r3, (r1)
          |           sw r3, -256(r0)     ; write out
          |           addi r1, r1, 1
          |           bne r1, r2, out_loop
          |           sw r4, -1(r0)       ; Write end reigster
          |data:      .word 17
          |           .word 5
          |           .word 13
          |           .word 8
          |           .word 22
          |           .word 23
          |           .word 7
          |data_end:  .word 0
          |""".stripMargin
      ))

      assert(runProgram(dut) == Seq(
        ControlWrite(0, 5),
        ControlWrite(0, 7),
        ControlWrite(0, 8),
        ControlWrite(0, 13),
        ControlWrite(0, 17),
        ControlWrite(0, 22),
        ControlWrite(0, 23),
      ))
    }
  }

  // Exercises subroutine calls, memory access, arithmetic
  test("fibonacci") {
    simulate(new CommandProcessor) { dut =>
      loadProgram(dut, assembleProgram(
        """
          |           lea r6, stack_top ; Stack pointer
          |           loadi r1, 10
          |           jal r7, fib       ; Call fib(10)
          |           sw r1, -256(r0)   ; return result
          |           sw r1, -1(r0)     ; signal completion
          |
          |; r1 is argument and result. r6 is the pointer to the base of the
          |; current stack frame. r7 holds the return address.
          |fib:       sltui r2, r1, 2
          |           bnz r2, return
          |           addi r6, r6, -3   ; Allocate stack frame
          |           sw r7, (r6)      ; Save return address
          |           sw r1, 1(r6)      ; Save original argument
          |
          |           addi r1, r1, -1
          |           jal r7, fib       ; Call fib(n - 1)
          |           sw r1, 2(r6)      ; Save this return value
          |
          |           lw r1, 1(r6)      ; Restore original argument
          |           addi r1, r1, -2
          |           jal r7, fib       ; Call fib(n - 2)
          |
          |           lw r2, 2(r6)      ; Load first result
          |           add r1, r1, r2    ; Add two results together
          |           lw r7, (r6)       ; restore return address
          |           addi r6, r6, 3    ; Deallocate stack frame
          |return:    jalr r0, r7
          |stack:     .fill 63, 0
          |stack_top: .word 0
          |""".stripMargin
      ))

      assert(runProgram(dut) == Seq(ControlWrite(0, 55)))
    }
  }

  test("bit reverse") {
    simulate(new CommandProcessor) { dut =>
      loadProgram(dut, assembleProgram(
        """
          |           loadi r1, 0xf00d1234
          |           clear r2              ; result
          |           loadi r3, 32          ; loop counter
          |           loadi r4, 1 ; mask
          |loop:      slli r2, r2, 1
          |           and r5, r1, r4
          |           or r2, r2, r5
          |           srli r1, r1, 1
          |           addi r3, r3, -1
          |           bnz r3, loop
          |; Done, report result
          |           sw r2, -256(r0)
          |           sw r2, -1(r0)
          |""".stripMargin
      ))

      assert(runProgram(dut) == Seq(ControlWrite(0, 0x2c48b00f)))
    }
  }

  test("rpn calc") {
    simulate(new CommandProcessor) { dut =>
      loadProgram(dut, assembleProgram(
        """
          |         lea r1, prog
          |         lea r2, stack_top
          | eval:   lw r4, (r1)         ; fetch opcode
          |         addi r1, r1, 1
          |         lw r4, opcode_handler(r4)
          |         jalr r0, r4          ; switch
          |
          | push:   lw r4, (r1)         ; fetch operand
          |         addi r1, r1, 1
          |         sw r4, (r2)
          |         addi r2, r2, 1
          |         b eval
          |
          | add:    lw r4, -2(r2)
          |         lw r5, -1(r2)
          |         add r4, r4, r5
          |         b store
          |
          | sub:    lw r4, -2(r2)
          |         lw r5, -1(r2)
          |         sub r4, r4, r5
          |         ; falls through
          |
          | store:  sw r4, -2(r2)
          |         addi r2, r2, -1
          |         b eval
          |
          | end:    lw r4, -1(r2)
          |         sw r4, -256(r0) ; save result
          |         sw r2, -1(r0) ; terminate
          |
          | opcode_handler: .word end, push, add, sub
          |
          | prog: .word 1, 100,  1, 27,  3,  1, 9,  2,  0
          | stack: .fill 8, 0
          | stack_top: .word 0
          |
          |""".stripMargin
        ))

        assert(runProgram(dut) == Seq(ControlWrite(0, 82))
      )
    }
  }

  // This validates the DMA register interface. The CpDma test below more
  // comprehensively exercises the DMA engine itself.
  test("DMA transfer") {
    simulate(new CommandProcessor) { dut =>
      loadProgram(dut, assembleProgram(
        """
          |             loadi r1, 123
          |             sw r1, -512(r0)   ; DMA base address low
          |             loadi r2, 3
          |             sw r2, -510(r0)   ; Four 8-byte transfers minus one
          |             loadi r2, 8       ; Number of 32-bit words to read
          |read_loop:
          |wait_ready:  lw r1, -509(r0)   ; DMA status
          |             bz r1, wait_ready
          |             lw r1, -508(r0)   ; DMA data
          |             sw r1, -256(r0)   ; store to output
          |             addi r2, r2, -1
          |             bnz r2, read_loop
          |             sw r2, -1(r0)     ; terminate
          |""".stripMargin
      ))

      assert(runProgram(dut, (1000 to 2000).toSeq) == (1123 until 1131).map(x => ControlWrite(0, BigInt(x))))
    }
  }

  test("fence") {
    simulate(new CommandProcessor) { dut =>
      loadProgram(dut, assembleProgram(
        """
          |           lw r1, -506(r0)   ; Fence register
          |           sw r1, -256(r0)   ; Write to output
          |           sw r1, -1(r0)     ; Halt
          |           lw r1, -506(r0)   ; Fence register
          |           sw r1, -256(r0)   ; Write to output
          |           sw r1, -1(r0)     ; Halt
          |""".stripMargin
      ))

      dut.io.fenceEvent.poke(true)
      dut.clock.step()
      dut.io.fenceEvent.poke(false)
      assert(runProgram(dut) == Seq(ControlWrite(0, 1)))
      dut.io.fenceEvent.poke(true)
      dut.clock.step()
      dut.io.fenceEvent.poke(false)
      assert(runProgram(dut) == Seq(ControlWrite(0, 2)))
    }
  }

  test("pipeline flags") {
    simulate(new CommandProcessor) { dut =>
      loadProgram(dut, assembleProgram(
        """
          |           lw r1, -507(r0)   ; Flags register
          |           sw r1, -256(r0)   ; Write to output
          |           sw r1, -1(r0)     ; Halt
          |           lw r1, -507(r0)   ; Flags register
          |           sw r1, -256(r0)   ; Write to output
          |           sw r1, -1(r0)     ; Halt
          |""".stripMargin
      ))

      dut.io.tileWriterDone.poke(true)
      dut.io.triangleSetupReady.poke(false)
      assert(runProgram(dut) == Seq(ControlWrite(0, 2)))
      dut.clock.step()
      dut.io.tileWriterDone.poke(false)
      dut.io.triangleSetupReady.poke(true)
      assert(runProgram(dut) == Seq(ControlWrite(0, 1)))
    }
  }

  test("r0") {
    simulate(new CommandProcessor) { dut =>
      // Ensure r0 is 0 and is never forwarded.
      loadProgram(dut, assembleProgram(
        """
          |           sw r0, -256(r0)   ; Write default r0 to output
          |           addi r0, r0, 1
          |           sw r0, -256(r0)   ; Ensure the add result isn't fowarded
          |           sw r0, -256(r0)   ; Second forwarding branch
          |           sw r0, -256(r0)   ; Ensure r0 is still 0 in register file
          |           sw r0, -1(r0)     ; Halt
          |""".stripMargin
      ))

      assert(runProgram(dut) == Seq.fill(4)(ControlWrite(0, 0)))
    }
  }

  test("CpDma") {
    simulate(new CpDma) { dut =>
      val rng = new scala.util.Random(42)
      val busWords = Seq.fill(32)(BigInt(64, rng))
      val expectedWords = busWords.flatMap(word => Seq(word & 0xffffffffL, word >> 32))

      val baseAddress = 0x1230
      dut.io.startTransfer.bits.startAddress.poke(baseAddress)
      dut.io.startTransfer.bits.length.poke(busWords.size - 1)
      dut.io.startTransfer.valid.poke(true)
      dut.clock.step()
      dut.io.startTransfer.valid.poke(false)

      var burstCount = 0
      var burstAddress = 0
      var received = 0
      var cycles = 0
      while (received < expectedWords.size && cycles < 500) {
        if (dut.io.memReadPort.burst.valid.peek().litToBoolean) {
          // Start a new burst.
          assert(burstCount == 0)
          burstCount = dut.io.memReadPort.burst.bits.length.peek().litValue.toInt + 1
          burstAddress = dut.io.memReadPort.burst.bits.address.peek().litValue.toInt
        }

        if (burstCount > 0) {
          dut.io.memReadPort.data.bits.poke(busWords((burstAddress - baseAddress) / 8))
          dut.io.memReadPort.data.valid.poke(true)
        } else {
          dut.io.memReadPort.data.valid.poke(false)
        }

        val ready = rng.nextBoolean() // Test backpressure by randomly toggling ready signal
        dut.io.dmaData.ready.poke(ready)

        if (burstCount > 0 && dut.io.memReadPort.data.ready.peek().litToBoolean) {
          // Transfer raw data into CpDma
          burstCount -= 1
          burstAddress += 8
        }

        if (ready && dut.io.dmaData.valid.peek().litToBoolean) {
          // Read data out of CpDma
          assert(dut.io.dmaData.bits.peek().litValue == expectedWords(received),
            s"DMA word $received did not match")
          received += 1
        }

        dut.clock.step()
        cycles += 1
      }

      assert(burstCount == 0 && received == expectedWords.size,
        s"DMA timed out after $cycles cycles: remaining burst $burstCount, received $received")
      assert(!dut.io.dmaData.valid.peek().litToBoolean)
    }
  }
}
