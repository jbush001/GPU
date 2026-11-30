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
import chisel3.simulator.scalatest.ChiselSim
import java.awt.image.BufferedImage
import java.io.FileInputStream
import javax.imageio.ImageIO
import org.scalatest.funsuite.AnyFunSuite
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer
import scala.sys.process.{Process, ProcessLogger}
import shader._

class SimTop(implicit val cfg: GpuConfig) extends Module {
  val io = IO(new Bundle {
    val dap = new DirectAccessPort
    val writeVertexParam = Flipped(Valid(new Bundle{
      val column = UInt(cfg.vpmColumnIndexBits.W)
      val value = Vec(cfg.shaderVectorLanes, UInt(32.W))
    }))

    val axiSubordinate = Flipped(new Axi4LiteIO)
  })

  val gpu = Module(new Gpu)
  val memory = Module(new SimAxiMemory(0x4000))

  io.axiSubordinate <> gpu.io.axiSubordinate
  gpu.io.writeVertexParam <> io.writeVertexParam
  gpu.io.axiManager <> memory.io
  memory.dap <> io.dap
}

class RenderTests extends AnyFunSuite with ChiselSim with TestHelpers {
  implicit val cfg: GpuConfig = GpuConfig()

  val commandProgram = assembleCommandProgram()

  object CommandId {
    val Nop = 0
    val Flush = 1
    val LoadShaderState = 2
    val Halt = 3
    val SetTileOffset = 4
    val ClearTile = 5
    val DrawTriangles = 6
  }

  test("texture") {
    simulate(new SimTop()) { dut =>
      val asm = new ShaderAssembler()
      asm
        // Compute s
        .move(128, SpecialReg.Lambda0)
        .rInst(OpCode.Mulf, 128, SpecialReg.Varying, 128) // dQ1 * lambda0
        .move(129, SpecialReg.Lambda1)
        .rInst(OpCode.Mulf, 129, SpecialReg.Varying, 129) // dQ2 * lambda1
        .rInst(OpCode.Addf, 128, 128, 129) // (dQ1 * lambda0) + (dQ2 * lambda1)
        .rInst(OpCode.Addf, SpecialReg.TexelS, SpecialReg.Varying, 128) // (dQ1 * lambda0) + (dQ2 * lambda1) + Q0

        // Compute t
        // The last instruction will kick off the texture fetch
        .move(128, SpecialReg.Lambda0)
        .rInst(OpCode.Mulf, 128, SpecialReg.Varying, 128) // dQ1 * lambda0
        .move(129, SpecialReg.Lambda1)
        .rInst(OpCode.Mulf, 129, SpecialReg.Varying, 129) // dQ2 * lambda1
        .rInst(OpCode.Addf, 128, 128, 129) // (dQ1 * lambda0) + (dQ2 * lambda1)
        .rInst(OpCode.Addf, SpecialReg.TexelT, SpecialReg.Varying, 128) // (dQ1 * lambda0) + (dQ2 * lambda1) + Q0

        // Read back texture data, store in output registers
        .move(SpecialReg.OutputR, SpecialReg.TexelR) // red
        .move(SpecialReg.OutputG, SpecialReg.TexelG) // green
        .move(SpecialReg.OutputB, SpecialReg.TexelB) // blue
        .move(SpecialReg.OutputA, SpecialReg.Const1_0f) // alpha = 1.0
        .halt()
      val fragmentShaderBin = asm.finish()

      val vertices = Seq(
        (-0.375f, 0.921875f, 0.6f),
        (-0.921875f, -0.953125f, 0.2f),
        (0.875f, -0.953125f, 0.2f),
        (0.375f, 0.921875f, 0.6f)
      )
      val varyings: Seq[Seq[Float]] = Seq(
        Seq(0.0f, 0.0f),
        Seq(0.0f, 1.0f),
        Seq(1.0f, 1.0f),
        Seq(1.0f, 0.0f)
      )

      runRenderTest(dut, fragmentShaderBin, vertices, varyings, Seq(0, 1, 2, 0, 2, 3))
    }
  }

  test("intersecting triangles") {
    simulate(new SimTop()) { dut =>
      val asm = new ShaderAssembler()
      asm
        .move(SpecialReg.Const1_0f, SpecialReg.Varying)
        .move(SpecialReg.Const1_0f, SpecialReg.Varying)
        .move(SpecialReg.OutputR, SpecialReg.Varying)
        .move(SpecialReg.Const1_0f, SpecialReg.Varying)
        .move(SpecialReg.Const1_0f, SpecialReg.Varying)
        .move(SpecialReg.OutputG, SpecialReg.Varying)
        .move(SpecialReg.OutputA, SpecialReg.Const1_0f)
        .halt()
      val fragmentShaderBin = asm.finish()
      val vertices = Seq(
        (-0.9375f, 0.625f, 0.1f),
        (0.0f, -0.9375f, 0.9f),
        (0.9375f, 0.9375f, 0.1f),

        (0.0f, 0.9375f, 0.9f),
        (-0.9375f, -0.625f, 0.3f),
        (0.9375f, -0.9375f, 0.1f),
      )

      val varyings: Seq[Seq[Float]] = Seq(
        Seq(0.0f, 0.9f),
        Seq(0.0f, 0.9f),
        Seq(0.0f, 0.9f),
        Seq(0.9f, 0.0f),
        Seq(0.9f, 0.0f),
        Seq(0.9f, 0.0f),
      )

      runRenderTest(dut, fragmentShaderBin, vertices, varyings, Seq(0, 1, 2, 3, 4, 5))
    }
  }

  def runRenderTest(dut: SimTop, programBytes: Seq[Long], vertices: Seq[(Float, Float, Float)],
                    varyings: Seq[Seq[Float]], indices: Seq[Int]): Unit = {
    val imageData = renderBuffer(dut, programBytes, vertices, varyings, indices)
    val reference = loadReferenceImage(getReferenceImageName())
    reference match {
      case Some(ref) =>
        // Compare the rendered image with the reference image
        if (!imageData.sameElements(ref)) {
          writeOutputImage("output.png", 128, imageData)
          fail("Rendered image does not match reference image")
        }
      case None =>
        writeOutputImage("output.png", 128, imageData)
        fail(s"No reference image available ${getReferenceImageName()}, writing output image.")
    }
  }

  def renderBuffer(dut: SimTop, programBytes: Seq[Long], vertices: Seq[(Float, Float, Float)],
    varyings: Seq[Seq[Float]], indices: Seq[Int]): Array[Int] = {
    // Copy shader into memory
    SimMemAccess.write(dut.clock, dut.io.dap, 0, programBytes)

    loadCommandProgram(dut, commandProgram)

    enqueueCommandWord(CommandId.LoadShaderState)
    enqueueCommandWord(0) // Shader address is 0 for this test.
    enqueueCommandWord(0)
    enqueueCommandWord(varyings.head.length)

    enqueueCommandWord(CommandId.ClearTile)

    val fbSize = 128
    val framebufferAddress = 0x1000

    // In the real configuration, we'd submit indices and the hardware would
    // take care of fetching and shading vertices. That hardware isn't
    // implemented yet, so this prepopulates parameter memory and passes memory
    // pointers into the draw commands.

    var nextVertexRow = 0
    var nextVertexColumn = 0

    // This is a shadow of what parameter memory will contain.
    val paramMemory = Array.fill(cfg.shaderVectorLanes, cfg.vpmColumns)(0)

    for (tileRow <- 0 until fbSize / cfg.tileSizePixels) {
      for (tileColumn <- 0 until fbSize / cfg.tileSizePixels) {
        enqueueCommandWord(CommandId.SetTileOffset)
        enqueueCommandWord(((tileColumn * cfg.tileSizePixels) << 16)
          | (tileRow * cfg.tileSizePixels))

        val numTriangles = indices.length / 3
        enqueueCommandWord(CommandId.DrawTriangles)
        enqueueCommandWord(numTriangles)

        for (triangleIndex <- 0 until numTriangles) {
          val triangleIndices = (0 until 3).map(i => indices(triangleIndex * 3 + i))
          val triangleVerts = triangleIndices.map(i => vertices(i))
          val triangleVaryings = triangleIndices.map(i => varyings(i))
          for (((x, y, w), vi) <- triangleVerts.zipWithIndex) {
            enqueueCommandWord(nextVertexColumn * cfg.shaderVectorLanes + nextVertexRow)
            val screenX = (((x + 1.0f) * fbSize * 0.5f).toInt) & 0xffff
            val screenY = (((1.0f - y) * fbSize * 0.5f).toInt) & 0xffff
            paramMemory(nextVertexRow)(nextVertexColumn) = (screenX << 16) | screenY
            paramMemory(nextVertexRow)(nextVertexColumn + 1) = (
              java.lang.Float.floatToRawIntBits(1.0f / w))
            for ((value, index) <- triangleVaryings(vi).zipWithIndex) {
              paramMemory(nextVertexRow)(nextVertexColumn + index + 2) =
                java.lang.Float.floatToRawIntBits(value)
            }

            nextVertexRow += 1
            if (nextVertexRow == cfg.shaderVectorLanes) {
              nextVertexRow = 0
              nextVertexColumn += 2 + varyings.head.length
            }
          }
        }

        val tileAddress = framebufferAddress + ((fbSize * cfg.tileSizePixels * tileRow) +
            (cfg.tileSizePixels * tileColumn)) * 4
        enqueueCommandWord(CommandId.Flush)
        enqueueCommandWord(tileAddress)
        enqueueCommandWord(0)
        enqueueCommandWord(fbSize * 4)
      }
    }

    if (nextVertexRow > 0) {
      nextVertexColumn += 2 + varyings.head.length
    }

    // Writes as columns in vertex parameter memory.
    dut.io.writeVertexParam.valid.poke(true.B)
    for (col <- 0 until nextVertexColumn) {
      dut.io.writeVertexParam.bits.column.poke(col)
      for (row <- 0 until cfg.shaderVectorLanes) {
        dut.io.writeVertexParam.bits.value(row).poke(paramMemory(row)(col))
      }

      dut.clock.step()
    }

    dut.io.writeVertexParam.valid.poke(false.B)

    submitCommands(dut)
    SimMemAccess.read(dut.clock, dut.io.dap, framebufferAddress, fbSize * fbSize / 2)
      .flatMap(word => Seq(word.toInt | 0xff000000, (word >>> 32).toInt | 0xff000000))
      .toArray
  }

  // @note: This will write a .lst file (assembly listing, useful for debugging) into
  // build/chiselsim/RenderTests
  def assembleCommandProgram(): Seq[BigInt] = {
    val sourcePath = Paths.get("hardware/test/resources/render_command_program.s")
    val outputDir = implementation.getDirectory
    val hexPath = outputDir.resolve("render_command_program.hex")

    val output = new StringBuilder
    val logger = ProcessLogger(
      line => output.append(line).append('\n'),
      line => output.append(line).append('\n')
    )

    val cmd = Seq(
      "python3",
      "tools/assemble-command.py",
      sourcePath.toString,
      "--output-dir",
      outputDir.toString
    )

    val exitCode = Process(cmd).!(logger)
    if (exitCode != 0) {
      fail(s"Assembler failed with exit code $exitCode:\n$output")
    }

    Files.readAllLines(hexPath).toArray.toSeq.map(_.toString).map(BigInt(_, 16))
  }

  var commandBufferBase = 0x12000L
  var commandWords = ArrayBuffer.empty[Int]

  def loadCommandProgram(dut: SimTop, program: Seq[BigInt]): Unit = {
    for (word <- program) {
      writeHostRegister(dut, GpuHostRegisters.LoadProgram, word.toLong)
    }

    // Start with an empty command buffer: begin (Scratchpad0) == end (Scratchpad1)
    writeHostRegister(dut, GpuHostRegisters.Scratchpad0, commandBufferBase)
    writeHostRegister(dut, GpuHostRegisters.Scratchpad1, commandBufferBase)
    writeHostRegister(dut, GpuHostRegisters.HaltCommandProcessor, 0L)
  }

  def enqueueCommandWord(word: Long): Unit = {
    commandWords += word.toInt
  }

  def submitCommands(dut: SimTop): Unit = {
    // Combine 32 bit words into 64-bit writes
    if (commandWords.length % 2 == 0) {
      commandWords += CommandId.Nop // Pad out so halt will be the last word in the buffer.
    }

    commandWords += CommandId.Halt

    val words64: Seq[Long] = (0 until commandWords.length by 2).map { i =>
      (commandWords(i).toLong & 0xffffffffL) | ((commandWords(i + 1).toLong & 0xffffffffL) << 32)
    }

    SimMemAccess.write(dut.clock, dut.io.dap, commandBufferBase, words64)
    val commandBufferEnd = commandBufferBase + words64.length * 8
    writeHostRegister(dut, GpuHostRegisters.Scratchpad1, commandBufferEnd)
    while (readHostRegister(dut, GpuHostRegisters.Scratchpad0) != commandBufferEnd) {
      dut.clock.step()
    }

    commandWords.clear()

    // Note: doesn't wrap
    commandBufferBase = commandBufferEnd
  }

  def readHostRegister(dut: SimTop, address: Long): Long = {
    dut.io.axiSubordinate.readData.ready.poke(true)
    dut.io.axiSubordinate.readRequest.valid.poke(true)
    dut.io.axiSubordinate.readRequest.bits.address.poke(address)
    dut.clock.step()
    dut.io.axiSubordinate.readRequest.valid.poke(false)
    val value = dut.io.axiSubordinate.readData.bits.data.peek().litValue.toLong
    dut.clock.step()
    value
  }

  def writeHostRegister(dut: SimTop, address: Long, value: Long): Unit = {
    dut.io.axiSubordinate.writeResponse.ready.poke(true)
    dut.io.axiSubordinate.writeRequest.valid.poke(true)
    dut.io.axiSubordinate.writeRequest.bits.address.poke(address)
    dut.io.axiSubordinate.writeData.valid.poke(true)
    dut.io.axiSubordinate.writeData.bits.data.poke(value)
    dut.clock.step()
    dut.io.axiSubordinate.writeRequest.valid.poke(false)
    dut.io.axiSubordinate.writeData.valid.poke(false)
  }

  def getReferenceImageName(): String = {
    "hardware/test/resources/" + implementation.getDirectory.getFileName.toString + ".png"
  }

  def loadReferenceImage(name: String): Option[Array[Int]] = {
    if (!new java.io.File(name).exists()) {
      return None
    }

    val inputStream = new FileInputStream(name)
    val bufferedImage: BufferedImage = ImageIO.read(inputStream)
    val width = bufferedImage.getWidth
    val height = bufferedImage.getHeight
    val pixels = new Array[Int](width * height)
    bufferedImage.getRGB(0, 0, width, height, pixels, 0, width)
    Some(pixels)
  }

  def writeOutputImage(fileName: String, fbSize: Int, fbData: Array[Int]): Unit = {
    // Write an image file
    val canvas = new BufferedImage(fbSize, fbSize, BufferedImage.TYPE_INT_ARGB)
    canvas.setRGB(0, 0, fbSize, fbSize, fbData.toArray, 0, fbSize)
    val outputFile = implementation.getDirectory.resolve(fileName).toFile
    ImageIO.write(canvas, "png", outputFile)
    println(s"wrote output file to ${outputFile.getAbsolutePath}")
  }
}
