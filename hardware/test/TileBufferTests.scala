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
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.funsuite.AnyFunSuite
import scala.collection.mutable.ArrayBuffer
import scala.collection.mutable.Queue
import scala.util.Random

/** Used to compute expected values during simulation */
case class ColorRef(r: Int, g: Int, b: Int, a: Int) {
  def scale(component: Int, scaleFactor: Int): Int = {
    val product = component * scaleFactor
    (((product + (product >> Color.channelBits))
      + (1 << (Color.channelBits - 1))) >> Color.channelBits)
  }

  def blend(incoming: ColorRef): ColorRef = {
    val maxAlpha = (1 << Color.channelBits) - 1
    val oneMinusAlpha = maxAlpha - incoming.a

    val newR = (incoming.r + this.scale(this.r, oneMinusAlpha)).min(maxAlpha)
    val newG = (incoming.g + this.scale(this.g, oneMinusAlpha)).min(maxAlpha)
    val newB = (incoming.b + this.scale(this.b, oneMinusAlpha)).min(maxAlpha)
    val newA = (incoming.a + this.scale(this.a, oneMinusAlpha)).min(maxAlpha)

    ColorRef(newR, newG, newB, newA)
  }

  private def channel8Bit(ch: Int): Int = {
    val rounded = (ch + 2) >> 2
    rounded.min(255)
  }

  // Pack downsampled 8-bit channels into 32-bit ARGB
  def toArgb32: Int = {
    val a8 = channel8Bit(a)
    val r8 = channel8Bit(r)
    val g8 = channel8Bit(g)
    val b8 = channel8Bit(b)

    (a8 << 24) | (r8 << 16) | (g8 << 8) | b8
  }
}

/** For testing, this tracks ground truth for what should be in the buffer.
  */
class TileBufferReference(implicit cfg: GpuConfig) {
  val colors = Array.fill(cfg.totalTilePixels)(ColorRef(0, 0, 0, 0))
  val depths = Array.fill(cfg.totalTilePixels)(0.0f)

  private def rasterIndex(quadX: Int, quadY: Int, pixel: Int): Int = {
    val offset = quadY * cfg.tileSizePixels + quadX
    pixel match {
      case 0 => offset
      case 1 => offset + 1
      case 2 => offset + cfg.tileSizePixels
      case 3 => offset + 1 + cfg.tileSizePixels
    }
  }

  def writeQuad(quadX: Int, quadY: Int, mask: Int,
                newColors: Seq[ColorRef], newDepths: Seq[Float]) = {
    for (pixel <- 0 until 4) {
      if ((mask & (1 << pixel)) != 0) {
        val idx = rasterIndex(quadX, quadY, pixel)
        if (newDepths(pixel) > depths(idx)) {
          colors(idx) = colors(idx).blend(newColors(pixel))
          depths(idx) = newDepths(pixel)
        }
      }
    }
  }

  def checkColor(results: Seq[Int]) = {
    for (y <- 0 until cfg.tileSizePixels) {
      for (x <- 0 until cfg.tileSizePixels) {
        val idx = y * cfg.tileSizePixels + x
        val expected = colors(idx).toArgb32
        assert(results(idx) == expected,
          s"Color mismatch at ($x, $y): got ${Integer.toHexString(results(idx))}, expected ${Integer.toHexString(expected)}")
      }
    }
  }

  def checkDepth(results: Seq[Float]) = {
    for (y <- 0 until cfg.tileSizePixels) {
      for (x <- 0 until cfg.tileSizePixels) {
        val idx = y * cfg.tileSizePixels + x
        val expected = depths(idx)
        assert(results(idx) == expected,
          s"Depth mismatch at ($x, $y): got ${results(idx)}, expected ${expected}")
      }
    }
  }
}

class TileBufferTests extends AnyFunSuite with ChiselSim with TestHelpers {
  implicit val cfg: GpuConfig = GpuConfig()

  def writeControl(dut: TileBuffer, address: UInt, data: UInt): Unit = {
    dut.io.controlRegWrite.bits.address.poke(address)
    dut.io.controlRegWrite.bits.data.poke(data)
    dut.io.controlRegWrite.valid.poke(true)
    dut.clock.step()
    dut.io.controlRegWrite.valid.poke(false)
  }

  def setWriteFlags(dut: TileBuffer, depthWrite: Boolean, depthCheck: Boolean,
    blend: Boolean): Unit = {
    val flags = (if (depthWrite) 1 else 0) |
      (if (depthCheck) 2 else 0) |
      (if (blend) 4 else 0)
    writeControl(dut, ControlRegIndex.TileWritebackFlags, flags.U)
  }

  // Push a quad through the DUT pipeline.
  def writeQuad(dut: TileBuffer, x: Int, y: Int, mask: Int, colors: Seq[ColorRef],
    depths: Seq[Float]) = {

    dut.io.colorQuad.bits.location.poke(x, y)
    for (pixel <- 0 until 4) {
      dut.io.colorQuad.bits.colors(pixel).poke(r = colors(pixel).r, g = colors(pixel).g, b = colors(pixel).b, a = colors(pixel).a)
      dut.io.colorQuad.bits.depths(pixel).poke(depths(pixel))
    }

    dut.io.colorQuad.bits.mask.poke(mask)
    dut.io.colorQuad.valid.poke(true)
    dut.clock.step()
    dut.io.colorQuad.valid.poke(false)
    dut.io.colorQuad.bits.mask.poke(0)
  }

  def convertChannel(value: Int): Int = {
      val rounded = ((value & 0x3ff) + 2) >> 2
      Math.max(0, Math.min(255, rounded))
  }

  /** Read all data out of the tile buffer into a native Scala sequence. */
  def writeback(dut: TileBuffer, select: Int): Either[Seq[Int], Seq[Float]] = {
    writeControl(dut, ControlRegIndex.TileWritebackStart, select.asUInt)
    dut.io.writebackData.ready.poke(false)
    dut.io.writebackData.valid.expect(0)

    val rng = new Random(42)
    val colorResults = ArrayBuffer[Int]()
    val depthResults = ArrayBuffer[Float]()
    var totalRead = 0

    while (totalRead < cfg.totalTilePixels) {
      // Add random delays
      dut.io.writebackData.ready.poke(rng.nextBoolean())
      dut.clock.step()
      if (dut.io.writebackData.valid.peek().litValue.toLong != 0 &&
        dut.io.writebackData.ready.peek().litValue.toLong != 0) {
        if ((select & 3) == RenderBufferId.Depth.litValue) {
          depthResults += dut.io.writebackData.bits.depth.peek()
          totalRead += 1
        } else {
          val channels = dut.io.writebackData.bits.color.channels
          val color = convertChannel(channels(0).peek().litValue.toInt) << 16 |
                      convertChannel(channels(1).peek().litValue.toInt) << 8 |
                      convertChannel(channels(2).peek().litValue.toInt) |
                      convertChannel(channels(3).peek().litValue.toInt) << 24

          colorResults += color
          totalRead += 1
        }
      }
    }

    for (_ <- 0 until 5) {
      dut.clock.step()
      dut.io.writebackData.valid.expect(0)
    }

    if ((select & 3) == RenderBufferId.Depth.litValue.toInt) {
      Right(depthResults.toSeq)
    } else {
      Left(colorResults.toSeq)
    }
  }

  // For test setup, manually force framebuffer to a known state
  def clearBuffers(dut: TileBuffer) = {
    this.writeback(dut, RenderBufferId.Color.litValue.toInt | 4)
    // XXX should test the clear register
  }

  test("alpha blend") {
   simulate(new TileBuffer()) { dut =>
      dut.io.colorQuad.valid.poke(false)
      dut.io.colorQuad.bits.mask.poke(0)

      this.clearBuffers(dut)
      setWriteFlags(dut, depthWrite = true, depthCheck = true, blend = true)

      writeQuad(dut, 0, 0, 0xf,
        Seq(ColorRef(0x3ff, 0, 0x1ff, 0x3ff), ColorRef(0x3ff, 0, 0x1ff, 0x3ff),
        ColorRef(0x3ff, 0, 0x1ff, 0x3ff), ColorRef(0x3ff, 0, 0x1ff, 0x3ff)),
        Seq(0.5f, 0.5f, 0.5f, 0.5f))

      // Writeback pipeline
      dut.clock.step(4)

      // Blend
      writeQuad(dut, 0, 0, 0xf,
        Seq(ColorRef(0, 0, 0, 0), ColorRef(0x1ff, 0x3ff, 0x3ff, 0x3ff),
        ColorRef(0x2ac, 0x334, 0x39c, 0x3ff), ColorRef(0x1ff, 0x1ff, 0x1ff, 0x1ff)),
        Seq(0.75f, 0.75f, 0.75f, 0.75f))

      // Writeback pipeline
      dut.clock.step(4)

      this.writeback(dut, RenderBufferId.Color.litValue.toInt) match {
        case Left(color) =>
          assert(color(0) == 0xffff0080) // Alpha was zero, no change
          assert(color(1) == 0xff80ffff) // Midway
          assert(color(cfg.tileSizePixels) == 0xffabcde7) // Alpha is 1.0, take new value
          assert(color(cfg.tileSizePixels + 1) == 0xffff80c0) // Blend
        case Right(_) => fail("Unexpected depth data")
      }
    }
  }

  test("depth check disable") {
    simulate(new TileBuffer()) { dut =>
      this.clearBuffers(dut)
      dut.io.colorQuad.valid.poke(false)
      setWriteFlags(dut, depthWrite = true, depthCheck = false, blend = true)
      dut.clock.step() // Ensure we are out of reset.

      writeQuad(dut, 0, 0, 0xf,
        Seq(ColorRef(0, 0x1ff, 0x3ff, 0x3ff), ColorRef(0x3ff, 0x3ff, 0x3ff, 0x3ff),
        ColorRef(0x2ac, 0x334, 0x39c, 0x3ff), ColorRef(0, 0x1ff, 0x3ff, 0x3ff)),
        Seq(0.75f, 0.75f, 0.75f, 0.75f))

      // Writeback pixels
      dut.clock.step(4)

      // Depth is greater. If checking was enabled, this will not write, but it's
      // not so they do.
      writeQuad(dut, 0, 0, 0xf,
        Seq(ColorRef(0, 0, 0, 0), ColorRef(0x3ff, 0x3ff, 0x3ff, 0x3ff), ColorRef(0x156, 0x19a, 0x1ce, 0x3ff), ColorRef(0x1ff, 0x1ff, 0x1ff, 0x1ff)),
        Seq(0.5f, 0.5f, 0.5f, 0.5f))

      // Writeback pipeline
      dut.clock.step(4)

      this.writeback(dut, RenderBufferId.Depth.litValue.toInt) match {
        case Right(depth) =>
          assert(depth(0) == 0.5f)
          assert(depth(1) == 0.5f)
          assert(depth(cfg.tileSizePixels) == 0.5f)
          assert(depth(cfg.tileSizePixels + 1) == 0.5f)
        case Left(_) => fail("Unexpected color data")
      }

      // The last pixel written should have won.
      this.writeback(dut, RenderBufferId.Color.litValue.toInt) match {
        case Left(color) =>
          assert(color(0) == 0xff0080ff)
          assert(color(1) == 0xffffffff)
          assert(color(cfg.tileSizePixels) == 0xff566774)
          assert(color(cfg.tileSizePixels + 1) == 0xff80c0ff)
        case Right(_) => fail("Unexpected depth data")
      }
    }
  }

  test("depth write disable") {
    simulate(new TileBuffer()) { dut =>
      this.clearBuffers(dut)

      dut.io.colorQuad.valid.poke(false)
      setWriteFlags(dut, depthWrite = false, depthCheck = true, blend = true)
      dut.clock.step() // Ensure we are out of reset.

      writeQuad(dut, 0, 0, 0xf,
        Seq(ColorRef(0x3ff, 0, 0x154, 0x3ff), ColorRef(0x3ff, 0, 0x176, 0x3ff), ColorRef(0x3ff, 0, 0x198, 0x3ff), ColorRef(0x3ff, 0, 0x1ba, 0x3ff)),
        Seq(0.5f, 0.5f, 0.5f, 0.5f))

      // Writeback pipeline
      dut.clock.step(4)

      // Depth is not written
      this.writeback(dut, RenderBufferId.Depth.litValue.toInt) match {
        case Right(depth) =>
          assert(depth(0) == 0.0f)
          assert(depth(1) == 0.0f)
          assert(depth(cfg.tileSizePixels) == 0.0f)
          assert(depth(cfg.tileSizePixels + 1) == 0.0f)
        case Left(_) => fail("Unexpected color data")
      }

      // Color is written
      this.writeback(dut, RenderBufferId.Color.litValue.toInt) match {
        case Left(color) =>
          assert(color(0) == 0xffff0055)
          assert(color(1) == 0xffff005e)
          assert(color(cfg.tileSizePixels) == 0xffff0066)
          assert(color(cfg.tileSizePixels + 1) == 0xffff006f)
        case Right(_) => fail("Unexpected depth data")
      }
    }
  }

  test("alpha blend disable") {
    simulate(new TileBuffer()) { dut =>
      this.clearBuffers(dut)
      dut.io.colorQuad.valid.poke(false)
      setWriteFlags(dut, depthWrite = true, depthCheck = true, blend = false)
      dut.clock.step() // Ensure we are out of reset.

      writeQuad(dut, 0, 0, 0xf,
        Seq(ColorRef(0x3ff, 0, 0x154, 0x3ff), ColorRef(0x3ff, 0, 0x176, 0x3ff), ColorRef(0x3ff, 0, 0x198, 0x3ff), ColorRef(0x3ff, 0, 0x1ba, 0x3ff)),
        Seq(0.5f, 0.5f, 0.5f, 0.5f))

      // Writeback pipeline
      dut.clock.step(4)

      // All pixels shoudl be written full intensity
      this.writeback(dut, RenderBufferId.Color.litValue.toInt) match {
        case Left(color) =>
          assert(color(0) == 0xffff0055)
          assert(color(1) == 0xffff005e)
          assert(color(cfg.tileSizePixels) == 0xffff0066)
          assert(color(cfg.tileSizePixels + 1) == 0xffff006f)
        case Right(_) => fail("Unexpected depth data")
      }
    }
  }

  test("stress") {
    simulate(new TileBuffer()) { dut =>
      val reference = new TileBufferReference

      this.clearBuffers(dut)

      dut.io.colorQuad.valid.poke(false)
      setWriteFlags(dut, depthWrite = true, depthCheck = true, blend = true)
      dut.clock.step() // Ensure we are out of reset.

      // Perform some random writes (the sequence is fixed because we use a known seed)
      val rng = new Random(42)
      val coordHistory = Queue[(Int, Int)]()
      for (_ <- 0 until 2000) {
        var quadX = 0
        var quadY = 0

        // We can't generate the same quad within 3 cycles, so ensure that doesn't happen.
        var regenerateCoord = true
        while (regenerateCoord) {
          quadX = rng.nextInt(cfg.tileSizePixels) & ~1
          quadY = rng.nextInt(cfg.tileSizePixels) & ~1
          regenerateCoord = coordHistory.contains((quadX, quadY))
        }

        coordHistory.enqueue((quadX, quadY))
        if (coordHistory.size > 2) {
          coordHistory.dequeue()
        }

        val mask = rng.nextInt(0xf)
        val colors = Seq.fill(4) { ColorRef(rng.nextInt(0x3ff), rng.nextInt(0x3ff), rng.nextInt(0x3ff), rng.nextInt(0x3ff)) }
        val depths = Seq.fill(4) { rng.nextFloat() }

        writeQuad(dut, quadX, quadY, mask, colors, depths)
        reference.writeQuad(quadX, quadY, mask, colors, depths)
      }

      // Writeback pipeline
      dut.clock.step(4)

      this.writeback(dut, RenderBufferId.Depth.litValue.toInt) match {
        case Right(depth) => reference.checkDepth(depth)
        case Left(_) => fail("Unexpected color data")
      }
      this.writeback(dut, RenderBufferId.Color.litValue.toInt) match {
        case Left(color) => reference.checkColor(color)
        case Right(_) => fail("Unexpected depth data")
      }
    }
  }
}
