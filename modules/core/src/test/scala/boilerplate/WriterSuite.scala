/*
 * Copyright (c) 2025, 2026 Boilerplate contributors.
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */
package boilerplate

import java.util.concurrent.atomic.AtomicReference

import boilerplate.codec.Malformed

class WriterSuite extends munit.FunSuite:
  private val floats = List(0.0f, -0.0f, Float.MinPositiveValue, Float.MaxValue, Float.PositiveInfinity, Float.NegativeInfinity, 1.5f)
  private val doubles = List(0.0, -0.0, Double.MinPositiveValue, Double.MaxValue, Double.NegativeInfinity, -2.25)
  private val longs = List(Long.MinValue, -1L, 0L, Long.MaxValue)
  private val ints = List(Int.MinValue, -1, 0, Int.MaxValue)
  private val shorts = List(Short.MinValue, (-1).toShort, 0.toShort, Short.MaxValue)

  private def floatBits(f: Float) = java.lang.Float.floatToRawIntBits(f)
  private def doubleBits(d: Double) = java.lang.Double.doubleToRawLongBits(d)

  test("every scalar written in both byte orders reads back with its bits"):
    val layout = Writer.build(0) { w =>
      floats.foreach { f => w.writeBE[Float](f); w.writeLE[Float](f) }
      doubles.foreach { d => w.writeBE[Double](d); w.writeLE[Double](d) }
      longs.foreach { l => w.writeBE[Long](l); w.writeLE[Long](l) }
      ints.foreach { i => w.writeBE[Int](i); w.writeLE[Int](i) }
      shorts.foreach { s => w.writeBE[Short](s); w.writeLE[Short](s) }
    }
    val read = layout.flatMap(v =>
      Reader.parse(v) { r =>
        val fs = floats.map(_ => (floatBits(r.readBE[Float]()), floatBits(r.readLE[Float]())))
        val ds = doubles.map(_ => (doubleBits(r.readBE[Double]()), doubleBits(r.readLE[Double]())))
        val ls = longs.map(_ => (r.readBE[Long](), r.readLE[Long]()))
        val is = ints.map(_ => (r.readBE[Int](), r.readLE[Int]()))
        val ss = shorts.map(_ => (r.readBE[Short](), r.readLE[Short]()))
        r.end()
        (fs, ds, ls, is, ss)
      }
    )
    assertEquals(
      read,
      Right(
        (
          floats.map(f => (floatBits(f), floatBits(f))),
          doubles.map(d => (doubleBits(d), doubleBits(d))),
          longs.map(l => (l, l)),
          ints.map(i => (i, i)),
          shorts.map(s => (s, s))
        )
      )
    )

  test("a writer lays its scalars out as Slice's own writers do"):
    val viaWriter = Writer.build { w => w.writeBE[Int](0x01020304); w.writeLE[Double](1.5); w.u8(0x1ff) }
    val byHand = Slice.of(new Array[Byte](13))
    byHand.writeBE[Int](0, 0x01020304)
    byHand.writeLE[Double](4, 1.5)
    byHand(12) = 0xff.toByte
    assertEquals(viaWriter.map(_.toArray.toList), Right(byHand.toArray.toList))

  test("a length kept with reserve is filled at its offset; text is UTF-8 and returns its byte count"):
    val built = Writer.build { w =>
      val at = w.reserve(2)
      val n = w.text("hé€")
      w.writeBE[Short](at, n.toShort)
      w.bytes(Slice.of(Array[Byte](7, 8)))
      val tail = w.reserve(4)
      w.writeLE[Int](tail, w.position)
    }
    val read = built.flatMap(v =>
      Reader.parse(v) { r =>
        val n = r.readBE[Short]()
        val s = r.text(n)
        val b = r.bytes(2).toArray.toList
        val p = r.readLE[Int]()
        r.end()
        (n, s, b, p)
      }
    )
    assertEquals(read, Right((6.toShort, "hé€", List[Byte](7, 8), 14)))

  test("an unpaired surrogate ends the build with Malformed naming its index"):
    val built = Writer.build { w => w.u8(1); val _ = w.text("a\ud800") }
    assertEquals(built.left.map(_.getMessage), Left("unpaired surrogate at index 1"))
    assert(built.left.exists {
      case _: Malformed => true
      case _            => false
    })

  test("a write at an offset past the bytes written raises"):
    val raised = intercept[IllegalArgumentException](Writer.build { w => w.u8(1); w.writeBE[Int](0, 7) })
    assertEquals(raised.getMessage, "write past the bytes written")
    val _ = intercept[IllegalArgumentException](Writer.build(w => w.writeLE[Short](-1, 7.toShort)))

  test("a negative reserve or capacity raises"):
    val _ = intercept[IllegalArgumentException](Writer.build { w =>
      val _ = w.reserve(-1)
    })
    val _ = intercept[IllegalArgumentException](Writer.build(-1)(_.u8(1)))

  test("memory grows from no capacity through 1 MiB, every byte in place"):
    val built = Writer.build(0)(w => (0 until (1 << 20)).foreach(i => w.u8(i * 7)))
    assertEquals(built.map(_.length), Right(1 << 20))
    assertEquals(built.map(v => (0 until v.length).filterNot(i => v(i) == (i * 7).toByte).take(1).toList), Right(Nil))

  test("a write through the writer after its build leaves the bytes handed over as they are"):
    val kept = new AtomicReference[Option[Writer]](None)
    val out = Writer.build { w => kept.set(Some(w)); w.writeBE[Int](0x11223344) }
    kept.get.foreach { w =>
      w.writeBE[Int](0x55555555)
      w.writeBE[Int](0, 0)
    }
    assertEquals(out.map(_.toArray.toList), Right(List[Byte](0x11, 0x22, 0x33, 0x44)))

  test("a writer kept past its build raises an ordinary defect on text it cannot encode"):
    val kept = new AtomicReference[Option[Writer]](None)
    val _ = Writer.build(w => kept.set(Some(w)))
    val raised = intercept[IllegalStateException](kept.get.map(_.text("\ud800")))
    assert(raised.getMessage.nn.contains("outside its Writer.build"), raised.getMessage)

  test("NaN payloads keep their bits through Slice and through a writer and a reader, in both byte orders"):
    val v = Slice.of(new Array[Byte](8))
    // Each payload's bits through Slice, then through a writer and a reader; 0 where the two disagree.
    def float(bits: Int): Int =
      val f = java.lang.Float.intBitsToFloat(bits)
      v.writeBE[Float](0, f)
      val viaSlice = floatBits(v.readBE[Float](0))
      val viaRw =
        Writer.build { w => w.writeLE[Float](f); w.writeBE[Float](f) }.flatMap(w => Reader.parse(w)(r => (r.readLE[Float](), r.readBE[Float]())))
      if viaRw.map((le, be) => (floatBits(le), floatBits(be))) == Right((viaSlice, viaSlice)) then viaSlice else 0
    def double(bits: Long): Long =
      val d = java.lang.Double.longBitsToDouble(bits)
      v.writeLE[Double](0, d)
      val viaSlice = doubleBits(v.readLE[Double](0))
      val viaRw = Writer
        .build { w => w.writeLE[Double](d); w.writeBE[Double](d) }
        .flatMap(w => Reader.parse(w)(r => (r.readLE[Double](), r.readBE[Double]())))
      if viaRw.map((le, be) => (doubleBits(le), doubleBits(be))) == Right((viaSlice, viaSlice)) then viaSlice else 0L
    // Payloads parsed at run time, as a program's come from bytes: Scala Native's release optimiser folds a
    // signalling NaN written as a literal, and the two paths then see different bits.
    val quiet = List("7fc00001", "ffc00002", "7fc00000").map(java.lang.Integer.parseUnsignedInt(_, 16))
    assertEquals(quiet.map(float), quiet)
    val signalling = java.lang.Integer.parseUnsignedInt("7f800001", 16)
    assertEquals(float(signalling), if FloatConversion.keepsSignallingNaN then signalling else 0x7fc00001)
    val wide = List("7ff8000000000001", "7ff0000000000001", "fff8000000000002").map(java.lang.Long.parseUnsignedLong(_, 16))
    assertEquals(wide.map(double), wide)

  test("the bytes built are the caller's to write"):
    val built: Either[Malformed | SliceError.TooLong, Slice[Write]] = Writer.build(_.u8(1))
    built.foreach(_(0) = 2)
    assertEquals(built.map(_(0)), Right(2.toByte))
end WriterSuite
