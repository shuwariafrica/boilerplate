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
  import WriterSuite.*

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
  private def bytesOf(r: Either[Malformed | SliceError.TooLong, Slice[Write]]): List[Byte] = r.fold(e => fail(e.toString), _.toArray.toList)

  // The memory a writer writes once it has grown past the caller's array.
  private def grown(w: Writer, held: Array[Byte]): Option[Array[Byte]] = if w.buffer eq held then None else Some(w.buffer)

  shapes.foreach { (name, f, size) =>
    test(s"into writes $name into the caller's array, the bytes build writes"):
      val held = Array.fill[Byte](8192)(-1)
      val built = bytesOf(Writer.build(f))
      assertEquals(built.length, size)
      assertEquals(bytesOf(Writer.into(held)(f)), built)
      assertEquals(held.take(size).toList, built)
  }

  test("into grows past the caller's array into fresh memory: the bytes are the build's, the view longer than the array"):
    val (_, req, _) = shapes(1)
    assertEquals(bytesOf(Writer.into(new Array[Byte](8))(req)), bytesOf(Writer.build(req)))

  test("into gives the build's refusal, as build does"):
    assertEquals(Writer
                   .into(new Array[Byte](8)) { w =>
                     val _ = w.text("\uD800")
                   }
                   .left
                   .map(_.getMessage),
                 Left("unpaired surrogate at index 0")
    )

  test("reserve gives zero bytes in the caller's array, whatever it held"):
    val held = Array.fill[Byte](64)(-1)
    assertEquals(bytesOf(Writer.into(held) { w =>
                   val _ = w.reserve(8)
                 }),
                 List.fill[Byte](8)(0)
    )
    assertEquals(held.take(8).toList, List.fill[Byte](8)(0))

  test("a writer f kept writes fresh memory once into has given its bytes: the caller's array is left as written"):
    val held = new Array[Byte](64)
    val kept = new AtomicReference[Option[Writer]](None)
    val built = Writer.into(held) { w => kept.set(Some(w)); w.writeBE[Int](7) }
    kept.get.foreach(k => (0 until 8).foreach(_ => k.u8(0x55)))
    assert(built.isRight)
    assertEquals(held.take(8).toList, List[Byte](0, 0, 0, 7, 0, 0, 0, 0))

  test("a writer a refused build's f kept writes fresh memory: the caller's array is left as it was"):
    val held = new Array[Byte](64)
    val kept = new AtomicReference[Option[Writer]](None)
    val refused = Writer.into(held) { w => kept.set(Some(w)); w.u8(1); val _ = w.text("\uD800") }
    java.util.Arrays.fill(held, 0.toByte)
    kept.get.foreach(k => (0 until 8).foreach(_ => k.u8(0x55)))
    assert(refused.isLeft)
    assertEquals(held.take(8).toList, List.fill[Byte](8)(0))

  test("a writer kept by an f that raises writes fresh memory: the caller's array is left as it was"):
    val held = new Array[Byte](64)
    val kept = new AtomicReference[Option[Writer]](None)
    val _ = intercept[IllegalStateException](Writer.into(held) { w => kept.set(Some(w)); w.u8(1); throw new IllegalStateException("f") }) // scalafix:ok DisableSyntax.throw
    java.util.Arrays.fill(held, 0.toByte)
    kept.get.foreach(k => (0 until 8).foreach(_ => k.u8(0x55)))
    assertEquals(held.take(8).toList, List.fill[Byte](8)(0))

  test("framing a payload built in the same array raises: the header would write over the payload's first bytes"):
    val held = new Array[Byte](64)
    val payload = Writer.into(held)(w => (0 until 12).foreach(i => w.u8(16 + i))).fold(e => fail(e.toString), identity)
    val raised = intercept[IllegalArgumentException](Writer.into(held) { w => w.writeBE[Int](payload.length); w.bytes(payload) })
    assertEquals(raised.getMessage, overwritten)

  test("framing a payload built in the same array raises when the frame grew past the array before the payload"):
    val held = new Array[Byte](64)
    val payload = Writer.into(held)(w => (0 until 12).foreach(i => w.u8(16 + i))).fold(e => fail(e.toString), identity)
    val raised = intercept[IllegalArgumentException](Writer.into(held) { w =>
      w.writeBE[Int](payload.length)
      (0 until 80).foreach(_ => w.u8(0x77))
      w.bytes(payload)
    })
    assertEquals(raised.getMessage, overwritten)

  test("a view of the caller's array starting just where the bytes written end copies whole"):
    val held = new Array[Byte](256)
    (0 until 12).foreach(i => held(4 + i) = (16 + i).toByte)
    assertEquals(bytesOf(Writer.into(held) { w => w.writeBE[Int](12); w.bytes(Slice.of(held, 4, 12)) }), framed)

  test("a view of the caller's array past the bytes written copies whole"):
    val held = new Array[Byte](256)
    (0 until 12).foreach(i => held(100 + i) = (16 + i).toByte)
    assertEquals(bytesOf(Writer.into(held) { w => w.writeBE[Int](12); w.bytes(Slice.of(held, 100, 12)) }), framed)

  test("a view of the caller's array overlapping where it is copied to copies whole, the source as it was"):
    val held = new Array[Byte](64)
    (0 until 12).foreach(i => held(4 + i) = (16 + i).toByte)
    assertEquals(bytesOf(Writer.into(held) { w => w.u8(1); w.u8(2); w.bytes(Slice.of(held, 4, 12)) }),
                 (List(1, 2) ++ (16 until 28)).map(_.toByte)
    )

  test("an empty view of the caller's array, inside the bytes written, copies nothing"):
    val held = new Array[Byte](64)
    // `slice(2, 2)` points into the array; `Slice.of(held, 0, 0)` would be the shared empty view, not the array's.
    assertEquals(bytesOf(Writer.into(held) { w => (1 to 4).foreach(w.u8(_)); w.bytes(Slice.of(held).slice(2, 2)) }), List[Byte](1, 2, 3, 4))

  test("past growth, a view of the caller's array beyond what was written before it grew copies whole"):
    val held = new Array[Byte](64)
    (0 until 10).foreach(i => held(10 + i) = (1 + i).toByte)
    val built = bytesOf(Writer.into(held) { w => w.u8(9); w.bytes(Slice.of(new Array[Byte](100))); w.bytes(Slice.of(held, 10, 10)) })
    assertEquals(built.length, 111)
    assertEquals(built.drop(101), (1 to 10).map(_.toByte).toList)

  test("a frame built in the caller's array by reserving its header and filling it in is the build's frame"):
    val held = new Array[Byte](64)
    assertEquals(bytesOf(Writer.into(held) { w =>
                   val h = w.reserve(4); (0 until 12).foreach(i => w.u8(16 + i)); w.writeBE[Int](h, 12)
                 }),
                 framed
    )

  test("an into on the same array inside f writes over the outer build's bytes"):
    val held = new Array[Byte](64)
    val built = Writer.into(held) { w =>
      (1 to 4).foreach(w.u8(_))
      val _ = Writer.into(held)(i => (0 until 4).foreach(_ => i.u8(0x55)))
      w.u8(9)
    }
    assertEquals(bytesOf(built), List[Byte](0x55, 0x55, 0x55, 0x55, 9))

  test("memory an into build grows through past the caller's array is cleared as it is left"):
    val held = new Array[Byte](8)
    val left = new AtomicReference[Option[Array[Byte]]](None)
    val built = Writer.into(held) { w =>
      (0 until 12).foreach(_ => w.u8(0x11))
      left.set(grown(w, held))
      (0 until 40).foreach(_ => w.u8(0x22))
    }
    assert(built.isRight)
    assert(left.get.exists(m => m.nonEmpty && m.forall(_ == 0)), left.get.map(_.toList).toString)

  test("a refused into build that grew past the caller's array leaves its grown memory cleared"):
    val held = new Array[Byte](8)
    val left = new AtomicReference[Option[Array[Byte]]](None)
    val refused = Writer.into(held) { w =>
      (0 until 12).foreach(_ => w.u8(0x33))
      left.set(grown(w, held))
      val _ = w.text("\uD800")
    }
    assert(refused.isLeft)
    assert(left.get.exists(m => m.nonEmpty && m.forall(_ == 0)), left.get.map(_.toList).toString)

  test("an into build whose f raises after growing past the caller's array leaves its grown memory cleared"):
    val held = new Array[Byte](8)
    val left = new AtomicReference[Option[Array[Byte]]](None)
    val _ = intercept[IllegalStateException](Writer.into(held) { w =>
      (0 until 12).foreach(_ => w.u8(0x44))
      left.set(grown(w, held))
      throw new IllegalStateException("f") // scalafix:ok DisableSyntax.throw
    })
    assert(left.get.exists(m => m.nonEmpty && m.forall(_ == 0)), left.get.map(_.toList).toString)
end WriterSuite

object WriterSuite:
  val frame: Slice[Read] = Slice.of(Array.tabulate[Byte](4096)(i => (i * 31).toByte))
  val request = "q" * 150
  val shapes: List[(String, Writer => Unit, Int)] = List(
    ("an 18-byte key",
     w =>
       w.u8(1); w.writeBE[Long](1234567890123L); val _ = w.text("user-1234")
     ,
     18
    ),
    ("a 166-byte request",
     w =>
       w.writeBE[Int](7); w.writeBE[Int](42); w.writeBE[Long](99L); val _ = w.text(request)
     ,
     166
    ),
    ("a 4,096-byte frame", w => w.bytes(frame), 4096)
  )

  // A length-prefixed frame of 12 bytes, 16 to 27, as Writer.build builds it.
  val framed: List[Byte] = Writer.build { w => w.writeBE[Int](12); (0 until 12).foreach(i => w.u8(16 + i)) }.fold(_ => Nil, _.toArray.toList)

  val overwritten = "a view of bytes this writer has written over: write it in this build, reserving its header, or in other memory"
end WriterSuite
