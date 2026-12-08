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

import scala.compiletime.testing.typeCheckErrors
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

@extern object SpanStub:
  @name("boilerplate_test_logits")
  def logits(nVocab: CInt): Ptr[Float] = extern

  @name("boilerplate_test_logits_ith")
  def logitsIth(i: CInt): Ptr[Float] | Null = extern

  @name("boilerplate_test_tokenize")
  def tokenize(text: CString, length: CInt, tokens: Ptr[Int], max: CInt): CInt = extern

  @name("boilerplate_test_blob_bind")
  def blobBind(data: Ptr[Byte], bytes: CInt): Unit = extern

  @name("boilerplate_test_blob")
  def blob(): Ptr[Byte] = extern

  @name("boilerplate_test_blob_bytes")
  def blobBytes(): CInt = extern
end SpanStub

class SpanSuite extends munit.FunSuite:
  private val vocabulary = 150000

  // 64 bytes at an 8-byte-aligned address, in an array the suite holds so the collector keeps it.
  private val longs = new Array[Long](8)
  private def aligned(): Slice[Write] = Slice.writable(longs.atUnsafe(0).asInstanceOf[Ptr[Byte]], 64) // scalafix:ok DisableSyntax.asInstanceOf

  private def refused(body: => Any): Boolean =
    try
      val _ = body
      false
    catch case _: IllegalArgumentException => true

  test("a read view reads C's logits in place, and cannot be written"):
    val logits: Span[Float, Read] = Span.of(SpanStub.logits(vocabulary), vocabulary)
    assertEquals(logits.length, vocabulary)
    assertEquals(logits(vocabulary / 3), 1000.0f)
    assert(typeCheckErrors("logits.update(0, 1.0f)").exists(_.message.contains("value update is not a member")))

  test("NULL with a nonzero length is refused; with zero it is the empty view, whose pointer is not null"):
    val _ = SpanStub.logits(vocabulary)
    assert(refused(Span.of(SpanStub.logitsIth(-1), vocabulary)))
    val empty = Span.of(SpanStub.logitsIth(-1), 0)
    assertEquals(empty.length, 0)
    assert(empty.unsafePtr.toLong != 0L)
    assert(Span.of(new Array[Float](0)).unsafePtr.toLong != 0L)

  test("an argmax over the view agrees with one over the raw pointer"):
    val raw = SpanStub.logits(vocabulary)
    val logits = Span.of(raw, vocabulary)
    val viewed = (1 until logits.length).foldLeft(0)((best, i) => if logits(i) > logits(best) then i else best)
    val direct = (1 until vocabulary).foldLeft(0)((best, i) => if raw(i) > raw(best) then i else best)
    assertEquals(viewed, direct)
    assertEquals(viewed, vocabulary / 3)

  test("sub-views index from their own start, and an index past the end is refused"):
    val raw = SpanStub.logits(vocabulary)
    val logits = Span.of(raw, vocabulary)
    assertEquals(logits.drop(vocabulary / 3)(0), 1000.0f)
    assertEquals(logits.slice(1, 4).length, 3)
    assert(refused(logits(vocabulary)))
    assert(refused(logits.take(vocabulary + 1)))
    assert(logits.slice(0, 4).toArray.sameElements(Array(raw(0), raw(1), raw(2), raw(3))))

  test("tokens are written in place into a writable view, grown on the negative return"):
    val text = "hello"
    def tokenize(into: Span[Int, Write]): Int =
      Zone.acquire(z => SpanStub.tokenize(toCString(text)(using z), text.length, into.unsafePtr, into.length))
    val first = Span.of(new Array[Int](2))
    val needed = tokenize(first)
    assertEquals(needed, -5)
    val tokens = Span.of(new Array[Int](-needed))
    assertEquals(tokenize(tokens), 5)
    assertEquals(tokens(0), 'h'.toInt + 1000)
    assertEquals(tokens(4), 'o'.toInt + 1000)
    tokens(0) = 7
    val asRead: Span[Int, Read] = tokens
    assertEquals(asRead(0), 7)

  test("copyInto copies into a writable view and refuses a read destination"):
    val logits = Span.of(SpanStub.logits(vocabulary), vocabulary)
    val dst = Span.of(new Array[Float](4))
    assertEquals(logits.drop(vocabulary / 3).copyInto(dst), 4)
    assertEquals(dst(0), 1000.0f)
    assert(typeCheckErrors("logits.copyInto(logits)").exists(_.message.contains("Required: boilerplate.Span[Float, boilerplate.Write]^")))

  test("Short, Long and Double arrays give writable views"):
    assertEquals(Span.of(Array[Short](1, 2))(1), 2.toShort)
    assertEquals(Span.of(Array(3L))(0), 3L)
    assertEquals(Span.of(Array(0.5))(0), 0.5)

  test("drop and slice past 2^29 floats move the pointer by 2 GiB, without wrapping"):
    val raw = SpanStub.logits(vocabulary)
    val wide = Span.of(raw, Int.MaxValue)
    assertEquals(wide.drop(1 << 29).unsafePtr.toLong - raw.toLong, (1L << 29) * 4)
    assertEquals(wide.slice(1 << 29, (1 << 29) + 1).unsafePtr.toLong - raw.toLong, (1L << 29) * 4)

  test("update and apply past 2^29 floats reach the element at its byte offset, without wrapping"):
    // A real 2 GiB region, of which one page is touched; a machine refusing it fails here by name.
    val region = scala.scalanative.libc.stdlib.malloc(((1L << 31) + 8).toUSize)
    assert(region != null, "a 2 GiB region could not be allocated") // scalafix:ok DisableSyntax.null
    try
      val floats = region.asInstanceOf[Ptr[Float]] // scalafix:ok DisableSyntax.asInstanceOf
      val view = Span.writable(floats, (1 << 29) + 2)
      view((1 << 29) + 1) = 3.5f
      assertEquals(view((1 << 29) + 1), 3.5f)
      assertEquals(!(region + ((1L << 29) + 1) * 4).asInstanceOf[Ptr[Float]], 3.5f) // scalafix:ok DisableSyntax.asInstanceOf
    finally scala.scalanative.libc.stdlib.free(region)
  test("span reads bytes in place as elements, in the host's order"):
    val bytes = aligned()
    List(1.5f, -2.0f, 3.25f, 0.0f).zipWithIndex.foreach((f, i) => bytes.writeLE[Float](i * 4, f))
    val floats = bytes.take(16).span[Float].toOption.get
    assertEquals((0 until 4).map(floats(_)).toList, List(1.5f, -2.0f, 3.25f, 0.0f))
    assertEquals(floats.unsafePtr.toLong, bytes.unsafePtr.toLong)

  test("span refuses a length that is not a whole number of elements"):
    assertEquals(aligned().take(15).span[Float], Left(SliceError.PartialElement(15, 4)))

  test("span refuses a misaligned address, naming the element's alignment"):
    val bytes = aligned()
    assertEquals(bytes.drop(1).take(8).span[Float], Left(SliceError.Misaligned(4)))
    assertEquals(bytes.drop(1).take(8).span[Short], Left(SliceError.Misaligned(2)))
    assertEquals(bytes.drop(4).take(8).span[Long], Left(SliceError.Misaligned(8)))

  test("span over every offset 0 to 15 and length 0 to 32, for each element type, refuses exactly where the rules say"):
    val bytes = aligned()
    def misjudged[A](using tag: Tag[A], scalar: Span.Scalar[A]): List[(Int, Int)] =
      (for off <- 0 until 16; len <- 0 to 32 yield (off, len)).filterNot { (off, len) =>
        val expected =
          if len == 0 then Right(0)
          else if len % tag.size != 0 then Left(SliceError.PartialElement(len, tag.size))
          else if off % tag.alignment != 0 then Left(SliceError.Misaligned(tag.alignment))
          else Right(len / tag.size)
        bytes.slice(off, off + len).span[A].map(_.length) == expected
      }.toList
    assertEquals(List(misjudged[Short], misjudged[Int], misjudged[Float], misjudged[Long], misjudged[Double]), List.fill(5)(Nil))

  test("span keeps the permission: a span of a read view cannot be written"):
    val r: Slice[Read] = aligned()
    assertEquals(r.span[Float].map(_.length), Right(16))
    assert(typeCheckErrors("r.span[Float].map(v => v(0) = 1.0f)").exists(_.message.contains("update")))

  test("span takes only Short, Int, Long, Float and Double elements, whose every bit pattern is a value"):
    val r: Slice[Read] = aligned()
    assertEquals(r.length, 64)
    val rule = "whose every bit pattern is a value"
    assert(typeCheckErrors("r.span[Boolean]").exists(_.message.contains(rule)))
    assert(typeCheckErrors("r.span[Ptr[Byte]]").exists(_.message.contains(rule)))

  test("bytes sees a span's memory as bytes with the span's permission, no copy"):
    val a = Array(1.5f, 2.5f)
    val w: Slice[Write] = Span.of(a).bytes
    w.writeLE[Float](4, 7.0f)
    assertEquals((w.length, w.readLE[Float](0), a(1)), (8, 1.5f, 7.0f))
    val r: Span[Float, Read] = Span.of(a)
    assertEquals(r.bytes.length, 8)
    assert(typeCheckErrors("r.bytes(0) = 1").exists(_.message.contains("update")))

  test("span then bytes then span is the same memory and the same values, over 1,000 seeded random vectors"):
    val random = new java.util.Random(7)
    val differing = (1 to 1000).filterNot { _ =>
      val a = Array.fill(1 + random.nextInt(512))(random.nextFloat())
      val s = Span.of(a)
      s.bytes.span[Float].exists(b => b.unsafePtr.toLong == s.unsafePtr.toLong && b.length == a.length && a.indices.forall(i => b(i) == a(i)))
    }
    assertEquals(differing.toList, Nil)

  test("the empty view and the empty span convert to each other"):
    assertEquals(Slice.empty.span[Double].map(_.length), Right(0))
    assertEquals(Span.empty[Float].bytes.length, 0)

  test("bytes refuses a span past Int.MaxValue bytes"):
    val wide = Span.of[Float](new Array[Long](1).atUnsafe(0).asInstanceOf[Ptr[Float]], 600000000) // scalafix:ok DisableSyntax.asInstanceOf
    assertEquals(intercept[IllegalArgumentException](wide.bytes).getMessage, "span past Int.MaxValue bytes")

  test("floats C hands over are bound by address as bytes and read back in place as floats, no copy on either side"):
    val n = 384
    val logits: Span[Float, Read] = Span.of(SpanStub.logits(n), n)
    val blob = logits.bytes
    SpanStub.blobBind(blob.unsafePtr, blob.length)
    val column = Slice.of(SpanStub.blob(), SpanStub.blobBytes()).span[Float].toOption.get
    assertEquals((blob.unsafePtr.toLong, blob.length), (logits.unsafePtr.toLong, n * 4))
    assertEquals(column.unsafePtr.toLong, logits.unsafePtr.toLong)
    assertEquals((0 until n).filterNot(i => column(i) == logits(i)).toList, Nil)
end SpanSuite
