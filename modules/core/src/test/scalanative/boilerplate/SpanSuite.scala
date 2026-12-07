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

class SpanSuite extends munit.FunSuite:
  private val vocabulary = 150000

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
end SpanSuite
