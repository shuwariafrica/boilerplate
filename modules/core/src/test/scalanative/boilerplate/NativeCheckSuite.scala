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

import scala.scalanative.unsafe.*

// Each argument check Native's own sources make, by its refusal: the exception and the message alone. The
// registries' "callback registry full" is reached only at 2^24 live entries, above the test heap's cap.
class NativeCheckSuite extends munit.FunSuite:
  private def refused(body: => Any): String = intercept[IllegalArgumentException](body).getMessage.nn

  private val floats = Array[Float](1f, 2f, 3f)
  // Three elements inside a larger array, so an access a dropped check lets through stays inside the array.
  private def three = Span.of(new Array[Float](16)).slice(4, 7)

  test("the pointer doors refuse a negative length with slice bounds"):
    val p = Slice.of(Array[Byte](1)).unsafePtr
    assertEquals(refused(Slice.of(p, -1)), "slice bounds")
    assertEquals(refused(Slice.writable(p, -1)), "slice bounds")

  test("Span's pointer doors refuse a negative length with span bounds"):
    val p = Span.of(floats).unsafePtr
    assertEquals(refused(Span.of(p, -1)), "span bounds")
    assertEquals(refused(Span.writable(p, -1)), "span bounds")

  test("Span's take, drop and slice refuse ranges outside the view"):
    val s = three
    assertEquals(refused(s.take(4)), "take bounds")
    assertEquals(refused(s.drop(4)), "drop bounds")
    assertEquals(refused(s.slice(2, 1)), "slice bounds")

  test("Span's apply and update refuse an index past the view with index out of range"):
    val s = three
    assertEquals(refused(s(3)), "index out of range")
    assertEquals(refused(s(3) = 0f), "index out of range")

  test("NativeBuffer.allocate refuses a non-positive length, a bad alignment and a length its alignment overruns"):
    assertEquals(refused(NativeBuffer.allocate(0, 8)), "buffer length must be positive")
    assertEquals(refused(NativeBuffer.allocate(10, 24)), "alignment must be a power of two of at least 8")
    assertEquals(refused(NativeBuffer.allocate(10, 4)), "alignment must be a power of two of at least 8")
    assertEquals(refused(NativeBuffer.allocate(Int.MaxValue, 64)), "buffer too large for its alignment")
end NativeCheckSuite
