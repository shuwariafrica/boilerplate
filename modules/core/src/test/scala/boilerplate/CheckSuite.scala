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

// Each argument check the shared sources make, by its refusal: the exception and the message alone.
class CheckSuite extends munit.FunSuite:
  private def refused(body: => Any): String = intercept[IllegalArgumentException](body).getMessage.nn

  // Four bytes inside a larger array, so an access a dropped check lets through stays inside the array.
  private val view = Slice.of(new Array[Byte](64), 8, 4)

  test("Slice.of refuses a range outside its array with slice bounds"):
    assertEquals(refused(Slice.of(new Array[Byte](4), 2, 3)), "slice bounds")

  test("take refuses more bytes than the view holds with take bounds"):
    assertEquals(refused(view.take(5)), "take bounds")

  test("drop refuses more bytes than the view holds with drop bounds"):
    assertEquals(refused(view.drop(5)), "drop bounds")

  test("slice refuses a range outside the view with slice bounds"):
    assertEquals(refused(view.slice(3, 2)), "slice bounds")

  test("apply refuses an index past the view with index out of range"):
    assertEquals(refused(view(4)), "index out of range")

  test("indexOf refuses a start past the view with index out of range"):
    assertEquals(refused(view.indexOf(1.toByte, 5)), "index out of range")

  test("update refuses an index past the view with index out of range"):
    assertEquals(refused(view(4) = 0.toByte), "index out of range")

  test("each scalar reader and writer refuses an offset its width overruns, naming itself"):
    val at = 1
    assertEquals(
      List(
        refused(view.readBE[Short](3)),
        refused(view.readBE[Int](at)),
        refused(view.readBE[Long](0)),
        refused(view.readLE[Short](3)),
        refused(view.readLE[Int](at)),
        refused(view.readLE[Long](0)),
        refused(view.writeBE[Short](3, 0.toShort)),
        refused(view.writeBE[Int](at, 0)),
        refused(view.writeBE[Long](0, 0L)),
        refused(view.writeLE[Short](3, 0.toShort)),
        refused(view.writeLE[Int](at, 0)),
        refused(view.writeLE[Long](0, 0L))
      ),
      List.fill(3)("readBE out of range") ++ List.fill(3)("readLE out of range") ++ List.fill(3)("writeBE out of range") ++
        List.fill(3)("writeLE out of range")
    )

  test("Secret.fill refuses a negative size with secret size"):
    assertEquals(refused(Secret.fill(-1)(_ => ())), "secret size")

  test("UUID.v4 and v7 refuse random bytes other than 16, v7 a timestamp past 48 bits, copyInto a short view"):
    val random = Slice.of(new Array[Byte](16))
    assertEquals(refused(UUID.v4(Slice.of(new Array[Byte](15)))), "v4 takes 16 random bytes")
    assertEquals(refused(UUID.v7(0L, Slice.of(new Array[Byte](17)))), "v7 takes 16 random bytes")
    assertEquals(refused(UUID.v7(1L << 48, random)), "v7 takes a Unix millisecond timestamp within 48 unsigned bits")
    assertEquals(refused(UUID.v7(-1L, random)), "v7 takes a Unix millisecond timestamp within 48 unsigned bits")
    assertEquals(refused(UUID.v4(random).copyInto(Slice.of(new Array[Byte](15)))), "a UUID needs 16 bytes")
end CheckSuite
