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

// Every reader and writer at its last valid offset, one past it, -1, and the offsets whose sum with the
// width overflows an Int, plus the constructor's overflowing ranges: a check that forms `offset + width`
// wraps past Int.MaxValue and admits an access far outside the view.
class SliceBoundsSuite extends munit.FunSuite:

  private def refused(body: => Any): Boolean =
    try
      val _ = body
      false
    catch case _: IllegalArgumentException => true

  private def sixteen = Slice.of(new Array[Byte](16))

  private val accessors: List[(Int, String, Int => Any)] = List(
    (2, "readBE[Short]", o => sixteen.readBE[Short](o)),
    (4, "readBE[Int]", o => sixteen.readBE[Int](o)),
    (8, "readBE[Long]", o => sixteen.readBE[Long](o)),
    (2, "readLE[Short]", o => sixteen.readLE[Short](o)),
    (4, "readLE[Int]", o => sixteen.readLE[Int](o)),
    (8, "readLE[Long]", o => sixteen.readLE[Long](o)),
    (2, "writeBE[Short]", o => sixteen.writeBE[Short](o, 7.toShort)),
    (4, "writeBE[Int]", o => sixteen.writeBE[Int](o, 7)),
    (8, "writeBE[Long]", o => sixteen.writeBE[Long](o, 7L)),
    (2, "writeLE[Short]", o => sixteen.writeLE[Short](o, 7.toShort)),
    (4, "writeLE[Int]", o => sixteen.writeLE[Int](o, 7)),
    (8, "writeLE[Long]", o => sixteen.writeLE[Long](o, 7L))
  )

  for (width, name, at) <- accessors do
    test(s"$name at ${16 - width} on 16 bytes is accepted")(assert(!refused(at(16 - width))))
    test(s"$name at ${16 - width + 1} on 16 bytes is refused")(assert(refused(at(16 - width + 1))))
    test(s"$name at -1 is refused")(assert(refused(at(-1))))
    test(s"$name at Int.MaxValue is refused")(assert(refused(at(Int.MaxValue))))
    test(s"$name at Int.MaxValue - ${width - 1} is refused")(assert(refused(at(Int.MaxValue - (width - 1)))))

  test("of(array(10), 5, 5) is accepted")(assert(!refused(Slice.of(new Array[Byte](10), 5, 5))))
  test("of(array(10), 5, 6) is refused")(assert(refused(Slice.of(new Array[Byte](10), 5, 6))))
  test("of(array(10), Int.MaxValue, 16) is refused")(assert(refused(Slice.of(new Array[Byte](10), Int.MaxValue, 16))))
  test("of(array(10), 1, Int.MaxValue) is refused")(assert(refused(Slice.of(new Array[Byte](10), 1, Int.MaxValue))))
  test("of(array(10), Int.MaxValue, Int.MaxValue) is refused")(
    assert(refused(Slice.of(new Array[Byte](10), Int.MaxValue, Int.MaxValue)))
  )
end SliceBoundsSuite
