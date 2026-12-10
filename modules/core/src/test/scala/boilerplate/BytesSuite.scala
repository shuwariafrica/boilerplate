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

class BytesSuite extends munit.FunSuite:
  final case class Entry(key: Bytes, at: Long) derives CanEqual

  // Every run of 0 to 2 bytes over five bytes either side of the signed boundary: 31 runs, 961 pairs.
  private val alphabet = List(0x00, 0x01, 0x7f, 0x80, 0xff).map(_.toByte)
  private val space: List[List[Byte]] =
    List(Nil) ++ alphabet.map(List(_)) ++ (for a <- alphabet; b <- alphabet yield List(a, b))

  private def unsigned(x: List[Byte], y: List[Byte]): Int =
    Ordering.Implicits.seqOrdering[List, Int].compare(x.map(_ & 0xff), y.map(_ & 0xff))

  test("equal and hashed by content, not by reference"):
    val source = Array[Byte](1, 2, 3, 4)
    val b = Bytes(source)
    val c = Bytes(source.clone())
    assert(b ne c)
    assertEquals(b, c)
    assertEquals(b.hashCode, c.hashCode)
    assertNotEquals(b, Bytes(Array[Byte](1, 2, 3, 5)))

  test("a case class holding one compares and hashes by its bytes"):
    assertEquals(Entry(Bytes(Array[Byte](9, 8)), 7L), Entry(Bytes(Array[Byte](9, 8)), 7L))
    assertEquals(Set(Entry(Bytes(Array[Byte](9, 8)), 7L), Entry(Bytes(Array[Byte](9, 8)), 7L)).size, 1)

  test("the source changing after construction leaves the value as it was, from an array or a view"):
    val array = Array[Byte](5, 6)
    val view = Array[Byte](0, 5, 6)
    val fromArray = Bytes(array)
    val fromView = Bytes(Slice.of(view, 1, 2))
    array(0) = 0
    view(1) = 0
    assertEquals(fromArray.toArray.toList, List[Byte](5, 6))
    assertEquals(fromView.toArray.toList, List[Byte](5, 6))

  test("toArray is a copy: changing it leaves the value as it was"):
    val v = Bytes(Array[Byte](5, 6))
    val out = v.toArray
    out(1) = 0
    assertEquals(v.toArray.toList, List[Byte](5, 6))

  test("toSlice views the bytes themselves: two views share their memory, and read the bytes"):
    val source = Array[Byte](1, 2, 3, 4)
    val b = Bytes(source)
    val x = b.toSlice
    assert(ViewMemory.same(x, b.toSlice))
    assertEquals(x.toArray.toList, source.toList)

  test("length, isEmpty and the byte at an index read the value"):
    val b = Bytes(Array[Byte](4, -1))
    assertEquals((b.length, b.isEmpty, b(0), b(1)), (2, false, 4.toByte, (-1).toByte))
    assertEquals((Bytes.empty.length, Bytes.empty.isEmpty), (0, true))

  test("the byte at an index outside the value raises"):
    val b = Bytes(Array[Byte](4, -1))
    List(-1, 2).foreach(i => assertEquals(intercept[IllegalArgumentException](b(i)).getMessage, "index out of bounds"))

  test("fill writes in place: the value is what init wrote"):
    assertEquals(Bytes.fill(3) { v => v(0) = 7; v(2) = 9 }.toArray.toList, List[Byte](7, 0, 9))

  test("fill refuses a negative size"):
    assertEquals(intercept[IllegalArgumentException](Bytes.fill(-1)(_ => ())).getMessage, "Bytes size")

  test("over every run of 0 to 2 bytes (961 pairs): equal exactly when the bytes are, hashed alike when equal"):
    for x <- space; y <- space do assertEquals(Bytes(x.toArray) == Bytes(y.toArray), x == y, s"${x.mkString(",")} and ${y.mkString(",")}")
    space.foreach(x => assertEquals(Bytes(x.toArray).hashCode, Bytes(x.toArray).hashCode))

  test("over every run of 0 to 2 bytes (961 pairs): ordered as unsigned bytes, a prefix first"):
    val ord = summon[Ordering[Bytes]]
    for x <- space; y <- space do
      assertEquals(Integer.signum(ord.compare(Bytes(x.toArray), Bytes(y.toArray))),
                   Integer.signum(unsigned(x, y)),
                   s"${x.mkString(",")} and ${y.mkString(",")}"
      )

  test("printed in hex, in full up to 32 bytes, past that its first 32 and its length"):
    assertEquals(Bytes(Array[Byte](0x0a, 0x1b, -1)).toString, "Bytes(0a1bff)")
    assertEquals(Bytes.empty.toString, "Bytes()")
    assertEquals(Bytes(Array.fill[Byte](32)(0x11)).toString, s"Bytes(${"11" * 32})")
    assertEquals(Bytes(Array.fill[Byte](40)(0x11)).toString, s"Bytes(${"11" * 32}..., 40 bytes)")
end BytesSuite
