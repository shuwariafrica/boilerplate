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

// The pointer doors (of, writable, borrowing) that the array constructors cannot reach.
class SlicePtrSuite extends munit.FunSuite:
  private def filled(ptr: Ptr[Byte], bytes: Byte*): Unit =
    val _ = Slice.of(bytes.toArray).copyInto(Slice.writable(ptr, bytes.length))

  test("of(ptr, len) reads memory C owns; re-slice and copy out"):
    val buf = stackalloc[Byte](4)
    filled(buf, 1, 2, 3, 4)
    val s = Slice.of(buf, 4)
    assertEquals(s.toArray.toList, List[Byte](1, 2, 3, 4))
    assertEquals(s.drop(1).take(2).toArray.toList, List[Byte](2, 3))

  test("a pointer read view cannot be written"):
    val buf = stackalloc[Byte](4)
    val ro = Slice.of(buf, 4)
    assert(typeCheckErrors("ro.update(0, 1)").exists(_.message.contains("value update is not a member")))

  test("writable(ptr, len) writes the region, and a read view of it sees the write"):
    val buf = stackalloc[Byte](4)
    val ro = Slice.of(buf, 4)
    Slice.writable(buf, 4)(0) = 42.toByte
    assertEquals(buf(0), 42.toByte)
    assertEquals(ro(0), 42.toByte)

  test("copyInto between pointer views"):
    val src = stackalloc[Byte](3)
    filled(src, 5, 6, 7)
    val dst = stackalloc[Byte](3)
    assertEquals(Slice.of(src, 3).copyInto(Slice.writable(dst, 3)), 3)
    assertEquals(Slice.of(dst, 3).toArray.toList, List[Byte](5, 6, 7))

  test("a zero length gives the empty view, whatever the pointer; its pointer is not null"):
    val buf = stackalloc[Byte](1)
    assert(Slice.of(buf, 0) eq Slice.empty)
    assert(Slice.writable(buf, 0) eq Slice.empty)
    assert(Slice.of(null, 0) eq Slice.empty) // scalafix:ok DisableSyntax.null
    assert(Slice.empty.unsafePtr.toLong != 0L)

  test("a door takes C's NULL typed as such, and refuses it with a nonzero length"):
    val nul: Ptr[Byte] | Null = null // scalafix:ok DisableSyntax.null
    assert(Slice.of(nul, 0) eq Slice.empty)
    val _ = intercept[IllegalArgumentException](Slice.of(nul, 4))
    val _ = intercept[IllegalArgumentException](Slice.writable(nul, 4))

  test("a negative length is refused"):
    val buf = stackalloc[Byte](1)
    val _ = intercept[IllegalArgumentException](Slice.of(buf, -1))

  test("any element pointer may be viewed as bytes"):
    val ints = stackalloc[Int](1)
    ints(0) = 0x01020304
    assertEquals(Slice.of(ints, 4).readLE[Int](0), 0x01020304)

  test("borrowing lends a read view for the call"):
    val ptr = stackalloc[Byte](4)
    filled(ptr, 1, 2, 3, 4)
    assertEquals(Slice.borrowing(ptr, 4)(s => s.readBE[Int](0)), 0x01020304)
    assert(typeCheckErrors("Slice.borrowing(ptr, 4)(v => v.update(0, 1))").exists(_.message.contains("value update is not a member")))

  test("wipe zeros exactly the viewed sub-range of pointer memory"):
    val buf = stackalloc[Byte](4)
    filled(buf, 9, 9, 9, 9)
    Slice.writable(buf, 4).slice(1, 3).wipe()
    assertEquals(Slice.of(buf, 4).toArray.toList, List[Byte](9, 0, 0, 9))

  test("constantTimeEquals over pointer memory"):
    val buf = stackalloc[Byte](3)
    filled(buf, 1, 2, 3)
    assert(Slice.of(buf, 3).constantTimeEquals(Slice.of(Array[Byte](1, 2, 3))))
    assert(!Slice.of(buf, 3).constantTimeEquals(Slice.of(Array[Byte](1, 2, 9))))
    assert(!Slice.of(buf, 3).constantTimeEquals(Slice.of(Array[Byte](0, 2, 3))))

  test("writeBE / writeLE encode into pointer memory"):
    val buf = stackalloc[Byte](4)
    val s = Slice.writable(buf, 4)
    s.writeBE[Int](0, 0x01020304)
    assertEquals(s.toArray.toList, List[Byte](1, 2, 3, 4))
    s.writeLE[Int](0, 0x01020304)
    assertEquals(s.toArray.toList, List[Byte](4, 3, 2, 1))

  test("indexOf over pointer memory finds through memchr and counts from the view"):
    val buf = stackalloc[Byte](5)
    filled(buf, 7, 0, 8, 0, 9)
    assertEquals(Slice.of(buf, 5).indexOf(0.toByte), 1)
    assertEquals(Slice.of(buf, 5).drop(2).indexOf(0.toByte), 1)
    assertEquals(Slice.of(buf, 5).indexOf(6.toByte), -1)

  test("Secret.adopt copies a C region and wipes it"):
    val region = stackalloc[Byte](4)
    filled(region, 5, 6, 7, 8)
    val secret = Secret.adopt(Slice.writable(region, 4))
    assertEquals(secret.use(_.toArray.toList), List[Byte](5, 6, 7, 8))
    assertEquals(Slice.of(region, 4).toArray.toList, List[Byte](0, 0, 0, 0))
end SlicePtrSuite
