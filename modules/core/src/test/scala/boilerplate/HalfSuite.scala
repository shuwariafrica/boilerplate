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
import scala.concurrent.duration.*

class HalfSuite extends munit.FunSuite:
  // The two narrowing rows each walk all 2^32 Floats, which takes 35 s on the slowest CI runner.
  override val munitTimeout: Duration = 10.minutes

  test("binary16 and bfloat16 at the values whose encodings are known"):
    assertEquals(Float16(1.0f).bits, 0x3c00.toShort)
    assertEquals(Float16.bits(0x3c00.toShort).toFloat, 1.0f)
    assertEquals(Float16(65504f), Float16.bits(0x7bff.toShort))
    assertEquals(Float16(65520f), Float16.bits(0x7c00.toShort), "65,520 rounds to infinity")
    assertEquals(Float16(-2.0f).bits, 0xc000.toShort)
    assertEquals(Float16(math.pow(2, -24).toFloat).bits, 1.toShort, "2^-24 is the smallest subnormal")
    assertEquals(Float16(math.pow(2, -25).toFloat).bits, 0.toShort, "2^-25 ties to even, to zero")
    assert(Float16(Float.NaN).toFloat.isNaN)
    assertEquals(BFloat16(1.0f).bits, 0x3f80.toShort)
    assertEquals(BFloat16.bits(0x3f80.toShort).toFloat, 1.0f)
    assertEquals(BFloat16(Float.MaxValue).bits, 0x7f80.toShort, "Float.MaxValue rounds to infinity")
    assert(BFloat16(Float.NaN).toFloat.isNaN)

  // Inputs whose expected encodings do not move where Node quiets a signalling NaN as it widens it to a double.
  test("the shared narrowing keeps a NaN's sign and leading payload, made quiet"):
    def n(bits: Int): Int = HalfWalk.shared16(java.lang.Float.intBitsToFloat(bits)) & 0xffff
    def b(bits: Int): Int = HalfWalk.sharedB(java.lang.Float.intBitsToFloat(bits)) & 0xffff
    assertEquals(List(n(0x7fc00000), n(0x7f800001), n(0x7fa00000), n(0xffe00000)), List(0x7e00, 0x7e00, 0x7f00, 0xff00))
    assertEquals(List(b(0x7fa00000), b(0xff800001)), List(0x7fe0, 0xffc0))

  test("equal when the bits are: +0 and -0 differ, a NaN equals its own encoding"):
    assertEquals(Float16.bits(0x7e00.toShort), Float16.bits(0x7e00.toShort))
    assertNotEquals(Float16.bits(0.toShort), Float16.bits(0x8000.toShort))
    assertNotEquals(BFloat16(0.0f), BFloat16(-0.0f))

  test("bits takes an encoding and the accessor gives it back"):
    val one = Float16(1.0f)
    assertEquals(Float16.bits(one.bits), one)
    assertEquals(BFloat16.bits(BFloat16(1.0f).bits), BFloat16(1.0f))

  test("an Int literal is not narrowed to an encoding: a constant is written with toShort"):
    val errors = typeCheckErrors("boilerplate.Float16.bits(0x3c00)")
    assert(errors.exists(_.message.contains("overloaded alternatives")), errors.map(_.message).toString)

  test("Float16.bits of a value is its encoding, a Short, not a value"):
    assert(typeCheckErrors("val h = boilerplate.Float16(1.0f); val x: boilerplate.Float16 = boilerplate.Float16.bits(h)").nonEmpty)

  // The digests are the JVM's, where the walks also meet the JDK's binary16 and the exact bfloat16 reference: every
  // platform's shared definitions give what the JVM gives.
  test("every binary16 encoding (65,536) widens as on the JVM, and to the JDK's Float bit for bit where it runs"):
    assertEquals(HalfWalk.widen16(HalfReference.jdk.map(_._2)), ("85800000a7600011", 0L))

  test("every Float (2^32) narrows to binary16 as on the JVM, and to the JDK's binary16 where it runs, NaN payloads apart"):
    assertEquals(HalfWalk.narrow16(HalfReference.jdk.map(_._1)), ("feff80006a108011", 0L))

  test("every bfloat16 encoding (65,536) widens as on the JVM, exactly, and narrows back to itself, a NaN to a NaN of its sign"):
    assertEquals(HalfWalk.roundTripB(), ("9f800000ec600011", 0L))

  test("every Float (2^32) narrows to bfloat16 as on the JVM, and to the nearest by exact arithmetic where it is walked"):
    assertEquals(HalfWalk.narrowB(HalfReference.exactB), ("1f7f8000c2108011", 0L))
end HalfSuite
