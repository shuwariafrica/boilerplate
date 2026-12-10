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

import java.lang.Float.floatToRawIntBits
import java.lang.Float.intBitsToFloat

// IEEE 754 binary16 and bfloat16 to and from Float, written from their definitions: widening is exact, narrowing rounds
// to nearest with ties to even, past the largest finite value to infinity, and a NaN stays a NaN of its sign, its
// payload kept as far as it fits and quiet, as IEEE 754's conversions make it.
private[boilerplate] object HalfFloats:
  // 2^-24, binary16's smallest subnormal step, exact as a Float.
  private val SubnormalStep = intBitsToFloat(0x33800000)

  def float16ToFloat(h: Short): Float =
    val bits = h & 0xffff
    val sign = (bits & 0x8000) << 16
    val exp = (bits >>> 10) & 0x1f
    val man = bits & 0x3ff
    if exp == 0x1f then intBitsToFloat(sign | 0x7f800000 | (if man != 0 then 0x400000 | (man << 13) else 0))
    else if exp != 0 then intBitsToFloat(sign | ((exp + 112) << 23) | (man << 13))
    else
      val f = man.toFloat * SubnormalStep
      if sign != 0 then -f else f

  def floatToFloat16(f: Float): Short =
    val bits = floatToRawIntBits(f)
    val sign = (bits >>> 16) & 0x8000
    val abs = bits & 0x7fffffff
    val e = (abs >>> 23) - 127
    val out =
      if abs > 0x7f800000 then sign | 0x7c00 | 0x200 | ((abs >>> 13) & 0x3ff)
      else if abs == 0x7f800000 || e > 15 then sign | 0x7c00
      else if e >= -14 then
        // A normal half: 10 of the 23 significand bits kept, the 13 dropped rounding to nearest, ties to even; a carry
        // out of the significand moves into the exponent, to infinity past the largest finite value.
        val m = abs & 0x7fffff
        val h = ((e + 15) << 10) | (m >>> 13)
        val rest = m & 0x1fff
        sign | (if rest > 0x1000 || (rest == 0x1000 && (h & 1) == 1) then h + 1 else h)
      else
        // A subnormal half or zero: the 24-bit significand in steps of 2^-24, shifted right by s and rounded likewise.
        val s = -e - 1
        if s >= 25 then sign
        else
          val full = (abs & 0x7fffff) | 0x800000
          val h = full >>> s
          val rest = full & ((1 << s) - 1)
          val half = 1 << (s - 1)
          sign | (if rest > half || (rest == half && (h & 1) == 1) then h + 1 else h)
    out.toShort
  end floatToFloat16

  def bfloat16ToFloat(h: Short): Float =
    val bits = (h & 0xffff) << 16
    intBitsToFloat(if (bits & 0x7fffffff) > 0x7f800000 then bits | 0x400000 else bits)

  def floatToBFloat16(f: Float): Short =
    val bits = floatToRawIntBits(f)
    if (bits & 0x7fffffff) > 0x7f800000 then ((bits >>> 16) | 0x40).toShort
    else ((bits + 0x7fff + ((bits >>> 16) & 1)) >>> 16).toShort
end HalfFloats
