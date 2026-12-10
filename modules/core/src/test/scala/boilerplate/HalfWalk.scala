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

import scala.annotation.tailrec

// Walks over whole spaces - every 16-bit encoding, every 32-bit Float - through the shared definitions, which the JVM's
// public binary16 conversions do not use. Each gives a digest of its results, the same on every platform for the same
// results, and the count of results that miss a reference.
object HalfWalk:
  private def isNaN16(h: Int): Boolean = (h & 0x7c00) == 0x7c00 && (h & 0x3ff) != 0
  private def isNaNb(h: Int): Boolean = (h & 0x7f80) == 0x7f80 && (h & 0x7f) != 0

  private def result(bits: Int, ok: Boolean): Long = (bits & 0xffffffffL) | (if ok then 0L else 1L << 32)

  // `step(i)` for every i below `until`: the low 32 bits of its result fold into the digest, bit 32 marks a miss. Inline,
  // with the digest in the loop's own parameters, so a walk of 2^32 steps allocates nothing a step.
  private inline def walk(until: Long)(inline step: Int => Long): (String, Long) =
    @tailrec def go(i: Long, a: Int, b: Int, missed: Long): (String, Long) =
      if i == until then (f"$a%08x$b%08x", missed)
      else
        val r = step(i.toInt)
        go(i + 1, a + r.toInt, b * 31 + r.toInt, missed + (r >>> 32))
    go(0L, 0, 17, 0L)

  def shared16(f: Float): Short = HalfFloats.floatToFloat16(f)
  def sharedB(f: Float): Short = HalfFloats.floatToBFloat16(f)

  // Every binary16 encoding widened, against `reference` bit for bit.
  def widen16(reference: Option[Short => Float]): (String, Long) = reference match
    case Some(r) =>
      walk(65536L) { h =>
        val ours = floatToRawIntBits(HalfFloats.float16ToFloat(h.toShort))
        result(ours, floatToRawIntBits(r(h.toShort)) == ours)
      }
    case None => walk(65536L)(h => result(floatToRawIntBits(HalfFloats.float16ToFloat(h.toShort)), true))

  // Every Float narrowed to binary16, against `reference`; a NaN for a NaN of the same sign is no miss, its payload
  // apart.
  def narrow16(reference: Option[Float => Short]): (String, Long) = reference match
    case Some(r) =>
      walk(1L << 32) { i =>
        val f = intBitsToFloat(i)
        val ours = HalfFloats.floatToFloat16(f) & 0xffff
        val theirs = r(f) & 0xffff
        result(ours, theirs == ours || (isNaN16(ours) && isNaN16(theirs) && (ours & 0x8000) == (theirs & 0x8000)))
      }
    case None => walk(1L << 32)(i => result(HalfFloats.floatToFloat16(intBitsToFloat(i)) & 0xffff, true))

  // Every bfloat16 encoding widened and narrowed back: itself, or for a NaN a NaN of its sign.
  def roundTripB(): (String, Long) =
    walk(65536L) { h =>
      val f = HalfFloats.bfloat16ToFloat(h.toShort)
      val back = HalfFloats.floatToBFloat16(f) & 0xffff
      result(floatToRawIntBits(f), if isNaNb(h) then isNaNb(back) && (back & 0x8000) == (h & 0x8000) else back == h)
    }

  // The bfloat16 nearest `f` by exact arithmetic, ties to even, the step past the largest finite value at 2^128.
  private def nearestB(f: Float): Int =
    val bits = floatToRawIntBits(f)
    val lo = bits >>> 16
    if (bits & 0xffff) == 0 then lo
    else
      val hi = lo + 1
      val d = f.toDouble
      val loV = intBitsToFloat(lo << 16).toDouble
      val hiV = if (hi & 0x7fff) == 0x7f80 then math.signum(d) * math.pow(2, 128) else intBitsToFloat(hi << 16).toDouble
      val dl = math.abs(d - loV)
      val dh = math.abs(hiV - d)
      if dl < dh then lo else if dh < dl then hi else if (lo & 1) == 0 then lo else hi
  end nearestB

  // Every Float narrowed to bfloat16, with `exact` against the nearest by exact arithmetic.
  def narrowB(exact: Boolean): (String, Long) =
    walk(1L << 32) { i =>
      val f = intBitsToFloat(i)
      val ours = HalfFloats.floatToBFloat16(f) & 0xffff
      val ok = !exact || (if f.isNaN then isNaNb(ours) && (ours & 0x8000) == ((i >>> 16) & 0x8000) else ours == (nearestB(f) & 0xffff))
      result(ours, ok)
    }
end HalfWalk
