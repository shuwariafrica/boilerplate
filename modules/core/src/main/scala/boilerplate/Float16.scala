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

import scala.annotation.targetName

/** A 16-bit floating-point value in IEEE 754 binary16 (half precision): 1 sign bit, 5 exponent
  * bits, 10 significand bits - as a vector store or a model's tensors keep numbers at half the size
  * of a [[scala.Float Float]]. It is its encoding: two values are equal when their bits are. Read
  * from bytes as a `Short` (`readLE[Short]`) and taken with `Float16.bits`; computed on as a
  * `Float`.
  */
opaque type Float16 = Short

object Float16:
  /** The value nearest `f`, ties to even; past the largest finite value, infinity (the largest
    * finite value is 65,504); a NaN stays a NaN.
    */
  def apply(f: Float): Float16 = HalfPlatform.floatToFloat16(f)

  /** The value whose encoding is `encoding`; the accessor `bits` gives it back. */
  // Named apart in bytecode: it and the accessor `bits` erase to one signature.
  @targetName("fromBits")
  def bits(encoding: Short): Float16 = encoding

  given float16Equality: CanEqual[Float16, Float16] = CanEqual.derived

  extension (h: Float16)
    /** The value as a `Float`, exactly; a NaN as a quiet NaN of its sign. */
    def toFloat: Float = HalfPlatform.float16ToFloat(h)

    def bits: Short = h
end Float16
