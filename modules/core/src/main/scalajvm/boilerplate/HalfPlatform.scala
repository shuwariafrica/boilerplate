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

// The JVM's half-precision conversions: binary16 is the JDK's own (`Float.floatToFloat16`, `Float.float16ToFloat`,
// JDK 20, which HotSpot compiles to the processor's instructions where it has them); bfloat16, which the JDK lacks,
// is the shared definition.
private[boilerplate] object HalfPlatform:
  def floatToFloat16(f: Float): Short = java.lang.Float.floatToFloat16(f)
  def float16ToFloat(h: Short): Float = java.lang.Float.float16ToFloat(h)
  def floatToBFloat16(f: Float): Short = HalfFloats.floatToBFloat16(f)
  def bfloat16ToFloat(h: Short): Float = HalfFloats.bfloat16ToFloat(h)
