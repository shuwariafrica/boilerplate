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
package boilerplate.codec

import java.nio.charset.StandardCharsets

// Table 3-8 from its definition (the Unicode Standard, section 3.9, D93b), over data the platform's encoder
// gives: every scalar value is encoded, and its complete sequence and each prefix of it are marked. At each
// offset a complete sequence is decoded; otherwise the longest prefix of one, or a single byte, is one
// U+FFFD. Nothing here shares code with UTF8.
object Table38:
  // Indexed loops over bit sets: the tables cover 2^24 keys and are filled from 1,112,064 encodings.
  // scalafix:off DisableSyntax.var, DisableSyntax.while
  private def bits(n: Int) = new Array[Long]((n + 63) / 64)
  private def set(b: Array[Long], i: Int): Unit = b(i >>> 6) |= 1L << (i & 63)
  private def get(b: Array[Long], i: Int): Boolean = (b(i >>> 6) & (1L << (i & 63))) != 0

  // Index 0 holds prefixes and complete sequences of one byte, 1 of two, 2 of three.
  private val prefix = Array(bits(1 << 8), bits(1 << 16), bits(1 << 24))
  private val complete = Array(bits(1 << 8), bits(1 << 16), bits(1 << 24))
  // Complete four-byte sequences, by lead byte, over their last three bytes.
  private val complete4 = Array.fill(256)(Array.emptyLongArray)

  /** How many scalar values were encoded, and how many decode back to themselves by the arithmetic
    * here.
    */
  val built: (scalars: Int, roundTrips: Int) =
    var scalars = 0
    var roundTrips = 0
    var cp = 0
    while cp <= 0x10ffff do
      if cp < 0xd800 || cp > 0xdfff then
        val e = String(Character.toChars(cp)).getBytes(StandardCharsets.UTF_8).map(_ & 0xff)
        scalars += 1
        var k = 1
        while k <= math.min(e.length, 3) do
          set(prefix(k - 1), key(e, 0, k))
          k += 1
        if e.length <= 3 then set(complete(e.length - 1), key(e, 0, e.length))
        else
          if complete4(e(0)).length == 0 then complete4(e(0)) = bits(1 << 24)
          set(complete4(e(0)), key(e, 1, 3))
        if decodeCodePoint(e, 0, e.length) == cp then roundTrips += 1
      end if
      cp += 1
    end while
    (scalars = scalars, roundTrips = roundTrips)
  end built

  def decodeLenient(b: Array[Int]): String =
    val out = java.lang.StringBuilder()
    var i = 0
    while i < b.length do
      val left = b.length - i
      if left >= 4 && isComplete(b, i, 4) then
        out.appendCodePoint(decodeCodePoint(b, i, 4))
        i += 4
      else
        var k = math.min(left, 3)
        while k >= 1 && !isComplete(b, i, k) do k -= 1
        if k >= 1 then
          out.appendCodePoint(decodeCodePoint(b, i, k))
          i += k
        else
          var p = math.min(left, 3)
          while p > 1 && !get(prefix(p - 1), key(b, i, p)) do p -= 1
          out.append('\uFFFD')
          i += p
      end if
    end while
    out.toString
  end decodeLenient

  /** Whether `b` is well-formed: exactly when its decoding encodes back to it. */
  def formed(b: Array[Int], decoded: String): Boolean =
    java.util.Arrays.equals(decoded.getBytes(StandardCharsets.UTF_8), b.map(_.toByte))

  private def isComplete(b: Array[Int], i: Int, k: Int): Boolean =
    if k <= 3 then get(complete(k - 1), key(b, i, k))
    else
      val a = complete4(b(i))
      a.length > 0 && get(a, key(b, i + 1, 3))

  private def key(b: Array[Int], i: Int, k: Int): Int =
    var v = 0
    var j = 0
    while j < k do
      v = (v << 8) | b(i + j)
      j += 1
    v

  private def decodeCodePoint(b: Array[Int], i: Int, k: Int): Int =
    k match
      case 1 => b(i)
      case 2 => ((b(i) & 0x1f) << 6) | (b(i + 1) & 0x3f)
      case 3 => ((b(i) & 0x0f) << 12) | ((b(i + 1) & 0x3f) << 6) | (b(i + 2) & 0x3f)
      case _ => ((b(i) & 0x07) << 18) | ((b(i + 1) & 0x3f) << 12) | ((b(i + 2) & 0x3f) << 6) | (b(i + 3) & 0x3f)

  /** Calls `f` with every string of one to `longest` bytes over `alphabet`. */
  def space(alphabet: Array[Int], longest: Int)(f: Array[Int] => Unit): Unit =
    for len <- 1 to longest do
      val digits = new Array[Int](len)
      var more = true
      while more do
        f(digits.map(alphabet(_)))
        var k = len - 1
        while k >= 0 && digits(k) == alphabet.length - 1 do
          digits(k) = 0
          k -= 1
        if k < 0 then more = false else digits(k) += 1
  // scalafix:on DisableSyntax.var, DisableSyntax.while
end Table38
