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

import scala.annotation.tailrec
import scala.language.experimental.captureChecking

import boilerplate.Read
import boilerplate.Slice
import boilerplate.SliceError
import boilerplate.Write

/** UTF-8 over a borrowed view: text decoded with no intermediate byte array, where well-formed bytes end,
  * and text encoded into a caller's buffer. Well-formedness is the Unicode Standard's (section 3.9, Table
  * 3-7): overlong forms, surrogates and code points past U+10FFFF are ill-formed.
  */
object UTF8:
  /** Where a view stops being well-formed UTF-8. */
  enum Scan derives CanEqual:
    /** Every byte belongs to a complete, well-formed sequence. */
    case WellFormed

    /** Well-formed up to `valid`; the bytes from there to the end begin a sequence more bytes may
      * complete - the tail a streaming reader carries into its next read.
      */
    case Truncated(valid: Int)

    /** Well-formed up to `valid`; the sequence starting there is ill-formed whatever follows it. */
    case IllFormed(valid: Int)
  end Scan

  /** Where `bytes` stop being well-formed. */
  def scan(bytes: Slice[Read]^): Scan =
    @tailrec def go(i: Int): Scan =
      if i == bytes.length then Scan.WellFormed
      else
        val lead = Slice.byteAt(bytes, i)
        if lead < 0x80 then go(i + 1)
        else
          val width = widthOf(lead)
          if width == 0 then Scan.IllFormed(i)
          else
            val matched = continuation(bytes, i, width, lead)
            if matched == width then go(i + width)
            else if i + matched == bytes.length then Scan.Truncated(i)
            else Scan.IllFormed(i)
    go(0)

  /** The text `bytes` encode, or `Malformed` naming where they stop being well-formed. */
  def decode(bytes: Slice[Read]^): Either[Malformed, String] =
    scan(bytes) match
      case Scan.WellFormed       => Right(Slice.decodeString(bytes))
      case Scan.Truncated(valid) => Left(Malformed(s"truncated UTF-8 sequence at byte $valid"))
      case Scan.IllFormed(valid) => Left(Malformed(s"ill-formed UTF-8 sequence at byte $valid"))

  /** The text `bytes` encode, each maximal ill-formed subpart replaced by U+FFFD, as the Unicode Standard
    * recommends (section 3.9, Table 3-8).
    */
  def decodeLenient(bytes: Slice[Read]^): String = Slice.decodeString(bytes)

  /** Encodes `text` into the start of `into`, returning the number of bytes written. When `into` is too
    * short the result is `OutOfBounds`, whose `until` is the length the encoding needs, and the bytes
    * that fitted have been written; an unpaired surrogate is `Malformed`.
    */
  def encode(text: String, into: Slice[Write]^): Either[Malformed | SliceError.OutOfBounds, Int] =
    // A Long count: three bytes for each of more than 715 million chars would wrap an Int.
    val capacity = into.length.toLong
    def put(at: Long, width: Int, codePoint: Int): Unit =
      if at <= capacity - width then
        val o = at.toInt
        width match
          case 1 => Slice.putAt(into, o, codePoint)
          case 2 =>
            Slice.putAt(into, o, 0xc0 | (codePoint >> 6))
            Slice.putAt(into, o + 1, 0x80 | (codePoint & 0x3f))
          case 3 =>
            Slice.putAt(into, o, 0xe0 | (codePoint >> 12))
            Slice.putAt(into, o + 1, 0x80 | ((codePoint >> 6) & 0x3f))
            Slice.putAt(into, o + 2, 0x80 | (codePoint & 0x3f))
          case _ =>
            Slice.putAt(into, o, 0xf0 | (codePoint >> 18))
            Slice.putAt(into, o + 1, 0x80 | ((codePoint >> 12) & 0x3f))
            Slice.putAt(into, o + 2, 0x80 | ((codePoint >> 6) & 0x3f))
            Slice.putAt(into, o + 3, 0x80 | (codePoint & 0x3f))
    @tailrec def go(i: Int, written: Long): Either[Malformed | SliceError.OutOfBounds, Int] =
      if i == text.length then
        if written > capacity then
          Left(SliceError.OutOfBounds(0, math.min(written, Int.MaxValue.toLong).toInt, into.length))
        else Right(written.toInt)
      else
        val c = text.charAt(i)
        if c < 0x80 then
          put(written, 1, c)
          go(i + 1, written + 1)
        else if c < 0x800 then
          put(written, 2, c)
          go(i + 1, written + 2)
        else if Character.isHighSurrogate(c) then
          if i + 1 < text.length && Character.isLowSurrogate(text.charAt(i + 1)) then
            put(written, 4, Character.toCodePoint(c, text.charAt(i + 1)))
            go(i + 2, written + 4)
          else Left(Malformed(s"unpaired surrogate at index $i"))
        else if Character.isLowSurrogate(c) then Left(Malformed(s"unpaired surrogate at index $i"))
        else
          put(written, 3, c)
          go(i + 1, written + 3)
    go(0, 0L)
  end encode

  // The sequence length a lead byte starts, or 0 for a byte no sequence starts with (Table 3-7).
  private def widthOf(lead: Int): Int =
    if lead >= 0xc2 && lead <= 0xdf then 2
    else if lead >= 0xe0 && lead <= 0xef then 3
    else if lead >= 0xf0 && lead <= 0xf4 then 4
    else 0

  // How many bytes of the sequence at `i` are well-formed, its lead included: `width` when all are. The
  // second byte's range depends on the lead (Table 3-7); every later byte is 80..BF.
  private def continuation(bytes: Slice[Read]^, i: Int, width: Int, lead: Int): Int =
    val low = if lead == 0xe0 then 0xa0 else if lead == 0xf0 then 0x90 else 0x80
    val high = if lead == 0xed then 0x9f else if lead == 0xf4 then 0x8f else 0xbf
    @tailrec def go(k: Int): Int =
      if k == width || i + k == bytes.length then k
      else
        val b = Slice.byteAt(bytes, i + k)
        val ok = if k == 1 then b >= low && b <= high else b >= 0x80 && b <= 0xbf
        if ok then go(k + 1) else k
    go(1)
end UTF8
