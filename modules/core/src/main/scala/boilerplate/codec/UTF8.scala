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

/** UTF-8 over a borrowed view: text decoded with no intermediate byte array, where well-formed
  * bytes end, and text encoded into a caller's buffer. Well-formedness is the Unicode Standard's
  * (section 3.9, Table 3-7): overlong forms, surrogates and code points past U+10FFFF are
  * ill-formed.
  */
object UTF8:
  /** Where a view stops being well-formed UTF-8. */
  enum Scan derives CanEqual:
    /** Every byte belongs to a complete, well-formed sequence. */
    case WellFormed

    /** Well-formed up to `valid`; the bytes from there to the end begin a sequence more bytes may
      * complete.
      */
    case Truncated(valid: Int)

    /** Well-formed up to `valid`; the sequence starting there is ill-formed whatever follows it. */
    case IllFormed(valid: Int)
  end Scan

  /** Where `bytes` stop being well-formed. */
  def scan(bytes: Slice[Read]^): Scan = scanFrom(bytes, 0)

  /** The text `bytes` encode, or `Malformed` naming where they stop being well-formed. */
  def decode(bytes: Slice[Read]^): Either[Malformed, String] =
    val text = Slice.decodeString(bytes)
    if clean(text) then Right(text)
    else
      scan(bytes) match
        case Scan.WellFormed       => Right(text)
        case Scan.Truncated(valid) => Left(Malformed(s"truncated UTF-8 sequence at byte $valid"))
        case Scan.IllFormed(valid) => Left(Malformed(s"ill-formed UTF-8 sequence at byte $valid"))

  /** The text `bytes` encode, each maximal ill-formed subpart replaced by U+FFFD (the Unicode
    * Standard, section 3.9, Table 3-8), the same on every platform.
    */
  def decodeLenient(bytes: Slice[Read]^): String =
    val text = Slice.decodeString(bytes)
    if clean(text) then text
    else
      scan(bytes) match
        case Scan.WellFormed       => text
        case Scan.Truncated(valid) => Slice.decodeString(bytes, 0, valid) + Replacement
        case Scan.IllFormed(valid) =>
          val out = java.lang.StringBuilder(bytes.length).append(Slice.decodeString(bytes, 0, valid))
          if lenient(bytes, valid, out) < bytes.length then out.append(Replacement): Unit
          out.toString

  /** Up to three bytes that begin a sequence a later read may complete, carried between the reads
    * of a stream by the streaming `decodeLenient`. A stream starts at [[Pending$.empty empty]].
    */
  opaque type Pending = Int

  object Pending:
    /** Nothing held: where a stream starts. */
    val empty: Pending = 0

    given pendingEquality: CanEqual[Pending, Pending] = CanEqual.derived

  /** The text `pending` and then `bytes` encode, as `decodeLenient(bytes)` gives it, up to a final
    * sequence a later read may complete, which is returned as the new pending. Holds no reference
    * to `bytes`, so a binding may reuse the read's buffer.
    *
    * @example
    *   {{{
    *   var pending = UTF8.Pending.empty
    *   for read <- reads do
    *     val step = UTF8.decodeLenient(pending, read)
    *     out ++= step.text
    *     pending = step.pending
    *   out ++= UTF8.decodeLenient(pending)
    *   }}}
    */
  def decodeLenient(pending: Pending, bytes: Slice[Read]^): (pending: Pending, text: String) =
    val n = bytes.length
    if pending == Pending.empty then rest(bytes, 0, "")
    else
      val lead = (pending >>> 16) & 0xff
      val width = widthOf(lead)
      // Completes or ends the held sequence from the first bytes of this read.
      @tailrec def bridge(held: Int, matched: Int, j: Int): (pending: Pending, text: String) =
        if j == n then (pending = (matched << 24) | held, text = "")
        else
          val b = Slice.byteAt(bytes, j)
          if !accepts(lead, matched, b) then rest(bytes, j, Replacement)
          else if matched + 1 < width then bridge(held | (b << (8 * (2 - matched))), matched + 1, j + 1)
          else
            // Pending holds three bytes at most, so a sequence's last byte goes straight to its code point.
            val cp =
              if width == 4 then codePoint(held, 4) | (b & 0x3f)
              else codePoint(held | (b << (8 * (2 - matched))), width)
            rest(bytes, j + 1, String(Character.toChars(cp)))
      bridge(pending & 0xffffff, pending >>> 24, 0)
    end if
  end decodeLenient

  /** What `pending` stands for when no read follows: U+FFFD, or nothing when nothing is held. */
  def decodeLenient(pending: Pending): String = if pending == Pending.empty then "" else Replacement

  /** Encodes `text` into the start of `into`, returning the number of bytes written. When `into` is
    * too short the result is `OutOfBounds`, whose `until` is the length the encoding needs, or
    * `Int.MaxValue` when it needs more; an unpaired surrogate is `Malformed`. Either refusal leaves
    * written the bytes that fitted before it.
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
        end match
    @tailrec def go(i: Int, written: Long): Either[Malformed | SliceError.OutOfBounds, Int] =
      if i == text.length then
        if written > capacity then Left(SliceError.OutOfBounds(0, math.min(written, Int.MaxValue.toLong).toInt, into.length))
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
          else Left(unpaired(i))
        else if Character.isLowSurrogate(c) then Left(unpaired(i))
        else
          put(written, 3, c)
          go(i + 1, written + 3)
        end if
    go(0, 0L)
  end encode

  /** `text` encoded into a fresh view of exactly its bytes. An unpaired surrogate is `Malformed`,
    * and an encoding past `Int.MaxValue` bytes is `TooLong`.
    */
  def encode(text: String): Either[Malformed | SliceError.TooLong, Slice[Write]] =
    val n = needed(text)
    if n < 0 then Left(unpaired((-(n + 1)).toInt))
    else if n > Int.MaxValue then Left(SliceError.TooLong(n))
    else
      val out = new Array[Byte](n.toInt)
      fill(text, out, 0)
      Right(Slice.of(out))

  // Writes the bytes of `text`, which `needed` has measured and found no unpaired surrogate in, into `out` from
  // `from`.
  private[boilerplate] def fill(text: String, out: Array[Byte], from: Int): Unit =
    @tailrec def go(i: Int, o: Int): Unit =
      if i < text.length then
        val c = text.charAt(i)
        if c < 0x80 then
          out(o) = c.toByte
          go(i + 1, o + 1)
        else if c < 0x800 then
          out(o) = (0xc0 | (c >> 6)).toByte
          out(o + 1) = (0x80 | (c & 0x3f)).toByte
          go(i + 1, o + 2)
        else if Character.isHighSurrogate(c) then
          val cp = Character.toCodePoint(c, text.charAt(i + 1))
          out(o) = (0xf0 | (cp >> 18)).toByte
          out(o + 1) = (0x80 | ((cp >> 12) & 0x3f)).toByte
          out(o + 2) = (0x80 | ((cp >> 6) & 0x3f)).toByte
          out(o + 3) = (0x80 | (cp & 0x3f)).toByte
          go(i + 2, o + 4)
        else
          out(o) = (0xe0 | (c >> 12)).toByte
          out(o + 1) = (0x80 | ((c >> 6) & 0x3f)).toByte
          out(o + 2) = (0x80 | (c & 0x3f)).toByte
          go(i + 1, o + 3)
        end if
    go(0, from)
  end fill

  // The bytes `text` encodes to, or -(i + 1) for an unpaired surrogate at index i: the first one, so a caller that
  // also refuses another character can name whichever comes first.
  private[boilerplate] def needed(text: String): Long =
    @tailrec def go(i: Int, n: Long): Long =
      if i == text.length then n
      else
        val c = text.charAt(i)
        if c < 0x80 then go(i + 1, n + 1)
        else if c < 0x800 then go(i + 1, n + 2)
        else if Character.isHighSurrogate(c) then
          if i + 1 < text.length && Character.isLowSurrogate(text.charAt(i + 1)) then go(i + 2, n + 4) else -(i + 1L)
        else if Character.isLowSurrogate(c) then -(i + 1L)
        else go(i + 1, n + 3)
    go(0, 0L)
  end needed

  private[boilerplate] def unpaired(index: Int): Malformed = Malformed(s"unpaired surrogate at index $index")

  private val Replacement = "\uFFFD"

  // Every platform's decoder writes U+FFFD for each ill-formed subpart and nothing else for one, so text it
  // gives without U+FFFD came from well-formed bytes; only text holding one - ill-formed bytes, or a U+FFFD
  // they encode - is scanned. UTF8Suite checks the property on each platform.
  private def clean(text: String): Boolean = text.indexOf(0xfffd) < 0

  // The text from `from`, up to a final sequence a later read may complete, which becomes the pending.
  private def rest(bytes: Slice[Read]^, from: Int, prefix: String): (pending: Pending, text: String) =
    val tail = Slice.decodeString(bytes, from, bytes.length)
    if clean(tail) then (pending = Pending.empty, text = prefix + tail)
    else
      scanFrom(bytes, from) match
        case Scan.WellFormed       => (pending = Pending.empty, text = prefix + tail)
        case Scan.Truncated(valid) => (pending = hold(bytes, valid), text = prefix + Slice.decodeString(bytes, from, valid))
        case Scan.IllFormed(valid) =>
          val text = java.lang.StringBuilder(prefix.length + bytes.length - from).append(prefix)
          val end = lenient(bytes, valid, text.append(Slice.decodeString(bytes, from, valid)))
          (pending = hold(bytes, end), text = text.toString)

  // Appends the text from `from`, each maximal subpart replaced, up to a final sequence a later read may
  // complete; returns where that sequence starts, or the length when there is none.
  private def lenient(bytes: Slice[Read]^, from: Int, text: java.lang.StringBuilder): Int =
    def flush(run: Int, i: Int): Unit = if i > run then text.append(Slice.decodeString(bytes, run, i)): Unit
    @tailrec def go(run: Int, i: Int): Int =
      if i == bytes.length then
        flush(run, i)
        i
      else
        val lead = Slice.byteAt(bytes, i)
        if lead < 0x80 then go(run, i + 1)
        else
          val width = widthOf(lead)
          val matched = if width == 0 then 1 else continuation(bytes, i, width, lead)
          if width != 0 && matched == width then go(run, i + width)
          else if width != 0 && i + matched == bytes.length then
            flush(run, i)
            i
          else
            flush(run, i)
            text.append(Replacement)
            go(i + matched, i + matched)
        end if
    go(from, from)
  end lenient

  // The bytes from `from` to the end, at most three: the count in the top byte, the bytes below it.
  private def hold(bytes: Slice[Read]^, from: Int): Pending =
    @tailrec def go(i: Int, held: Int): Int =
      if i == bytes.length then held else go(i + 1, held | (Slice.byteAt(bytes, i) << (8 * (2 - (i - from)))))
    if from == bytes.length then Pending.empty else ((bytes.length - from) << 24) | go(from, 0)

  private def codePoint(held: Int, width: Int): Int =
    val b0 = (held >>> 16) & 0xff
    val b1 = (held >>> 8) & 0x3f
    val b2 = held & 0x3f
    width match
      case 2 => ((b0 & 0x1f) << 6) | b1
      case 3 => ((b0 & 0x0f) << 12) | (b1 << 6) | b2
      case _ => ((b0 & 0x07) << 18) | (b1 << 12) | (b2 << 6) // the fourth byte is the caller's

  private def scanFrom(bytes: Slice[Read]^, from: Int): Scan =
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
    go(from)
  end scanFrom

  // The sequence length a lead byte starts, or 0 for a byte no sequence starts with (Table 3-7).
  private def widthOf(lead: Int): Int =
    if lead >= 0xc2 && lead <= 0xdf then 2
    else if lead >= 0xe0 && lead <= 0xef then 3
    else if lead >= 0xf0 && lead <= 0xf4 then 4
    else 0

  // How many bytes of the sequence at `i` are well-formed, its lead included: `width` when all are.
  private def continuation(bytes: Slice[Read]^, i: Int, width: Int, lead: Int): Int =
    @tailrec def go(k: Int): Int =
      if k == width || i + k == bytes.length || !accepts(lead, k, Slice.byteAt(bytes, i + k)) then k else go(k + 1)
    go(1)

  // Whether `b` may be byte `k` (counted from 0) of a sequence `lead` begins: Table 3-7's ranges, stated once
  // for a sequence within one read and for one a pending completes.
  private def accepts(lead: Int, k: Int, b: Int): Boolean =
    if k == 1 then
      val low = if lead == 0xe0 then 0xa0 else if lead == 0xf0 then 0x90 else 0x80
      val high = if lead == 0xed then 0x9f else if lead == 0xf4 then 0x8f else 0xbf
      b >= low && b <= high
    else b >= 0x80 && b <= 0xbf
end UTF8
