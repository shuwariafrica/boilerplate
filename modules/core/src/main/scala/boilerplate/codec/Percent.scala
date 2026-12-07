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

import boilerplate.Slice

/** RFC 3986 percent-encoding over UTF-8 text. `encode` takes the keep-set as a predicate - each
  * wire component keeps different characters (a URI segment, a query value, a form field) - with
  * [[keepUnreserved]] as the baseline. [[decode]] is the strict discipline of URI components;
  * [[decodeLenient]] is total, the form-parsing discipline. Raw non-ASCII text in the input of
  * either decode is read as UTF-8, as real-world request targets carry it.
  *
  * An unpaired surrogate is not text that UTF-8 can carry: [[decode]] refuses it, and [[encode]]
  * and [[decodeLenient]] take it as U+FFFD, as the URL Standard does.
  */
object Percent:

  private inline def hexDigit(n: Int): Char = if n < 10 then ('0' + n).toChar else ('A' + n - 10).toChar

  private inline def hexValue(c: Char): Int =
    if c >= '0' && c <= '9' then c - '0'
    else if c >= 'a' && c <= 'f' then c - 'a' + 10
    else if c >= 'A' && c <= 'F' then c - 'A' + 10
    else -1

  /** RFC 3986 `unreserved`: `A-Z a-z 0-9 - . _ ~` - the characters every component may carry
    * unencoded.
    */
  def keepUnreserved(c: Char): Boolean =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') ||
      c == '-' || c == '.' || c == '_' || c == '~'

  /** Percent-escapes every UTF-8 byte of `value` outside `keep`. `keep` decides only over ASCII;
    * every other character is escaped, an unpaired surrogate as U+FFFD (`%EF%BF%BD`).
    */
  def encode(value: String, keep: Char => Boolean): String =
    // Runs over every URI component of every request; each code point's bytes are escaped straight into
    // the builder, with no substring or array a character.
    // scalafix:off DisableSyntax.var, DisableSyntax.while
    val out = new java.lang.StringBuilder(value.length)
    var i = 0
    while i < value.length do
      val c = value.charAt(i)
      if c < 0x80 && keep(c) then
        out.append(c)
        i += 1
      else
        val cp = codePointAt(value, i)
        utf8(orReplacement(cp), b => out.append('%').append(hexDigit(b >> 4)).append(hexDigit(b & 0xf)): Unit)
        i += width(cp)
    out.toString
    // scalafix:on DisableSyntax.var, DisableSyntax.while
  end encode

  /** Decodes percent-escapes into UTF-8 text - the URI component discipline. A truncated or non-hex
    * escape, escaped bytes that are not well-formed UTF-8, and an unpaired surrogate are
    * `Malformed`, naming the index in `value` where decoding fails.
    */
  def decode(value: String): Either[Malformed, String] =
    run(value, lenient = false)

  /** Decodes percent-escapes into UTF-8 text totally - the form-parsing discipline: an invalid
    * escape passes through literally, each maximal ill-formed subpart of the bytes becomes U+FFFD
    * (as `UTF8.decodeLenient` gives it), and so does an unpaired surrogate. Reach for [[decode]]
    * wherever the input claims to be a well-formed URI component.
    */
  def decodeLenient(value: String): String =
    run(value, lenient = true) match
      case Right(text) => text
      case Left(_)     => value // unreachable: the lenient pass never fails

  private def run(value: String, lenient: Boolean): Either[Malformed, String] =
    // The decode counterpart of `encode`, on the same seam: an escape consumes three characters, so
    // the cursor advances by a variable step that no fold over the characters expresses.
    // scalafix:off DisableSyntax.var, DisableSyntax.while
    val out = new java.io.ByteArrayOutputStream(value.length)
    var i = 0
    var error: Option[Malformed] = None
    while i < value.length && error.isEmpty do
      val c = value.charAt(i)
      if c == '%' then
        val hi = if i + 1 < value.length then hexValue(value.charAt(i + 1)) else -1
        val lo = if i + 2 < value.length then hexValue(value.charAt(i + 2)) else -1
        if hi >= 0 && lo >= 0 then
          out.write((hi << 4) | lo)
          i += 3
        else if lenient then
          out.write('%'.toInt)
          i += 1
        else if i + 2 >= value.length then error = Some(Malformed(s"truncated percent-escape at index $i"))
        else error = Some(Malformed(s"malformed percent-escape at index $i"))
      else if c < 0x80 then
        out.write(c.toInt)
        i += 1
      else
        val cp = codePointAt(value, i)
        if cp < 0 && !lenient then error = Some(Malformed(s"unpaired surrogate at index $i"))
        else
          utf8(orReplacement(cp), out.write)
          i += width(cp)
      end if
    end while
    error match
      case Some(e) => Left(e)
      case None    =>
        val bytes = Slice.of(out.toByteArray)
        if lenient then Right(UTF8.decodeLenient(bytes))
        else
          UTF8.decode(bytes).left.map { _ =>
            UTF8.scan(bytes) match
              case UTF8.Scan.Truncated(at) => Malformed(s"truncated UTF-8 sequence at index ${inputIndex(value, at)}")
              case UTF8.Scan.IllFormed(at) => Malformed(s"ill-formed UTF-8 sequence at index ${inputIndex(value, at)}")
              case UTF8.Scan.WellFormed    => Malformed("ill-formed UTF-8") // unreachable: decode refused it
          }
    end match
    // scalafix:on DisableSyntax.var, DisableSyntax.while
  end run

  // The code point at `i`, or -1 where `i` holds an unpaired surrogate.
  private def codePointAt(value: String, i: Int): Int =
    val c = value.charAt(i)
    if !Character.isSurrogate(c) then c.toInt
    else if Character.isHighSurrogate(c) && i + 1 < value.length && Character.isLowSurrogate(value.charAt(i + 1)) then
      Character.toCodePoint(c, value.charAt(i + 1))
    else -1

  private inline def orReplacement(cp: Int): Int = if cp < 0 then 0xfffd else cp

  // The UTF-16 units a code point takes in `value`; an unpaired surrogate takes one.
  private inline def width(cp: Int): Int = if cp >= 0x10000 then 2 else 1

  private inline def utf8Length(cp: Int): Int = if cp < 0x80 then 1 else if cp < 0x800 then 2 else if cp < 0x10000 then 3 else 4

  private inline def utf8(cp: Int, inline emit: Int => Unit): Unit =
    if cp < 0x80 then emit(cp)
    else if cp < 0x800 then
      emit(0xc0 | (cp >> 6))
      emit(0x80 | (cp & 0x3f))
    else if cp < 0x10000 then
      emit(0xe0 | (cp >> 12))
      emit(0x80 | ((cp >> 6) & 0x3f))
      emit(0x80 | (cp & 0x3f))
    else
      emit(0xf0 | (cp >> 18))
      emit(0x80 | ((cp >> 12) & 0x3f))
      emit(0x80 | ((cp >> 6) & 0x3f))
      emit(0x80 | (cp & 0x3f))

  // The index in `value` of the escape or character that decoded to byte `at`. Every escape before a
  // refused byte is well-formed, so each consumes three characters for one byte.
  private def inputIndex(value: String, at: Int): Int =
    @tailrec def go(i: Int, byte: Int): Int =
      if byte >= at || i >= value.length then i
      else if value.charAt(i) == '%' then go(i + 3, byte + 1)
      else
        val cp = codePointAt(value, i)
        go(i + width(cp), byte + utf8Length(orReplacement(cp)))
    go(0, 0)
end Percent
