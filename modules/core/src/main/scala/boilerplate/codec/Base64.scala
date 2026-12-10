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

/** RFC 4648 section 4 base64, padded - the alphabet of PEM, MIME, and HTTP Basic credentials.
  * `decode` admits only the one canonical encoding of an octet string: a length that is not a
  * multiple of four, more than two padding characters, any non-alphabet character, or a short final
  * group whose unused low bits are set is [[Malformed]]. Each character is converted without a
  * table lookup or a branch on its value, as a secret's characters ask.
  */
object Base64:
  def encode(bytes: Slice[Read]^): String = Base64Core.encode(bytes, '+', '/', pad = true)
  def encode(bytes: Array[Byte]): String = encode(Slice.of(bytes))
  def decode(text: String): Either[Malformed, Array[Byte]] = Base64Core.decode(text, '+', '/', padded = true)

/** RFC 4648 section 5 base64url, unpadded - the JOSE and web-token alphabet. `decode` admits only
  * the one canonical encoding of an octet string: padding, `+`, `/`, any non-alphabet character, an
  * impossible length (4k+1), or a short final group whose unused low bits are set is [[Malformed]].
  * Each character is converted without a table or a branch on it, as `Base64`'s are.
  */
object Base64Url:
  def encode(bytes: Slice[Read]^): String = Base64Core.encode(bytes, '-', '_', pad = false)
  def encode(bytes: Array[Byte]): String = encode(Slice.of(bytes))
  def decode(text: String): Either[Malformed, Array[Byte]] = Base64Core.decode(text, '-', '_', padded = false)

/** RFC 4648 section 4 base64 without its padding (section 3.2) - the standard alphabet as PHC
  * password strings carry salts and hashes. `decode` admits only the one canonical encoding of an
  * octet string: padding, `-`, `_`, any non-alphabet character, an impossible length (4k+1), or a
  * short final group whose unused low bits are set is [[Malformed]]. Each character is converted
  * without a table or a branch on it, as a verifier decoding a stored hash needs.
  */
object Base64Unpadded:
  def encode(bytes: Slice[Read]^): String = Base64Core.encode(bytes, '+', '/', pad = false)
  def encode(bytes: Array[Byte]): String = encode(Slice.of(bytes))
  def decode(text: String): Either[Malformed, Array[Byte]] = Base64Core.decode(text, '+', '/', padded = false)

// Every form shares A-Z, a-z and 0-9 for values 0 to 61 and differs in the characters for 62 and 63. A character and its
// value are converted with masks, never a table or a branch on the character, as the argon2 reference does: a verifier
// decodes a stored password hash on every verification, and a lookup indexed by its characters would leave their trace in
// the cache. The masks take operands in 0 to 65,535, so a difference keeps its sign.
private object Base64Core:
  // All ones where x < y, else zero.
  private def lt(x: Int, y: Int): Int = (x - y) >> 31
  private def ge(x: Int, y: Int): Int = ~lt(x, y)
  private def eq(x: Int, y: Int): Int = ((x ^ y) - 1) >> 31

  private def char(v: Int, c62: Char, c63: Char): Char =
    ((lt(v, 26) & (v + 'A')) | (ge(v, 26) & lt(v, 52) & (v + ('a' - 26))) | (ge(v, 52) & lt(v, 62) & (v + ('0' - 52))) |
      (eq(v, 62) & c62) | (eq(v, 63) & c63)).toChar

  // The character's value, or -1 for one outside the form's alphabet.
  private def value(c: Int, c62: Char, c63: Char): Int =
    val upper = ge(c, 'A') & lt(c, 'Z' + 1)
    val lower = ge(c, 'a') & lt(c, 'z' + 1)
    val digit = ge(c, '0') & lt(c, '9' + 1)
    val high = eq(c, c62)
    val top = eq(c, c63)
    val v = (upper & (c - 'A')) | (lower & (c - ('a' - 26))) | (digit & (c - ('0' - 52))) | (high & 62) | (top & 63)
    v | ~(upper | lower | digit | high | top)

  def encode(bytes: Slice[Read]^, c62: Char, c63: Char, pad: Boolean): String =
    val out = new StringBuilder((bytes.length + 2) / 3 * 4)
    def put(v: Int): Unit =
      val _ = out.append(char(v & 0x3f, c62, c63))
    @tailrec def full(i: Int): Int =
      if i + 3 <= bytes.length then
        val n = ((bytes(i) & 0xff) << 16) | ((bytes(i + 1) & 0xff) << 8) | (bytes(i + 2) & 0xff)
        put(n >> 18); put(n >> 12); put(n >> 6); put(n)
        full(i + 3)
      else i
    val i = full(0)
    bytes.length - i match
      case 1 =>
        val n = (bytes(i) & 0xff) << 16
        put(n >> 18); put(n >> 12)
        if pad then out.append("==")
      case 2 =>
        val n = ((bytes(i) & 0xff) << 16) | ((bytes(i + 1) & 0xff) << 8)
        put(n >> 18); put(n >> 12); put(n >> 6)
        if pad then out.append('=')
      case _ => ()
    out.toString
  end encode

  def decode(text: String, c62: Char, c63: Char, padded: Boolean): Either[Malformed, Array[Byte]] =
    def stripped: Either[Malformed, String] =
      if !padded then Right(text)
      else if text.length % 4 != 0 then Left(Malformed("length is not a multiple of four"))
      else
        val padding = text.length - text.lastIndexWhere(_ != '=') - 1
        if padding > 2 then Left(Malformed("more than two padding characters")) else Right(text.dropRight(padding))
    stripped.flatMap { body =>
      if body.length % 4 == 1 then Left(Malformed("impossible length"))
      else
        // length/4*3, not length*3/4: the latter overflows Int past 715,827,882 characters and
        // throws a negative array size out of a total Either.
        val out = new Array[Byte](body.length / 4 * 3 + math.max(body.length % 4 - 1, 0))
        def at(i: Int): Int = value(body.charAt(i), c62, c63)
        // Every character is converted before any is judged: one outside the alphabet only marks `bad`, so the time
        // follows the length, not the characters.
        @tailrec def full(i: Int, o: Int, bad: Int): Int =
          if i + 4 > body.length then bad
          else
            val a = at(i); val b = at(i + 1); val c = at(i + 2); val d = at(i + 3)
            val n = (a << 18) | (b << 12) | (c << 6) | d
            out(o) = (n >> 16).toByte
            out(o + 1) = (n >> 8).toByte
            out(o + 2) = n.toByte
            full(i + 4, o + 3, bad | a | b | c | d)
        val whole = body.length / 4 * 4
        val o = whole / 4 * 3
        val bad = full(0, 0, 0)
        // A short final group carries bits below its last octet that no byte receives; unless they are zero one octet
        // string has many encodings, defeating any defence keyed on the encoded string - a replay cache, a denylist, a
        // unique-token column.
        body.length - whole match
          case 2 =>
            val a = at(whole); val b = at(whole + 1)
            if (bad | a | b) < 0 then Left(Malformed("non-alphabet character"))
            else if (b & 0x0f) != 0 then Left(Malformed("non-canonical trailing bits"))
            else
              out(o) = ((a << 2) | (b >> 4)).toByte
              Right(out)
          case 3 =>
            val a = at(whole); val b = at(whole + 1); val c = at(whole + 2)
            if (bad | a | b | c) < 0 then Left(Malformed("non-alphabet character"))
            else if (c & 0x03) != 0 then Left(Malformed("non-canonical trailing bits"))
            else
              out(o) = ((a << 2) | (b >> 4)).toByte
              out(o + 1) = ((b << 4) | (c >> 2)).toByte
              Right(out)
          case _ => if bad < 0 then Left(Malformed("non-alphabet character")) else Right(out)
        end match
    }
  end decode
end Base64Core
