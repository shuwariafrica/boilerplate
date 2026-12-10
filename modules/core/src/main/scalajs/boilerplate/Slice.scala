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

import java.nio.charset.StandardCharsets

import scala.annotation.publicInBinary
import scala.annotation.tailrec
import scala.compiletime.erasedValue
import scala.compiletime.error
import scala.language.experimental.captureChecking

/** A bounds-checked view over bytes someone else owns. A `Slice` never owns, frees or outlives its
  * memory: it is valid while the owner keeps that memory alive.
  *
  * `P` is the permission the view grants. Every view reads; a `Slice[Write]` also writes in place,
  * and is a `Slice[Read]` by subtyping, so a reader accepts either. Re-slicing keeps the
  * permission. Its operations are the extensions in [[Slice$ Slice]].
  *
  * Under `strictEquality`, `==` between views does not compile: compare content with
  * `contentEquals`, or with `constantTimeEquals` where timing must not reveal the bytes.
  *
  * `unsafeArray` and `unsafeOffset` hand the viewed range to an API that takes an array range. They
  * are outside the permission: a write through them is not refused, whatever `P` is.
  */
final class Slice[+P <: Read] private (val unsafeArray: Array[Byte], val unsafeOffset: Int, val length: Int)

object Slice:
  /** A writable view over the whole array. An empty array gives [[empty]]. */
  def of(array: Array[Byte]): Slice[Write] =
    if array.length == 0 then empty else new Slice[Write](array, 0, array.length)

  /** A writable view over `array[offset, offset + length)`; the range must lie within `array`. A
    * zero length gives [[empty]], which keeps no reference to `array`.
    */
  def of(array: Array[Byte], offset: Int, length: Int): Slice[Write] =
    Check(offset >= 0 && length >= 0 && length <= array.length && offset <= array.length - length, "slice bounds")
    if length == 0 then empty else new Slice[Write](array, offset, length)

  /** The view of no bytes. */
  val empty: Slice[Write] = new Slice[Write](new Array[Byte](0), 0, 0)

  extension [P <: Read](s: Slice[P]^)
    /** A view of the first `n` bytes, with the same permission. Requires `0 <= n <= length`. */
    def take(n: Int): Slice[P]^{s} =
      Check(0 <= n && n <= s.length, "take bounds")
      new Slice[P](s.unsafeArray, s.unsafeOffset, n)

    /** A view past the first `n` bytes, with the same permission. Requires `0 <= n <= length`. */
    def drop(n: Int): Slice[P]^{s} =
      Check(0 <= n && n <= s.length, "drop bounds")
      new Slice[P](s.unsafeArray, s.unsafeOffset + n, s.length - n)

    /** A view of the bytes `[from, until)`, with the same permission. Requires
      * `0 <= from <= until <= length`.
      */
    def slice(from: Int, until: Int): Slice[P]^{s} =
      Check(0 <= from && from <= until && until <= s.length, "slice bounds")
      new Slice[P](s.unsafeArray, s.unsafeOffset + from, until - from)
  end extension

  extension (s: Slice[Read]^)
    /** True when the view spans no bytes. */
    def isEmpty: Boolean = s.length == 0

    /** True when the view spans at least one byte. */
    def nonEmpty: Boolean = s.length > 0

    /** Copies the viewed bytes out to a fresh array. */
    def toArray: Array[Byte] =
      val out = new Array[Byte](s.length)
      System.arraycopy(s.unsafeArray, s.unsafeOffset, out, 0, s.length)
      out

    /** Copies `min(length, dst.length)` bytes into `dst`, returning the number copied. The two
      * views may overlap.
      */
    def copyInto(dst: Slice[Write]^): Int =
      val n = math.min(s.length, dst.length)
      System.arraycopy(s.unsafeArray, s.unsafeOffset, dst.unsafeArray, dst.unsafeOffset, n)
      n

    /** The byte at `i`. Requires `0 <= i < length`. */
    def apply(i: Int): Byte =
      Check(0 <= i && i < s.length, "index out of range")
      s.unsafeArray(s.unsafeOffset + i)

    /** Whether both views span the same bytes. Not constant-time: see [[constantTimeEquals]]. */
    def contentEquals(that: Slice[Read]^): Boolean =
      s.length == that.length && sameBytes(s.unsafeArray, s.unsafeOffset, that.unsafeArray, that.unsafeOffset, s.length)

    /** Whether both views span the same bytes, in a time that does not depend on where they differ -
      * for secrets, MACs and authentication tags. Views of different lengths are unequal, and that
      * check is not constant-time: lengths are taken to be public. The loop has no data-dependent
      * exit; what the JavaScript engine's JIT makes of it was not inspected.
      */
    def constantTimeEquals(that: Slice[Read]^): Boolean =
      s.length == that.length && ctEquals(s.unsafeArray, s.unsafeOffset, that.unsafeArray, that.unsafeOffset, s.length)

    /** The index of the first `byte` at or after `from`, or -1 when there is none. Requires
      * `0 <= from <= length`.
      */
    def indexOf(byte: Byte, from: Int): Int =
      Check(0 <= from && from <= s.length, "index out of range")
      val a = s.unsafeArray
      val o = s.unsafeOffset
      @tailrec def go(i: Int): Int =
        if i == s.length then -1 else if a(o + i) == byte then i else go(i + 1)
      go(from)

    /** The index of the first `byte`, or -1 when there is none. */
    def indexOf(byte: Byte): Int = indexOf(byte, 0)

    /** Reads a big-endian `Short`, `Int`, `Long`, `Float` or `Double` (per `A`) at `offset`; an
      * out-of-range read raises.
      */
    inline def readBE[A](offset: Int): A =
      inline erasedValue[A] match
        case _: Short  => beShort(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Int    => beInt(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Long   => beLong(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Float  => java.lang.Float.intBitsToFloat(beInt(s, offset)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Double => java.lang.Double.longBitsToDouble(beLong(s, offset)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _         => error("Slice.readBE reads a Short, Int, Long, Float or Double")

    /** Reads a little-endian scalar; see [[readBE]]. */
    inline def readLE[A](offset: Int): A =
      inline erasedValue[A] match
        case _: Short  => leShort(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Int    => leInt(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Long   => leLong(s, offset).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Float  => java.lang.Float.intBitsToFloat(leInt(s, offset)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _: Double => java.lang.Double.longBitsToDouble(leLong(s, offset)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
        case _         => error("Slice.readLE reads a Short, Int, Long, Float or Double")
  end extension

  extension (s: Slice[Write]^)
    /** Writes `value` as the byte at `i`, enabling `s(i) = value`. Requires `0 <= i < length`. */
    def update(i: Int, value: Byte): Unit =
      Check(0 <= i && i < s.length, "index out of range")
      s.unsafeArray(s.unsafeOffset + i) = value

    /** Overwrites the viewed bytes with zeros, to erase secret material after use. Best-effort on a
      * managed runtime, which may keep copies (a moving collector, register spills) no in-place
      * erase reaches.
      */
    def wipe(): Unit =
      java.util.Arrays.fill(s.unsafeArray, s.unsafeOffset, s.unsafeOffset + s.length, 0.toByte)

    /** Writes `value` - a `Short`, `Int`, `Long`, `Float` or `Double`, per `A` - big-endian at
      * `offset`; an out-of-range write raises.
      */
    inline def writeBE[A](offset: Int, value: A): Unit =
      inline erasedValue[A] match
        case _: Short => putBeShort(s, offset, value.asInstanceOf[Short]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Int   => putBeInt(s, offset, value.asInstanceOf[Int]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Long  => putBeLong(s, offset, value.asInstanceOf[Long]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Float => putBeInt(s, offset, java.lang.Float.floatToRawIntBits(value.asInstanceOf[Float])) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Double => putBeLong(s, offset, java.lang.Double.doubleToRawLongBits(value.asInstanceOf[Double])) // scalafix:ok DisableSyntax.asInstanceOf
        case _ => error("Slice.writeBE writes a Short, Int, Long, Float or Double")

    /** Writes a little-endian scalar; see [[writeBE]]. */
    inline def writeLE[A](offset: Int, value: A): Unit =
      inline erasedValue[A] match
        case _: Short => putLeShort(s, offset, value.asInstanceOf[Short]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Int   => putLeInt(s, offset, value.asInstanceOf[Int]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Long  => putLeLong(s, offset, value.asInstanceOf[Long]) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Float => putLeInt(s, offset, java.lang.Float.floatToRawIntBits(value.asInstanceOf[Float])) // scalafix:ok DisableSyntax.asInstanceOf
        case _: Double => putLeLong(s, offset, java.lang.Double.doubleToRawLongBits(value.asInstanceOf[Double])) // scalafix:ok DisableSyntax.asInstanceOf
        case _ => error("Slice.writeLE writes a Short, Int, Long, Float or Double")
  end extension

  // Whether `s` views any of `array`'s first `until` bytes: a writer refuses to copy a view of the bytes it has written over.
  private[boilerplate] def overlaps(s: Slice[?]^, array: Array[Byte], until: Int): Boolean =
    until > 0 && s.length > 0 && (s.unsafeArray eq array) && s.unsafeOffset < until

  // Scala.js has no ranged `Arrays.equals`.
  private def sameBytes(a: Array[Byte], ao: Int, b: Array[Byte], bo: Int, n: Int): Boolean =
    @tailrec def go(i: Int): Boolean =
      if i >= n then true else if a(ao + i) != b(bo + i) then false else go(i + 1)
    go(0)

  // No early exit: OR-accumulating every byte keeps the time independent of where the bytes differ.
  private def ctEquals(a: Array[Byte], ao: Int, b: Array[Byte], bo: Int, n: Int): Boolean =
    @tailrec def go(i: Int, acc: Int): Int =
      if i >= n then acc else go(i + 1, acc | (a(ao + i) ^ b(bo + i)))
    go(0, 0) == 0

  // Every scalar check: `o + width` is never formed, so an offset near Int.MaxValue cannot wrap past it.
  private inline def within(s: Slice[Read]^, o: Int, width: Int, inline what: String): Unit =
    Check(o >= 0 && o <= s.length - width, what)

  // The concrete readers and writers the inline readBE/readLE/writeBE/writeLE expand to.
  @publicInBinary private[Slice] def beShort(s: Slice[Read]^, o: Int): Short =
    within(s, o, 2, "readBE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    (((b(i) & 0xff) << 8) | (b(i + 1) & 0xff)).toShort

  @publicInBinary private[Slice] def beInt(s: Slice[Read]^, o: Int): Int =
    within(s, o, 4, "readBE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    ((b(i) & 0xff) << 24) | ((b(i + 1) & 0xff) << 16) | ((b(i + 2) & 0xff) << 8) | (b(i + 3) & 0xff)

  @publicInBinary private[Slice] def beLong(s: Slice[Read]^, o: Int): Long =
    within(s, o, 8, "readBE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    ((b(i) & 0xffL) << 56) | ((b(i + 1) & 0xffL) << 48) | ((b(i + 2) & 0xffL) << 40) |
      ((b(i + 3) & 0xffL) << 32) | ((b(i + 4) & 0xffL) << 24) | ((b(i + 5) & 0xffL) << 16) |
      ((b(i + 6) & 0xffL) << 8) | (b(i + 7) & 0xffL)

  @publicInBinary private[Slice] def leShort(s: Slice[Read]^, o: Int): Short =
    within(s, o, 2, "readLE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    (((b(i + 1) & 0xff) << 8) | (b(i) & 0xff)).toShort

  @publicInBinary private[Slice] def leInt(s: Slice[Read]^, o: Int): Int =
    within(s, o, 4, "readLE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    ((b(i + 3) & 0xff) << 24) | ((b(i + 2) & 0xff) << 16) | ((b(i + 1) & 0xff) << 8) | (b(i) & 0xff)

  @publicInBinary private[Slice] def leLong(s: Slice[Read]^, o: Int): Long =
    within(s, o, 8, "readLE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    ((b(i + 7) & 0xffL) << 56) | ((b(i + 6) & 0xffL) << 48) | ((b(i + 5) & 0xffL) << 40) |
      ((b(i + 4) & 0xffL) << 32) | ((b(i + 3) & 0xffL) << 24) | ((b(i + 2) & 0xffL) << 16) |
      ((b(i + 1) & 0xffL) << 8) | (b(i) & 0xffL)

  @publicInBinary private[Slice] def putBeShort(s: Slice[Write]^, o: Int, v: Short): Unit =
    within(s, o, 2, "writeBE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    b(i) = (v >>> 8).toByte
    b(i + 1) = v.toByte

  @publicInBinary private[Slice] def putBeInt(s: Slice[Write]^, o: Int, v: Int): Unit =
    within(s, o, 4, "writeBE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    b(i) = (v >>> 24).toByte
    b(i + 1) = (v >>> 16).toByte
    b(i + 2) = (v >>> 8).toByte
    b(i + 3) = v.toByte

  @publicInBinary private[Slice] def putBeLong(s: Slice[Write]^, o: Int, v: Long): Unit =
    within(s, o, 8, "writeBE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    b(i) = (v >>> 56).toByte
    b(i + 1) = (v >>> 48).toByte
    b(i + 2) = (v >>> 40).toByte
    b(i + 3) = (v >>> 32).toByte
    b(i + 4) = (v >>> 24).toByte
    b(i + 5) = (v >>> 16).toByte
    b(i + 6) = (v >>> 8).toByte
    b(i + 7) = v.toByte
  end putBeLong

  @publicInBinary private[Slice] def putLeShort(s: Slice[Write]^, o: Int, v: Short): Unit =
    within(s, o, 2, "writeLE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    b(i) = v.toByte
    b(i + 1) = (v >>> 8).toByte

  @publicInBinary private[Slice] def putLeInt(s: Slice[Write]^, o: Int, v: Int): Unit =
    within(s, o, 4, "writeLE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    b(i) = v.toByte
    b(i + 1) = (v >>> 8).toByte
    b(i + 2) = (v >>> 16).toByte
    b(i + 3) = (v >>> 24).toByte

  @publicInBinary private[Slice] def putLeLong(s: Slice[Write]^, o: Int, v: Long): Unit =
    within(s, o, 8, "writeLE out of range")
    val b = s.unsafeArray
    val i = s.unsafeOffset + o
    b(i) = v.toByte
    b(i + 1) = (v >>> 8).toByte
    b(i + 2) = (v >>> 16).toByte
    b(i + 3) = (v >>> 24).toByte
    b(i + 4) = (v >>> 32).toByte
    b(i + 5) = (v >>> 40).toByte
    b(i + 6) = (v >>> 48).toByte
    b(i + 7) = (v >>> 56).toByte
  end putLeLong

  // The platform seam `codec.UTF8` reads and writes through: unchecked byte access, and a `String` built
  // straight from the viewed range.
  private[boilerplate] inline def byteAt(s: Slice[Read]^, i: Int): Int = s.unsafeArray(s.unsafeOffset + i) & 0xff

  private[boilerplate] inline def putAt(s: Slice[Write]^, i: Int, b: Int): Unit = s.unsafeArray(s.unsafeOffset + i) = b.toByte

  private[boilerplate] def decodeString(s: Slice[Read]^): String =
    new String(s.unsafeArray, s.unsafeOffset, s.length, StandardCharsets.UTF_8)

  private[boilerplate] def decodeString(s: Slice[Read]^, from: Int, until: Int): String =
    new String(s.unsafeArray, s.unsafeOffset + from, until - from, StandardCharsets.UTF_8)
end Slice
