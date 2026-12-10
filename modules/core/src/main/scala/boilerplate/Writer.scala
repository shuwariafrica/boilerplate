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

import scala.annotation.publicInBinary
import scala.compiletime.erasedValue
import scala.compiletime.error
import scala.language.experimental.captureChecking

import boilerplate.codec.Malformed
import boilerplate.codec.UTF8

/** Writes bytes in order into memory that grows to hold them: a layout of scalars, bytes and text,
  * built by [[Writer$.build build]], or into the caller's array by [[Writer$.into into]], and valid
  * inside its function. Text that UTF-8 cannot encode ends the build with `Malformed`.
  */
final class Writer private (
  // Visible to the package for the writers that join it - order-preserving encodings - as extensions over `buffer`
  // and `take`.
  private[boilerplate] var buffer: Array[Byte], // scalafix:ok DisableSyntax.var
  private var at: Int, // scalafix:ok DisableSyntax.var
  private val scope: Writer.Scope
):
  // The caller's array `into` began in, and how much of it this writer wrote before growing past it: a view of those
  // bytes reads bytes written over, whichever memory the writer writes now.
  private var origin: Array[Byte] = Writer.Detached // scalafix:ok DisableSyntax.var
  private var originWritten: Int = 0 // scalafix:ok DisableSyntax.var

  /** The number of bytes written. */
  def position: Int = at

  /** Writes the low 8 bits of `v`. */
  def u8(v: Int): Unit =
    val o = take(1)
    buffer(o) = v.toByte

  /** Writes `v` - a `Short`, `Int`, `Long`, `Float` or `Double`, per `A` - big-endian. */
  inline def writeBE[A](v: A): Unit =
    inline erasedValue[A] match
      case _: Short => putBE(take(2), v.asInstanceOf[Short].toLong, 2) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Int   => putBE(take(4), v.asInstanceOf[Int].toLong, 4) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Long  => putBE(take(8), v.asInstanceOf[Long], 8) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Float => putBE(take(4), java.lang.Float.floatToRawIntBits(v.asInstanceOf[Float]).toLong, 4) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Double => putBE(take(8), java.lang.Double.doubleToRawLongBits(v.asInstanceOf[Double]), 8) // scalafix:ok DisableSyntax.asInstanceOf
      case _ => error("Writer.writeBE writes a Short, Int, Long, Float or Double")

  /** Writes a scalar little-endian; see [[writeBE]]. */
  inline def writeLE[A](v: A): Unit =
    inline erasedValue[A] match
      case _: Short => putLE(take(2), v.asInstanceOf[Short].toLong, 2) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Int   => putLE(take(4), v.asInstanceOf[Int].toLong, 4) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Long  => putLE(take(8), v.asInstanceOf[Long], 8) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Float => putLE(take(4), java.lang.Float.floatToRawIntBits(v.asInstanceOf[Float]).toLong, 4) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Double => putLE(take(8), java.lang.Double.doubleToRawLongBits(v.asInstanceOf[Double]), 8) // scalafix:ok DisableSyntax.asInstanceOf
      case _ => error("Writer.writeLE writes a Short, Int, Long, Float or Double")

  /** Writes `v` big-endian over bytes already written at `offset`: a length or a count known only
    * once what follows it is written, its place kept with [[reserve]]. Requires the bytes to lie
    * within those written.
    */
  inline def writeBE[A](offset: Int, v: A): Unit =
    inline erasedValue[A] match
      case _: Short => putBE(within(offset, 2), v.asInstanceOf[Short].toLong, 2) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Int   => putBE(within(offset, 4), v.asInstanceOf[Int].toLong, 4) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Long  => putBE(within(offset, 8), v.asInstanceOf[Long], 8) // scalafix:ok DisableSyntax.asInstanceOf
      case _        => error("Writer.writeBE at an offset writes a Short, Int or Long")

  /** Writes `v` little-endian over bytes already written at `offset`; see [[writeBE]]. */
  inline def writeLE[A](offset: Int, v: A): Unit =
    inline erasedValue[A] match
      case _: Short => putLE(within(offset, 2), v.asInstanceOf[Short].toLong, 2) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Int   => putLE(within(offset, 4), v.asInstanceOf[Int].toLong, 4) // scalafix:ok DisableSyntax.asInstanceOf
      case _: Long  => putLE(within(offset, 8), v.asInstanceOf[Long], 8) // scalafix:ok DisableSyntax.asInstanceOf
      case _        => error("Writer.writeLE at an offset writes a Short, Int or Long")

  /** Writes the bytes of `bytes`. A view of bytes this writer has already written over - in the
    * array given to [[Writer$.into into]], before or after the build grew past it - raises, since
    * they are no longer the view's.
    */
  def bytes(bytes: Slice[Read]^): Unit =
    Check(
      !Slice.overlaps(bytes, buffer, at) && !Slice.overlaps(bytes, origin, originWritten),
      "a view of bytes this writer has written over: write it in this build, reserving its header, or in other memory"
    )
    val o = take(bytes.length)
    val _ = bytes.copyInto(Slice.of(buffer, o, bytes.length))

  /** Writes `text` as UTF-8, returning the number of bytes written. An unpaired surrogate ends the
    * build with `Malformed`.
    */
  def text(text: String): Int =
    val n = UTF8.needed(text)
    if n < 0 then exit(UTF8.unpaired((-(n + 1)).toInt))
    val o = take(if n > Int.MaxValue then Int.MaxValue else n.toInt)
    UTF8.fill(text, buffer, o)
    n.toInt

  /** Writes `n` zero bytes and returns their offset, to be filled by the offset forms of
    * [[writeBE]] and [[writeLE]].
    */
  def reserve(n: Int): Int =
    Check(n >= 0, "reserve takes a non-negative count")
    val o = take(n)
    // Memory a caller passes to `into` holds earlier bytes, so the reserved ones are zeroed here, not assumed.
    java.util.Arrays.fill(buffer, o, o + n, 0.toByte)
    o

  // The offset of `n` more bytes, growing the buffer to hold them: doubled, or to what they need when that is more.
  @publicInBinary private[boilerplate] def take(n: Int): Int =
    val o = at
    if n > buffer.length - o then grow(n)
    at = o + n
    o

  private def grow(n: Int): Unit =
    if n > Writer.Most - at then exit(SliceError.TooLong(at.toLong + n))
    val need = at + n
    val doubled = if buffer.length > Writer.Most / 2 then Writer.Most else math.max(buffer.length * 2, 16)
    val next = new Array[Byte](math.max(need, doubled))
    System.arraycopy(buffer, 0, next, 0, at)
    if buffer eq origin then originWritten = at
    // In `into`, memory past the caller's array holds the message and is reached by nothing else once left: cleared as it
    // is left, so a secret built there leaves no copy the caller cannot wipe.
    else if !(origin eq Writer.Detached) then java.util.Arrays.fill(buffer, 0, at, 0.toByte)
    buffer = next

  // As Reader's: past its build a writer raises an ordinary defect.
  private def exit(e: Malformed | SliceError.TooLong): Nothing =
    if scope.open then throw new Writer.Exit(scope, e)
    else throw new IllegalStateException("a Writer wrote outside its Writer.build: " + e.getMessage) // scalafix:ok DisableSyntax.throw

  @publicInBinary private[boilerplate] def within(offset: Int, width: Int): Int =
    Check(offset >= 0 && offset <= at - width, "write past the bytes written")
    offset

  @publicInBinary private[boilerplate] def putBE(o: Int, v: Long, width: Int): Unit =
    @scala.annotation.tailrec
    def go(i: Int): Unit =
      if i < width then
        buffer(o + i) = (v >>> (8 * (width - 1 - i))).toByte
        go(i + 1)
    go(0)

  @publicInBinary private[boilerplate] def putLE(o: Int, v: Long, width: Int): Unit =
    @scala.annotation.tailrec
    def go(i: Int): Unit =
      if i < width then
        buffer(o + i) = (v >>> (8 * i)).toByte
        go(i + 1)
    go(0)

  // Hands the bytes written to the build's caller; whatever this writer does after leaves them as they are.
  private def finish(): Slice[Write] =
    val out = Slice.of(buffer, 0, at)
    buffer = Writer.Detached
    at = 0
    out
end Writer

object Writer:
  /** Runs `f` on a writer starting with room for 64 bytes, giving the bytes it wrote, which the
    * caller owns. Text that UTF-8 cannot encode ends the build with `Malformed`, and output past
    * `Int.MaxValue - 8` bytes with `TooLong`.
    */
  def build(f: Writer^ => Unit): Either[Malformed | SliceError.TooLong, Slice[Write]] = build(64)(f)

  /** As [[build(f* build]], starting with room for `capacity` bytes. */
  // Not `inline`: inlining substitutes `f` at the call site, where the capture constraint is not enforced.
  def build(capacity: Int)(f: Writer^ => Unit): Either[Malformed | SliceError.TooLong, Slice[Write]] =
    Check(capacity >= 0, "capacity must not be negative")
    val scope = Scope()
    val w = new Writer(new Array[Byte](capacity), 0, scope)
    try
      f(w)
      Right(w.finish())
    catch case e: Exit if e.scope eq scope => Left(e.error)
    finally scope.open = false

  /** Runs `f` on a writer over `buffer`, memory the caller holds and may use again, from its start,
    * giving a view of the bytes it wrote: in `buffer` when they fit, so the caller hands its own
    * memory to its I/O and nothing is allocated for them, and in fresh memory past it, grown as
    * [[Writer$.build(f* build]] grows, the view's length saying which. Refusals as `build`'s.
    *
    * When they fit, the view is `buffer`'s bytes, changed by its next use, another `into` among
    * them: copy it out before reusing `buffer` while anything still reads it. Past `buffer`, its
    * leading bytes are the message's first ones and the view is fresh memory, so a caller that
    * built a secret wipes both; the memory a build grows through, and a refused build's, is cleared
    * before it is let go. `f` reads no view of `buffer`'s bytes it has written over - one passed to
    * `bytes` raises - and starts no other `into` on `buffer`, which would write over this build's
    * bytes. To frame a message in `buffer`, reserve its header, write the message, and fill the
    * header in, in one build.
    */
  // Not `inline`: inlining substitutes `f` at the call site, where the capture constraint is not enforced.
  def into(buffer: Array[Byte])(f: Writer^ => Unit): Either[Malformed | SliceError.TooLong, Slice[Write]] =
    val scope = Scope()
    val w = new Writer(buffer, 0, scope)
    w.origin = buffer
    try
      f(w)
      Right(w.finish())
    catch case e: Exit if e.scope eq scope => Left(e.error)
    finally
      scope.open = false
      // A refusal or a raise after the build grew past `buffer` leaves the grown memory unreached: cleared before it goes.
      if !(w.buffer eq buffer) && !(w.buffer eq Detached) then java.util.Arrays.fill(w.buffer, 0, w.at, 0.toByte)
      // After a refusal too: the memory is the caller's, so a writer `f` kept must never reach it again, nor hold it.
      w.buffer = Detached
      w.at = 0
      w.origin = Detached
      w.originWritten = 0
    end try
  end into

  // The most bytes one array holds on every platform the library runs on.
  final private val Most = Int.MaxValue - 8

  // Where a writer's bytes go once its build has handed them over: nothing, so a write after grows fresh memory.
  private val Detached = new Array[Byte](0)

  final private[boilerplate] class Scope:
    @volatile var open: Boolean = true // scalafix:ok DisableSyntax.var

  final private[boilerplate] class Exit(val scope: AnyRef, val error: Malformed | SliceError.TooLong)
      extends scala.util.control.ControlThrowable("a Writer refused its input outside its Writer.build")
end Writer
