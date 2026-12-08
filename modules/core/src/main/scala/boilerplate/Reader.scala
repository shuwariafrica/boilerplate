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
import scala.annotation.tailrec
import scala.compiletime.erasedValue
import scala.compiletime.error
import scala.language.experimental.captureChecking

import boilerplate.codec.UTF8

/** Reads bytes in order, each read taking the next bytes and moving past them, for input whose
  * structure the input itself claims: wire data an attacker may shape. Made by
  * [[Reader$.parse parse]], and valid inside its function.
  *
  * A read the bytes left cannot satisfy ends the whole parse with [[ReadError.Truncated]], so no
  * read returns a value the input does not hold, and a read returns its value with nothing to
  * unwrap. A [[child]] reads a part of the input on its own and cannot read past the part, so a
  * length a nested structure claims is held to its parent's.
  *
  * `P` is the input's permission, which the views a reader hands out keep.
  */
final class Reader[+P <: Read] private (
  // Visible to the package for the readers that join it - code points, order-preserving decodings - as extensions
  // over `view` and `take`.
  private[boilerplate] val view: Slice[P]^,
  // The parse this reader belongs to, which every exit names.
  private val scope: Reader.Scope,
  private var at: Int, // scalafix:ok DisableSyntax.var
  private val limit: Int
):
  /** The offset of the next byte, counted from the start of the parse's input. */
  def position: Int = at

  /** The bytes this reader has left. */
  def remaining: Int = limit - at

  /** The next byte, unsigned. */
  def u8(): Int =
    val o = take(1)
    Slice.byteAt(view, o)

  /** The next `Short`, `Int`, `Long`, `Float` or `Double` (per `A`), big-endian. */
  inline def readBE[A](): A =
    inline erasedValue[A] match
      case _: Short  => beShort(take(2)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _: Int    => beInt(take(4)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _: Long   => beLong(take(8)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _: Float  => java.lang.Float.intBitsToFloat(beInt(take(4))).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _: Double => java.lang.Double.longBitsToDouble(beLong(take(8))).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _         => error("Reader.readBE reads a Short, Int, Long, Float or Double")

  /** The next scalar, little-endian; see [[readBE]]. */
  inline def readLE[A](): A =
    inline erasedValue[A] match
      case _: Short  => leShort(take(2)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _: Int    => leInt(take(4)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _: Long   => leLong(take(8)).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _: Float  => java.lang.Float.intBitsToFloat(leInt(take(4))).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _: Double => java.lang.Double.longBitsToDouble(leLong(take(8))).asInstanceOf[A] // scalafix:ok DisableSyntax.asInstanceOf
      case _         => error("Reader.readLE reads a Short, Int, Long, Float or Double")

  /** The next `width` bytes as an unsigned big-endian number: a length or an integer whose width
    * the input states. A width outside 1 to 8, which no `Long` holds, is refused as
    * [[ReadError.Invalid]].
    */
  def readBE(width: Int): Long =
    if width < 1 || width > 8 then exit(ReadError.Invalid(at, s"width $width outside 1 to 8 bytes"))
    val o = take(width)
    @tailrec def go(i: Int, acc: Long): Long = if i == width then acc else go(i + 1, (acc << 8) | Slice.byteAt(view, o + i))
    go(0, 0L)

  /** The next `n` bytes, as a view with the input's permission. */
  def bytes(n: Int): Slice[P]^{this} =
    val o = take(n)
    view.slice(o, o + n)

  /** The next `n` bytes as text, refused as [[ReadError.Invalid]] where they are not well-formed
    * UTF-8.
    */
  def text(n: Int): String =
    val o = take(n)
    UTF8.decode(view.slice(o, o + n)) match
      case Right(s) => s
      case Left(m)  => exit(ReadError.Invalid(o, m.getMessage.nn))

  /** Moves past the next `n` bytes. */
  def skip(n: Int): Unit =
    val _ = take(n)

  /** Every byte left, as a view, moving to the end. */
  def rest(): Slice[P]^{this} = bytes(remaining)

  /** A reader of the next `n` bytes alone, this reader moving past them: what the child reads past
    * them is truncated, whatever the input holds after them.
    */
  def child(n: Int): Reader[P]^{this} =
    val o = take(n)
    new Reader(view, scope, o, o + n)

  /** Refuses bytes left over, as [[ReadError.Trailing]]: where a format's structure must take its
    * input whole.
    */
  def end(): Unit = if at != limit then exit(ReadError.Trailing(at, limit - at))

  /** Ends the parse with [[ReadError.Invalid]] at this reader's position: the input broke a rule of
    * its format.
    */
  def refuse(detail: String): Nothing = exit(ReadError.Invalid(at, detail))

  // The offset of the next `n` bytes, moving past them; `at + n` is never formed, so no claimed length wraps.
  @publicInBinary private[boilerplate] def take(n: Int): Int =
    if n >= 0 && n <= limit - at then
      val o = at
      at = o + n
      o
    else if n < 0 then exit(ReadError.Invalid(at, s"negative length $n"))
    else exit(ReadError.Truncated(at, n, limit - at))

  // A reader kept past its parse raises an ordinary defect: an exit there has no parse to leave, and as a
  // `ControlThrowable` cats-effect would take it as fatal.
  private def exit(e: ReadError): Nothing =
    if scope.open then throw new Reader.Exit(scope, e)
    else throw new IllegalStateException("a Reader read outside its Reader.parse: " + e.getMessage) // scalafix:ok DisableSyntax.throw

  @publicInBinary private[boilerplate] def beShort(o: Int): Short =
    ((Slice.byteAt(view, o) << 8) | Slice.byteAt(view, o + 1)).toShort

  @publicInBinary private[boilerplate] def beInt(o: Int): Int =
    (Slice.byteAt(view, o) << 24) | (Slice.byteAt(view, o + 1) << 16) | (Slice.byteAt(view, o + 2) << 8) |
      Slice.byteAt(view, o + 3)

  @publicInBinary private[boilerplate] def beLong(o: Int): Long =
    (beInt(o).toLong << 32) | (beInt(o + 4).toLong & 0xffffffffL)

  @publicInBinary private[boilerplate] def leShort(o: Int): Short =
    ((Slice.byteAt(view, o + 1) << 8) | Slice.byteAt(view, o)).toShort

  @publicInBinary private[boilerplate] def leInt(o: Int): Int =
    (Slice.byteAt(view, o + 3) << 24) | (Slice.byteAt(view, o + 2) << 16) | (Slice.byteAt(view, o + 1) << 8) |
      Slice.byteAt(view, o)

  @publicInBinary private[boilerplate] def leLong(o: Int): Long =
    (leInt(o + 4).toLong << 32) | (leInt(o).toLong & 0xffffffffL)
end Reader

object Reader:
  /** Runs `f` on a reader of `bytes`, giving its result, or the [[ReadError]] that ended the parse.
    * A parse inside `f` is its own: a refusal from a reader of this parse leaves this parse,
    * wherever it is read.
    */
  // Not `inline`: inlining substitutes `f` at the call site, where the capture constraint is not enforced.
  def parse[P <: Read, A](bytes: Slice[P]^)(f: Reader[P]^ => A): Either[ReadError, A] =
    val scope = Scope()
    val root = new Reader(bytes, scope, 0, bytes.length)
    try Right(f(root))
    catch case e: Exit if e.scope eq scope => Left(e.error)
    finally scope.open = false

  // A parse's identity, which its readers carry and its exits name, open until the parse returns.
  final private[boilerplate] class Scope:
    @volatile var open: Boolean = true // scalafix:ok DisableSyntax.var

  // How a refusal leaves its parse with no stack trace. A `ControlThrowable`, so a `NonFatal` handler in the parse's
  // function does not take it; its message says what happened should it escape a reader used outside its parse.
  final private[boilerplate] class Exit(val scope: AnyRef, val error: ReadError)
      extends scala.util.control.ControlThrowable("a Reader refused its input outside its Reader.parse")
end Reader

/** Why a [[Reader]] refused its input. Each case names the offset, from the start of the parse's
  * input, where it stopped.
  */
sealed abstract class ReadError(message: String) extends TypedError(message, None)

object ReadError:
  /** A read at `at` needed `needed` bytes and its reader had `available` left. */
  final case class Truncated(at: Int, needed: Int, available: Int)
      extends ReadError(s"truncated: $needed bytes needed at offset $at, $available left")

  /** The input broke a rule of its format at `at`. */
  final case class Invalid(at: Int, detail: String) extends ReadError(s"invalid at offset $at: $detail")

  /** `remaining` bytes were left at `at` where the structure had to take the input whole. */
  final case class Trailing(at: Int, remaining: Int) extends ReadError(s"$remaining bytes left over at offset $at")
