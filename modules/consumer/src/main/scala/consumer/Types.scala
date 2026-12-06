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
package consumer

import boilerplate.OpaqueType

// The rows name the base through `import consumer.*`, as a consumer's own error module would.
type TypedError = boilerplate.TypedError

// A component type with no throwing door.
opaque type Port = Int
sealed abstract class PortError(message: String) extends TypedError(message, None)
object PortError:
  case object Range extends PortError("port outside 1 to 65535")

object Port extends OpaqueType[Port, Int], OpaqueType.Eq[Port], OpaqueType.Codec[Port, Int]:
  type Error = PortError
  protected inline def wrap(repr: Int): Port = repr
  extension (port: Port) def value: Int = port
  protected def validate(repr: Int): Either[PortError, Int] =
    if repr >= 1 && repr <= 65535 then Right(repr) else Left(PortError.Range)
  inline def apply(inline repr: Int): Port =
    inline if repr < 1 || repr > 65535 then scala.compiletime.error("port outside 1 to 65535") else wrap(repr)

// A normalising component type whose author offers the throwing twin.
opaque type Label = String
sealed abstract class LabelError(message: String) extends TypedError(message, None)
object LabelError:
  case object Empty extends LabelError("a label is empty")
  final case class At(index: Int) extends LabelError("a label holds a character outside a-z, 0-9 and '-'")

object Label extends OpaqueType.Unsafe[Label, String], OpaqueType.Eq[Label]:
  type Error = LabelError
  protected inline def wrap(repr: String): Label = repr
  extension (label: Label) def value: String = label
  protected def validate(repr: String): Either[LabelError, String] =
    val lower = repr.trim.nn.toLowerCase.nn
    if lower.isEmpty then Left(LabelError.Empty)
    else
      lower.indexWhere(c => !(c.isLetterOrDigit || c == '-')) match
        case -1 => Right(lower)
        case i  => Left(LabelError.At(i))
  inline def apply(inline repr: String): Label =
    inline if repr == "" then scala.compiletime.error("a label is empty") else wrap(repr)
end Label

// A wire-text type with no throwing door.
opaque type Hostname = String
sealed abstract class HostError(message: String) extends TypedError(message, None)
object HostError:
  case object Empty extends HostError("a hostname is empty")
  case object Label extends HostError("a hostname label is empty or longer than 63")

object Hostname extends OpaqueType.Wire[Hostname], OpaqueType.Eq[Hostname]:
  type Error = HostError
  protected inline def wrap(text: String): Hostname = text
  extension (host: Hostname) def value: String = host
  protected def validate(text: String): Either[HostError, String] =
    if text.isEmpty then Left(HostError.Empty)
    else
      val labels = text.split('.')
      if labels.exists(l => l.isEmpty || l.length > 63) then Left(HostError.Label) else Right(text.toLowerCase.nn)
  inline def apply(inline text: String): Hostname =
    inline if text == "" then scala.compiletime.error("a hostname is empty") else wrap(text)

// A wire-text type whose author offers the throwing twin.
opaque type Token = String
sealed abstract class TokenError(message: String) extends TypedError(message, None)
object TokenError:
  case object Form extends TokenError("a token is not base64url")

object Token extends OpaqueType.Wire.Unsafe[Token]:
  type Error = TokenError
  protected inline def wrap(text: String): Token = text
  extension (token: Token) def value: String = token
  protected def validate(text: String): Either[TokenError, String] =
    if text.nonEmpty && text.forall(c => c.isLetterOrDigit || c == '-' || c == '_') then Right(text)
    else Left(TokenError.Form)
  inline def apply(inline text: String): Token = wrap(text)
