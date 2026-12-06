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
package fixturesuse

import boilerplate.OpaqueType
import boilerplate.TypedError
import boilerplate.codec.ASCII

// Companions as a consumer's main sources write them, outside `boilerplate`: one with no throwing
// member, a normalising wire type with none, one that opts into the twin, and one whose own
// `ofUnsafe` differs from the door's.

sealed abstract class PortError(message: String) extends TypedError(message, None)
object PortError:
  case object Range extends PortError("port outside 1 to 65535")

opaque type Port = Int
object Port extends OpaqueType[Port, Int], OpaqueType.Eq[Port]:
  type Error = PortError
  protected inline def wrap(repr: Int): Port = repr
  extension (port: Port) def value: Int = port
  protected def validate(repr: Int): Either[PortError, Int] =
    if repr >= 1 && repr <= 65535 then Right(repr) else Left(PortError.Range)
  inline def apply(inline repr: Int): Port =
    inline if repr < 1 || repr > 65535 then scala.compiletime.error("port outside 1 to 65535") else wrap(repr)

sealed abstract class HostError(message: String) extends TypedError(message, None)
object HostError:
  case object Empty extends HostError("a hostname is empty")

opaque type Hostname = String
object Hostname extends OpaqueType.Wire[Hostname], OpaqueType.Eq[Hostname]:
  type Error = HostError
  protected inline def wrap(text: String): Hostname = text
  extension (host: Hostname) def value: String = host
  protected def validate(text: String): Either[HostError, String] =
    if text.isEmpty then Left(HostError.Empty) else Right(ASCII.lower(text))
  inline def apply(inline text: String): Hostname =
    inline if text == "" then scala.compiletime.error("a hostname is empty") else wrap(text)

sealed abstract class LabelError(message: String) extends TypedError(message, None)
object LabelError:
  case object Empty extends LabelError("a label is empty")

opaque type Label = String
object Label extends OpaqueType.Unsafe[Label, String], OpaqueType.Eq[Label]:
  type Error = LabelError
  protected inline def wrap(repr: String): Label = repr
  extension (label: Label) def value: String = label
  protected def validate(repr: String): Either[LabelError, String] =
    val lower = ASCII.lower(repr.trim.nn)
    if lower.isEmpty then Left(LabelError.Empty) else Right(lower)
  inline def apply(inline repr: String): Label =
    inline if repr == "" then scala.compiletime.error("a label is empty") else wrap(repr)

opaque type Probe = Int
object Probe extends OpaqueType[Probe, Int]:
  type Error = PortError
  protected inline def wrap(repr: Int): Probe = repr
  extension (p: Probe) def value: Int = p
  inline def apply(inline repr: Int): Probe = wrap(repr)
  protected def validate(repr: Int): Either[PortError, Int] = Right(repr)
  def ofUnsafe(repr: Int): String = if repr == wrap(repr).value then "member" else "other"
