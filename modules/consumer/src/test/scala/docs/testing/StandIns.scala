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
package docs.testing

import cats.Eq

import boilerplate.*

// What testing.md leaves to its reader: the `Port` of values.md, as the reader's own program declares it, and an
// error for the laws.
final case class PortError(detail: String) extends TypedError(detail, None)

opaque type Port = Int
object Port extends OpaqueType[Port, Int], OpaqueType.Eq[Port], OpaqueType.Codec[Port, Int]:
  type Error = PortError
  protected inline def wrap(repr: Int): Port = repr
  extension (port: Port) def value: Int = port
  protected def validate(repr: Int): Either[PortError, Int] =
    if repr >= 1 && repr <= 65535 then Right(repr) else Left(PortError("not 1 to 65535"))
  inline def apply(inline repr: Int): Port =
    inline if repr < 1 || repr > 65535 then compiletime.error("not 1 to 65535") else wrap(repr)

final case class LawError(code: Int) extends TypedError(s"law error $code", None)
object LawError:
  given eq: Eq[LawError] = Eq.fromUniversalEquals
