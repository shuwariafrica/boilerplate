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
package boilerplate.effect

import cats.syntax.all.*
import munit.FunSuite

import boilerplate.OpaqueType
import boilerplate.TypedError

sealed abstract class SyntaxPortError(message: String) extends TypedError(message, None)
object SyntaxPortError:
  case object Range extends SyntaxPortError("port outside 1 to 65535")

opaque type SyntaxPort = Int
object SyntaxPort extends OpaqueType[SyntaxPort, Int], OpaqueType.Eq[SyntaxPort]:
  type Error = SyntaxPortError
  protected inline def wrap(repr: Int): SyntaxPort = repr
  extension (port: SyntaxPort) def value: Int = port
  protected def validate(repr: Int): Either[SyntaxPortError, Int] =
    if repr >= 1 && repr <= 65535 then Right(repr) else Left(SyntaxPortError.Range)
  inline def apply(inline repr: Int): SyntaxPort =
    inline if repr < 1 || repr > 65535 then scala.compiletime.error("port outside 1 to 65535") else wrap(repr)

// Effect code imports cats' syntax, which adds `.as` and `.some` to every value; `value` is read
// beside them.
class OpaqueValueSyntaxSuite extends FunSuite:

  test("with cats' syntax imported, x.value is still the representation"):
    val port = SyntaxPort(8080)
    assertEquals(Option(port).as(port.value), Some(8080))
    assertEquals(port.value.some, Some(8080))
