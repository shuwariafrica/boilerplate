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
package boilerplate.crossmod

import munit.FunSuite

import boilerplate.*

// Sits in a child package rather than `boilerplate` so the opaque types' underlying representation
// is abstract here, exercising that the trait's final `inline` bodies - which call the PROTECTED
// `wrap` and the package-private `validated` - expand soundly at a call site outside the defining scope.
class CrossModuleValueSuite extends FunSuite:

  test("of round-trips through value for a String-based opaque"):
    val constructed = NonEmptyString.of("hello")
    assertEquals(constructed.map(_.value), Right("hello"))

  test("of round-trips through value for an Int-based opaque"):
    val constructed = PositiveInt.of(42)
    assertEquals(constructed.map(PositiveInt.value), Right(42))

  test("of returns Left for invalid input across the boundary"):
    assert(NonEmptyString.of("").isLeft)

  test("of round-trips for a custom-error opaque"):
    val original = "user@domain.com"
    val constructed = Email.of(original)
    assertEquals(constructed.map(_.value), Right(original))

  test("an opted-in ofUnsafe constructs and value extracts across the boundary"):
    val value: NonEmptyString = NonEmptyString.ofUnsafe("hello")
    val underlying: String = value.value
    assertEquals(underlying, "hello")

  test("an opted-in ofUnsafe throws across the boundary"):
    intercept[IllegalArgumentException]:
      NonEmptyString.ofUnsafe("")

  test("a phantom family's value reads across the boundary"):
    val wrapped = Distance.Metres(100.0)
    val result: Double = wrapped.value
    assertEquals(result, 100.0)

  test("the compile-time apply expands at a call site outside the defining scope"):
    assertEquals(CheckedPositive(7).value, 7)

  test("wrap stays inaccessible from another package"):
    val errors = scala.compiletime.testing.typeCheckErrors:
      """
      boilerplate.PositiveInt.wrap(0)
      """
    assert(errors.exists(_.message.contains("protected method wrap can only be accessed from object PositiveInt")),
           errors.map(_.message).mkString("\n")
    )

  test("SecretToken constructs and extracts across the boundary"):
    val token = SecretToken("my-secret")
    val underlying: String = SecretToken.value(token)
    assertEquals(underlying, "my-secret")

end CrossModuleValueSuite
