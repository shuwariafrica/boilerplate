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

import munit.FunSuite

// Two roots sharing a sealed facet, and a third root.
sealed trait Slow extends TypedError
sealed abstract class AErr(m: String) extends TypedError(m, None)
object AErr:
  case object X extends AErr("x"), Slow
sealed abstract class BErr(m: String) extends TypedError(m, None)
object BErr:
  case object Y extends BErr("y"), Slow
sealed abstract class CErr(m: String) extends TypedError(m, None)
object CErr:
  case object Z extends CErr("z")

// What TypedError.related leaves to base-wide equality: each compiles and is false. A facet may be
// any root, a tuple pools its parts' roots, and a channel nested in Option or a Seq reaches the
// given as a channel rather than a join.
class ResidualSuite extends FunSuite:

  private val both: Either[PortError | HostError, Int] = Left(PortError.Range)

  test("a channel joined at a facet against a third root's refusal compiles and is false"):
    assert(!((Left(AErr.X): Either[AErr.X.type | BErr.Y.type, Int]) == Left(CErr.Z)))

  test("a facet value against a root none of its refusals belong to compiles and is false"):
    val slow: Slow = AErr.X
    assert(!(slow == CErr.Z))

  test("a tuple holding the wrong concept in one position compiles and is false"):
    val a: Either[PortError, Int] = Left(PortError.Range)
    val b: Either[HostError, Int] = Left(HostError.Empty)
    assert(!((a, b) == (Left(PortError.Range), Left(TokenError.Form))))

  test("a channel nested in List or Option against the wrong concept compiles and is false"):
    assert(!(List(both) == List(Left(TokenError.Form))))
    assert(!(Option(both) == Some(Left(TokenError.Form))))

end ResidualSuite
