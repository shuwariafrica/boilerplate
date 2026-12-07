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
package boilerplate.testkit

import boilerplate.OpaqueType

/** The throwing doors for test sources, over every companion: `X.ofUnsafe(repr)` and
  * `X.parseUnsafe(text)`, for a generator's in-range values and for values the operating system
  * supplies. Brought in by `import boilerplate.testkit.fixtures.*`; a wildcard import of
  * `boilerplate.testkit` brings this object's name, not its extensions.
  *
  * A companion that extends [[boilerplate.OpaqueType$.Unsafe OpaqueType.Unsafe]] or
  * [[boilerplate.OpaqueType$.Wire$.Unsafe OpaqueType.Wire.Unsafe]] keeps its own member, which is
  * found before these.
  */
object fixtures:

  extension [A, Repr](companion: OpaqueType[A, Repr])
    /** Validated construction, throwing the companion's refusal. */
    inline def ofUnsafe(repr: Repr): A =
      companion.of(repr) match
        case Right(a) => a
        case Left(e)  => throw e // scalafix:ok DisableSyntax.throw

  extension [A](companion: OpaqueType.Wire[A])
    /** Validated construction from text, throwing the companion's refusal. */
    inline def parseUnsafe(text: String): A =
      companion.parse(text) match
        case Right(a) => a
        case Left(e)  => throw e // scalafix:ok DisableSyntax.throw
end fixtures
