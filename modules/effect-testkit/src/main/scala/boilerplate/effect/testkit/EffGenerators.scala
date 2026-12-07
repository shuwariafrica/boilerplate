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
package boilerplate.effect.testkit

import cats.effect.*
import org.scalacheck.Arbitrary

import boilerplate.effect.Eff

/** ScalaCheck's `Arbitrary` for [[boilerplate.effect.Eff Eff]], generated from an
  * `IO[Either[E, A]]`: each `Left` becomes the effect's typed failure.
  */
trait EffGenerators:

  given arbitraryEff: [E <: Throwable, A] => (arbIO: Arbitrary[IO[Either[E, A]]]) => Arbitrary[Eff[E, A]] =
    Arbitrary(arbIO.arbitrary.map(Eff.lift(_)))

/** The generators, for `import boilerplate.effect.testkit.EffGenerators.given`. */
object EffGenerators extends EffGenerators
