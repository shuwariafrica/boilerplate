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

import cats.*
import cats.effect.*
import cats.effect.testkit.TestInstances as CatsEffectTestInstances
import cats.laws.discipline.SemigroupalTests.Isomorphisms
import org.scalacheck.Cogen
import org.scalacheck.Prop
import org.scalacheck.util.Pretty

import boilerplate.ErrorTest
import boilerplate.effect.Eff

/** cats-effect's test instances, extended to [[boilerplate.effect.Eff Eff]] for discipline's laws.
  * Equality, `Cogen` and printing run an effect under the `Ticker` and compare its reified
  * `Either`, so each takes an `ErrorTest` for the law's concrete error.
  */
trait EffTestInstances extends CatsEffectTestInstances with EffGenerators:

  given eqEff: [E <: Throwable: Eq, A: Eq] => (Ticker, ErrorTest[E]) => Eq[Eff[E, A]] =
    Eq.by[Eff[E, A], IO[Either[E, A]]](_.either.absolve)(using eqIOA[Either[E, A]])

  given cogenEff: [E <: Throwable: Cogen, A: Cogen] => (Ticker, ErrorTest[E]) => Cogen[Eff[E, A]] =
    cogenIO[Either[E, A]].contramap(_.either.absolve)

  given prettyEff: [E <: Throwable, A] => (Ticker, ErrorTest[E]) => (Eff[E, A] => Pretty) =
    eff => Pretty(_ => unsafeRun(eff.either.absolve).toString)

  given isomorphismsEff: [E <: Throwable] => Isomorphisms[Eff.Of[E]] =
    Isomorphisms.invariant[Eff.Of[E]]

  /** A property that holds only when the effect completes with `true` under the `Ticker`; a typed
    * failure, a defect, cancellation or no completion fails it.
    */
  given effBooleanToProp: [E <: Throwable] => (Ticker, ErrorTest[E]) => Conversion[Eff[E, Boolean], Prop] =
    eff => Prop(unsafeRun(eff.either.absolve).fold(false, _ => false, _.fold(false)(_.fold(_ => false, identity))))
end EffTestInstances

/** The instances, for `import boilerplate.effect.testkit.EffTestInstances.given`. */
object EffTestInstances extends EffTestInstances
