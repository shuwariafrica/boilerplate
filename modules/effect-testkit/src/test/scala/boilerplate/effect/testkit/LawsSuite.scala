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

import munit.Location
import munit.ScalaCheckSuite
import munit.TestOptions
import org.typelevel.discipline.Laws

// discipline-munit's `checkAll`, registering each law of a rule set as a property named
// `<rule set>: <law>`. Its 2.0.0, the latest, is built against munit-scalacheck 1.0.0, and under
// `-Wall` the initialisation checker refuses the stale body it inherits; retire this for a release
// built against the munit-scalacheck the build uses.
trait LawsSuite extends ScalaCheckSuite:

  def checkAll(name: String, ruleSet: Laws#RuleSet)(using Location): Unit =
    checkAll(new TestOptions(name, Set.empty, summon[Location]), ruleSet)

  def checkAll(options: TestOptions, ruleSet: Laws#RuleSet)(using Location): Unit =
    ruleSet.all.properties.foreach((law, prop) => property(options.withName(s"${options.name}: $law"))(prop))
