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

import scala.annotation.publicInBinary
import scala.quoted.*

// What `Eff.delay` and `Eff.blocking` run: the value an `Either` expression decides, with each `Right(a)` the
// expression ends in replaced by `a` and each `Left(e)` by `throw e`, through its blocks, conditionals and matches,
// so no `Either` is built where the expression shows which side it takes. Scala Native keeps the `Right` and its
// boxed value that the JVM's compiler removes; any other ending is matched as built.
@publicInBinary private[effect] object Decided:
  def value[E <: Throwable: Type, A: Type](ea: Expr[Either[E, A]])(using q: Quotes): Expr[A] =
    import q.reflect.*
    given CanEqual[Symbol, Symbol] = CanEqual.derived
    val rightApply = Symbol.requiredModule("scala.util.Right").methodMember("apply").head
    val leftApply = Symbol.requiredModule("scala.util.Left").methodMember("apply").head

    // Bound to a value first, so the match is over an Either alone and never over the shape of the caller's tree.
    def matched(t: Term): Term =
      '{
        val built: Either[E, A] = ${ t.asExprOf[Either[E, A]] }
        built match
          case Right(a) => a
          case Left(e)  => throw e // scalafix:ok DisableSyntax.throw
      }.asTerm

    def side(t: Term): Option[(Boolean, Term)] = t match
      case Apply(fun, List(arg)) if fun.symbol == rightApply => Some((true, arg))
      case Apply(fun, List(arg)) if fun.symbol == leftApply  => Some((false, arg))
      case _                                                 => None

    def decide(t: Term): Term = t match
      case Inlined(call, bindings, body) => Inlined(call, bindings, decide(body))
      case Block(stats, expr)            => Block(stats, decide(expr))
      case If(cond, thenp, elsep)        => If(cond, decide(thenp), decide(elsep))
      case Match(selector, cases)        => Match(selector, cases.map(c => CaseDef(c.pattern, c.guard, decide(c.rhs))))
      case Typed(expr, _)                => decide(expr)
      case _                             =>
        side(t) match
          case Some((true, a))  => Typed(a, TypeTree.of[A])
          case Some((false, e)) => '{ throw ${ e.asExprOf[E] } }.asTerm // scalafix:ok DisableSyntax.throw
          case None             => matched(t)

    decide(ea.asTerm).asExprOf[A]
  end value
end Decided
