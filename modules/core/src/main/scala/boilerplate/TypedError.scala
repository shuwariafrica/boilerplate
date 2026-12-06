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
package boilerplate

import scala.quoted.*
import scala.util.control.NoStackTrace

/** Base for a module's typed-error root: a stack-trace-free `Exception` carrying a message and an
  * optional cause. Typed errors compare within a concept, by
  * [[boilerplate.TypedError$.related TypedError.related]].
  *
  * A typed error is a value on an error channel, raised at most once and matched on, never thrown
  * for a stack trace - so `NoStackTrace` is the shape, not an optimisation. The base is
  * deliberately not sealed: a module declares its own root over it, and that root, not this class,
  * is what exhaustivity checks against.
  *
  * A root is the outermost sealed class or case class below `TypedError`, else a final class or an
  * object. A concept rooted at a sealed trait gets a facet's behaviour: its members compare as
  * their own roots, and a value typed at the trait may be of any root.
  *
  * {{{
  * sealed abstract class StoreError(message: String, cause: Option[Throwable]) extends TypedError(message, cause)
  * object StoreError:
  *   case object Missing extends StoreError("missing", None)
  * }}}
  *
  * A payload-free arm is a plain `case object`: [[boilerplate.ErrorTest ErrorTest]] tests a
  * singleton by identity, so no companion class is needed to make it observable.
  */
abstract class TypedError(message: String, cause: Option[Throwable])
    extends Exception(message, cause.orNull[Throwable | Null])
    with NoStackTrace

/** The relational equality of typed errors, and the idempotent-wrap constructor. */
object TypedError:
  /** Compares typed errors with `==` and `!=` within a concept, and refuses the comparisons below
    * at compile time.
    *
    * A concept is a root: the outermost sealed class or case class below `TypedError`, else a final
    * class or an object. An enum is a sealed class. A sealed trait is not a root, since errors of
    * several roots may mix it in, so a value typed at one may be of any root. `TypedError` itself,
    * an open class, and a plain class with no sealed or case class above it name no root.
    *
    * Refused, each with its rule in the compiler's message: two sides holding errors of unrelated
    * roots; a side that names no root against errors of a root; two sides that name no root. A
    * union, and a channel such as `Either`, carries its members' roots, so a channel of two roots
    * compares with either root's error. Any other comparison between typed errors compiles.
    *
    * A value that names no root is narrowed to its root with a type pattern before it is compared,
    * or compared with `equals`. A plain class meant as one concept is made final, a case class, or
    * a member of a sealed root.
    *
    * A message naming `TypedError` or an open class where no value has that type comes from
    * comparing channels: the compiler widens a channel's union of errors to their common supertype,
    * and the comparison was refused for the other side's root, or for another part of the channels,
    * such as their success types.
    */
  transparent inline given related[L, R]: CanEqual[L, R] = ${ TypedErrorEquality.related[L, R] }

  /** Wraps `cause` through `construct`, unless it already is a `Root` - in which case it is
    * returned unchanged, so wrapping an error that has already crossed the boundary does not nest
    * it.
    *
    * {{{
    * object Unexpected:
    *   def apply(cause: Throwable): StoreError =
    *     TypedError.idempotent[StoreError, Unexpected](cause)(new Unexpected(_))
    * }}}
    */
  def idempotent[Root <: Throwable, Arm <: Root](cause: Throwable)(construct: Throwable => Arm)(using
    et: ErrorTest[Root]
  ): Root =
    if et.test(cause) then cause.asInstanceOf[Root] else construct(cause) // scalafix:ok DisableSyntax.asInstanceOf
end TypedError

@scala.annotation.publicInBinary
private[boilerplate] object TypedErrorEquality:
  def related[L: Type, R: Type](using Quotes): Expr[CanEqual[L, R]] =
    import quotes.reflect.*
    val base = TypeRepr.of[TypedError]
    val erasedRefusal = TypeRepr.of[ErasedRefusal]
    val nothing = TypeRepr.of[Nothing]
    def abstractError(t: TypeRepr): Boolean = t match
      case tr: TypeRef => !tr.typeSymbol.isClassDef && tr <:< base
      case _           => false
    def rootOf(e: TypeRepr): Option[Set[Symbol]] =
      val below = e.widen.baseClasses.filter(c => c.typeRef <:< base && !(c.typeRef =:= base))
      below.reverse.find(c => !c.flags.is(Flags.Trait) && (c.flags.is(Flags.Sealed) || c.flags.is(Flags.Case))) match
        case Some(root) => Some(Set(root))
        case None       =>
          below.headOption
            .filter(c => (c.flags.is(Flags.Final) || c.flags.is(Flags.Module)) && !c.flags.is(Flags.Trait))
            .map(c => Set(c))
    // None: may be any root. Some(roots): the roots the type's refusals belong to.
    def roots(t: TypeRepr): Option[Set[Symbol]] = t.dealias match
      case n if n =:= nothing => Some(Set.empty)
      case OrType(x, y)       => for a <- roots(x); b <- roots(y) yield a ++ b
      case AndType(x, y)      =>
        (roots(x), roots(y)) match
          case (Some(a), Some(b))            => Some(a ++ b)
          case (Some(a), None) if a.nonEmpty => Some(a)
          case (None, Some(b)) if b.nonEmpty => Some(b)
          case _                             => None
      case a if a =:= base       => None
      case a if abstractError(a) => rootOf(a)
      case e if e <:< base       => rootOf(e)
      case AppliedType(_, args)  =>
        args.map(roots).foldLeft(Option(Set.empty[Symbol]))((acc, r) => for a <- acc; b <- r yield a ++ b)
      case _ => Some(Set.empty)
    def refusals(t: TypeRepr): Boolean = t.dealias match
      case n if n =:= nothing => true
      case OrType(x, y)       => refusals(x) && refusals(y)
      case AndType(x, y)      => refusals(x) && refusals(y)
      case e                  => e <:< base
    def erase(t: TypeRepr): TypeRepr = t.dealias match
      case n if n =:= nothing   => n
      case e if e <:< base      => erasedRefusal
      case OrType(x, y)         => OrType(erase(x), erase(y))
      case AndType(x, y)        => AndType(erase(x), erase(y))
      case AppliedType(c, args) => c.appliedTo(args.map(erase))
      case other                => other
    // A refusal type whose class names no root: TypedError itself, an open class below it, or an intersection
    // holding one (a union's join, as a standard instance's parameter receives it).
    def rootlessClass(t: TypeRepr): Boolean = t.dealias match
      case AndType(x, y)                                            => roots(t).isEmpty && (rootlessClass(x) || rootlessClass(y))
      case e if e <:< base && !abstractError(e) && !(e =:= nothing) =>
        e.classSymbol.exists(c => !c.flags.is(Flags.Trait)) && rootOf(e).isEmpty
      case _ => false
    val (l, r) = (TypeRepr.of[L], TypeRepr.of[R])
    // A refusal expands to a summon of its rule's type, which has no instance. The failed summon's tree carries that
    // type's message (Inlines.scala, searchImplicitOrError), and the search keeps a failed candidate's tree while it
    // drops a macro's own reports (Implicits.scala:1252-1267), so the consumer reads the rule. The intersection is built
    // by reflection: written in the quote, it is shown as a type lambda's application.
    def refuse[T: Type]: Expr[CanEqual[L, R]] =
      AndType(TypeRepr.of[T], TypeRepr.of[CanEqual[L, R]]).asType match
        case '[t] => '{ scala.compiletime.summonInline[t] }.asExprOf[CanEqual[L, R]]
    (roots(l), roots(r)) match
      case (Some(a), Some(b)) if a.nonEmpty && b.nonEmpty && a.intersect(b).isEmpty => refuse[UnrelatedRoots[L, R]]
      case (None, Some(b)) if b.nonEmpty && rootlessClass(l)                        => refuse[NoRoot[L, R]]
      case (Some(a), None) if a.nonEmpty && rootlessClass(r)                        => refuse[NoRoot[R, L]]
      case (None, None) if rootlessClass(l) && rootlessClass(r)                     => refuse[NoRoots[L, R]]
      case _ if refusals(l) && refusals(r)                                          => '{ CanEqual.derived }
      case _                                                                        =>
        val (el, er) = (erase(l), erase(r))
        if el =:= l && er =:= r then report.errorAndAbort(s"${l.show} and ${r.show} are left to the standard instances")
        else
          Implicits.search(TypeRepr.of[CanEqual].appliedTo(List(el, er))) match
            case _: ImplicitSearchSuccess => '{ CanEqual.derived }
            case f: ImplicitSearchFailure => report.errorAndAbort(f.explanation)
    end match
  end related
end TypedErrorEquality

// What the given erases refusals to before it searches the standard instances. It is never a value. It is a refusal
// type of its own with its own root, so a pair of erased refusals reaches the given through TypedError's companion
// and is admitted, while a union's join and a value typed at the base stay told apart from it. Package-private with no
// given of its own, it adds nothing to the surface.
final private[boilerplate] class ErasedRefusal private () extends TypedError("", None)

// The three rules as the consumer reads them. Each has no instance, so the given's summon of one fails with its message;
// each message holds whether a side is a value's own type or a channel's union of errors, widened.
@scala.annotation.implicitNotFound("${L} and ${R} hold errors of unrelated roots, so no error of one equals an error of the other")
sealed private[boilerplate] trait UnrelatedRoots[L, R]
@scala.annotation.implicitNotFound(
  "${L} names no root and ${R} holds errors of a root; ${L} may be a channel's union of errors, widened (see TypedError.related)"
)
sealed private[boilerplate] trait NoRoot[L, R]
@scala.annotation.implicitNotFound("${L} and ${R} name no root; each may be a channel's union of errors, widened (see TypedError.related)")
sealed private[boilerplate] trait NoRoots[L, R]
