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

import scala.annotation.publicInBinary

/** The base of a value-like opaque type's companion: validated construction from a representation
  * `Repr` (an identifier, a port, a distance).
  *
  * A handle with a lifecycle (a file descriptor, a native pointer, anything an FFI call or an
  * effect creates) declares its constructors directly, as does a type parameterised by more than a
  * phantom (`Eff[E, A]`). A type whose representation is its wire text extends
  * [[OpaqueType$.Wire Wire]] instead.
  *
  * ==Construction==
  *
  * [[of]] validates and returns `Either`. [[apply]] takes a literal and checks it at compile time.
  * `wrap` constructs with no check and is the companion author's alone. A companion whose author
  * offers a throwing door for trusted input extends [[OpaqueType$.Unsafe Unsafe]], which adds
  * `ofUnsafe`; test sources reach the same door on any companion through
  * `boilerplate.testkit.fixtures`. A module that needs construction with no validation exposes its
  * own narrow delegate:
  *
  * {{{
  * object SignalNumber extends OpaqueType[SignalNumber, Int], OpaqueType.Eq[SignalNumber]:
  *   private[signals] inline def trusted(repr: Int): SignalNumber = wrap(repr)
  *   // ...
  * }}}
  *
  * ==A companion==
  *
  * It defines `Error`, `wrap`, `value`, `validate` and `apply`. `validate` is a plain
  * `protected def`, so its body is compiled once, in the companion; [[of]], `ofUnsafe` and the
  * codec call it, and it returns the representation to wrap, its canonical form for a normalising
  * type. `apply` calls `wrap` and checks only what an `inline if` decides about a constant, so a
  * normalising type's literal is wrapped as written. A type whose validation cannot fail sets
  * `Error` to `Nothing`. Equality is opt-in through [[OpaqueType$.Eq Eq]]: a secret type omits it,
  * and under `strictEquality` `==` on it does not compile. A text codec is opt-in through
  * [[OpaqueType$.Codec Codec]].
  *
  * {{{
  * sealed abstract class UserIdError(message: String) extends TypedError(message, None)
  * object UserIdError:
  *   case object Empty extends UserIdError("a user id is empty")
  *
  * opaque type UserId = String
  * object UserId extends OpaqueType[UserId, String], OpaqueType.Eq[UserId]:
  *   type Error = UserIdError
  *   protected inline def wrap(repr: String): UserId = repr
  *   extension (id: UserId) def value: String = id
  *   protected def validate(repr: String): Either[UserIdError, String] =
  *     if repr.nonEmpty then Right(repr) else Left(UserIdError.Empty)
  *   inline def apply(inline repr: String): UserId =
  *     inline if repr == "" then scala.compiletime.error("a user id is empty") else wrap(repr)
  *
  * UserId("abc")    // a literal, checked at compile time
  * UserId.of(text)  // Either[UserIdError, UserId]
  * }}}
  *
  * ==Phantom families==
  *
  * An opaque type with a phantom parameter has one nested companion per instantiation, for
  * construction. The implicit scope of `Distance[Metres]` holds the family's companion and the
  * marker's, never a nested one, so what consumers summon sits in the family's companion: one
  * equality for every unit, each instantiation's codec exported under its own name, and one `value`
  * for every instantiation.
  *
  * {{{
  * sealed trait Metres
  * sealed trait Feet
  *
  * opaque type Distance[U] = Int
  * object Distance:
  *   given sameUnit[U]: CanEqual[Distance[U], Distance[U]] = CanEqual.derived
  *   extension [U](d: Distance[U]) def value: Int = d
  *   export Metres.valueCodec as metresCodec
  *   export Feet.valueCodec as feetCodec
  *
  *   object Metres extends OpaqueType[Distance[Metres], Int], OpaqueType.Codec[Distance[Metres], Int]:
  *     // Error, wrap, value, validate and apply, as any companion defines them
  * }}}
  *
  * The nested companions take no [[OpaqueType$.Eq Eq]], which no consumer would find there. Under
  * `strictEquality`, `Distance[Metres]` compared with `Distance[Feet]` does not compile.
  */
transparent trait OpaqueType[A, Repr]:

  /** The typed error a refused representation produces: the module's own
    * [[boilerplate.TypedError TypedError]] root, or `Nothing` where validation cannot fail.
    */
  type Error <: Throwable

  /** Constructs with no validation: the companion author's tool for a representation the
    * surrounding code has already made safe.
    */
  protected inline def wrap(repr: Repr): A

  /** The representation, read on the value or from the companion (`X.value(x)`):
    * `of(x.value) == Right(x)`.
    */
  extension (a: A) def value: Repr

  /** Validates `repr` and returns the representation to wrap: the input for a verbatim type, its
    * canonical form for a normalising one.
    */
  protected def validate(repr: Repr): Either[Error, Repr]

  // The doors' one call into the companion: binary-public so an inlined door can reach it from a
  // consumer, and the only path to `validate`, so the validator is compiled once.
  @publicInBinary final private[boilerplate] def validated(repr: Repr): Either[Error, Repr] = validate(repr)

  // The `: A` ascriptions anchor the inliner's retyping at call sites outside the companion, where
  // the opaque type and its representation are no longer equal.

  /** Validated construction: `Right` of the value, or `Left` of the companion's refusal. */
  final inline def of(repr: Repr): Either[Error, A] =
    validated(repr) match
      case Right(v) => Right(wrap(v): A)
      case Left(e)  => Left(e)

  /** Construction from a literal, checked at compile time with `inline if` and `compiletime.error`;
    * input known only at run time goes through [[of]]:
    * {{{
    * inline def apply(inline repr: Int): PositiveInt =
    *   inline if repr <= 0 then compiletime.error("must be positive") else wrap(repr)
    * }}}
    */
  inline def apply(inline repr: Repr): A

end OpaqueType

/** The opt-in mixins [[OpaqueType$.Eq Eq]], [[OpaqueType$.Codec Codec]] and
  * [[OpaqueType$.Unsafe Unsafe]], and the [[OpaqueType$.Wire Wire]] base.
  */
object OpaqueType:

  /** `CanEqual[A, A]`, for `==` and `!=`. A type that must not be compared, such as secret
    * material, omits it.
    */
  transparent trait Eq[A]:
    given valueEquality: CanEqual[A, A] = CanEqual.derived

  /** The base for a companion whose author offers a throwing door, extended in place of
    * [[OpaqueType]]: `object Label extends OpaqueType.Unsafe[Label, String]`.
    */
  transparent trait Unsafe[A, Repr] extends OpaqueType[A, Repr]:

    /** Validated construction for trusted input, throwing the companion's
      * [[OpaqueType.Error Error]] on refusal.
      */
    final inline def ofUnsafe(repr: Repr): A =
      validated(repr) match
        case Right(v) => wrap(v): A
        case Left(e)  => throw e // scalafix:ok DisableSyntax.throw

  /** The text codec of a component type: `decode` reads a `Repr` with the representation's own
    * codec and passes it through `of`, so a normalising companion decodes to the canonical value,
    * and `encode` writes `value`. It implies no equality.
    *
    * Its error member is the union of both stages, so a decode site tells a malformed text from a
    * refused value:
    *
    * {{{
    * object Port extends OpaqueType[Port, Int], OpaqueType.Eq[Port], OpaqueType.Codec[Port, Int]
    *
    * summon[ValueCodec[Port]].decode(text) // Either[PortError | ValueCodec.Invalid, Port]
    * }}}
    *
    * Over `String` the text stage cannot fail, so the union is the companion's own
    * [[OpaqueType.Error Error]].
    */
  transparent trait Codec[A, Repr]:
    self: OpaqueType[A, Repr] =>

    /** The derived codec. Inline, so the companion's members resolve at each summon site, and so
      * each summon constructs it: summon it once, where the seam is built.
      */
    // The union is written at `flatMap`, not inferred, so `-Winfer-union` has nothing to report
    // and no silence is inlined with the given into a consumer's code.
    inline given valueCodec(using r: ValueCodec[Repr]): ValueCodec.Aux[A, self.Error | r.Error] =
      ValueCodec[A, self.Error | r.Error](
        text => r.decode(text).flatMap[self.Error | r.Error, A](repr => self.of(repr)),
        a => r.encode(self.value(a))
      )
  end Codec

  /** The base of the companion of an opaque type whose representation is its wire text: a hostname,
    * a PHC password hash, a base64url credential identifier. Its door is [[Wire.parse parse]], and
    * it is a [[boilerplate.ValueCodec ValueCodec]] by construction. A companion defines `Error`,
    * `wrap`, `value`, `validate` and `apply`, as an [[OpaqueType]] companion does, over `String`:
    *
    * {{{
    * opaque type Hostname = String
    * object Hostname extends OpaqueType.Wire[Hostname], OpaqueType.Eq[Hostname]:
    *   type Error = HostnameError
    *   protected inline def wrap(text: String): Hostname = text
    *   extension (host: Hostname) def value: String = host
    *   protected def validate(text: String): Either[HostnameError, String] =
    *     if isHostname(text) then Right(codec.ASCII.lower(text)) else Left(HostnameError.Form)
    *   inline def apply(inline text: String): Hostname =
    *     inline if text == "" then scala.compiletime.error("a hostname is empty") else wrap(text)
    * }}}
    */
  transparent trait Wire[A]:

    /** The typed error refused text produces, as [[OpaqueType.Error Error]] is. */
    type Error <: Throwable

    /** Constructs with no validation, as [[OpaqueType.wrap wrap]] does. */
    protected inline def wrap(text: String): A

    /** The canonical wire text, read on the value or from the companion:
      * `parse(x.value) == Right(x)`.
      */
    extension (a: A) def value: String

    /** Validates `text` and returns the text to wrap, canonical for a normalising type. */
    protected def validate(text: String): Either[Error, String]

    // The doors' one call into the companion, as `OpaqueType.validated` is.
    @publicInBinary final private[boilerplate] def validated(text: String): Either[Error, String] = validate(text)

    /** Validated construction from wire text: `Right` of the value, or `Left` of the refusal. */
    final inline def parse(text: String): Either[Error, A] =
      validated(text) match
        case Right(v) => Right(wrap(v): A)
        case Left(e)  => Left(e)

    /** Construction from text that cannot be refused at run time, as [[OpaqueType.apply apply]] is. */
    inline def apply(inline text: String): A

    /** The codec the doors already are. Inline, so each summon constructs it: summon it once, where
      * the seam is built.
      */
    inline given valueCodec: ValueCodec.Aux[A, this.Error] =
      ValueCodec(text => parse(text), a => value(a))
  end Wire

  object Wire:

    /** The base for a wire companion whose author offers a throwing door, extended in place of
      * [[Wire]]: `object Token extends OpaqueType.Wire.Unsafe[Token]`.
      */
    transparent trait Unsafe[A] extends Wire[A]:

      /** Validated construction from trusted text, throwing the companion's
        * [[OpaqueType.Wire.Error Error]] on refusal.
        */
      final inline def parseUnsafe(text: String): A =
        validated(text) match
          case Right(v) => wrap(v): A
          case Left(e)  => throw e // scalafix:ok DisableSyntax.throw
  end Wire
end OpaqueType
