---
title: Validated values
---

# Validated values

`boilerplate`, on every platform.

## A validated opaque type

The companion of a value-like opaque type extends `OpaqueType[A, Repr]` and defines five members: the `Error` a
refused representation produces, `wrap`, `value`, `validate` and `apply`.

```scala
import boilerplate.*

sealed abstract class UserIdError(message: String) extends TypedError(message, None)
object UserIdError:
  case object Empty extends UserIdError("a user id is empty")

opaque type UserId = String
object UserId extends OpaqueType[UserId, String], OpaqueType.Eq[UserId]:
  type Error = UserIdError
  protected inline def wrap(repr: String): UserId = repr
  extension (id: UserId) def value: String = id
  protected def validate(repr: String): Either[UserIdError, String] =
    if repr.nonEmpty then Right(repr) else Left(UserIdError.Empty)
  inline def apply(inline repr: String): UserId =
    inline if repr == "" then compiletime.error("a user id is empty") else wrap(repr)
```

Inside the file that declares it, a top-level opaque type is its representation: `id.value` there finds `String`'s
own members, and a `summon` searches `String`'s scope. Use the type from another file:

```scala
val admin: UserId = UserId("admin")                           // checked at compile time
def fromRequest(text: String): Either[UserIdError, UserId] = UserId.of(text)
def text(id: UserId): String = id.value                       // or UserId.value(id)
```

- `of` constructs from run-time input. `apply` is for literals: with `inline if`, an argument that is not a constant
  does not compile, so input that may be refused goes through `of`.
- `validate` returns the representation to wrap. A normalising type (a lower-cased name, a trimmed identifier)
  returns the canonical form there, and `of(x.value) == Right(x)` holds for every value `of` produces.
- `apply` wraps its literal as written; `validate` does not run. It refuses at compile time only what an `inline if`
  can decide about a constant, so a normalising type's `apply` produces the canonical form itself, as `HeaderName`'s
  does below.
- `wrap` is `protected`: only the companion constructs without validation. A module that must construct without a
  check, such as from an already-validated decode, adds its own narrow delegate:
  `private[mymodule] inline def trusted(repr: String): UserId = wrap(repr)`.
- A type whose validation cannot fail sets `type Error = Nothing`.
- `OpaqueType.Eq[A]` gives `CanEqual[A, A]`. Under `-language:strictEquality` a type without it cannot be compared
  with `==`, which is how a token or key type keeps comparison out of reach. Without `strictEquality`, `==` on any
  opaque type compiles.
- `OpaqueType.Unsafe[A, Repr]`, extended in place of `OpaqueType`, adds `ofUnsafe`, which throws the companion's
  `Error` on refusal. A companion that does not extend it has no throwing constructor; test sources get one on every
  companion from [`boilerplate.testkit.fixtures`](testing.md#test-only-construction).

## Wire-form types

A type whose representation is its own wire text - a hostname, a header name, a PHC password hash - extends
`OpaqueType.Wire[A]`. It constructs through `parse`, and it is a `ValueCodec` by construction.

```scala
import boilerplate.*

sealed abstract class HeaderNameError(message: String) extends TypedError(message, None)
object HeaderNameError:
  case object NotToken extends HeaderNameError("a header name is an RFC 9110 token")

opaque type HeaderName = String
object HeaderName extends OpaqueType.Wire[HeaderName], OpaqueType.Eq[HeaderName]:
  type Error = HeaderNameError
  protected inline def wrap(text: String): HeaderName = text
  extension (name: HeaderName) def value: String = name
  protected def validate(text: String): Either[HeaderNameError, String] =
    if codec.ASCII.isToken(text) then Right(codec.ASCII.lower(text)) else Left(HeaderNameError.NotToken)
  inline def apply(inline text: String): HeaderName =
    inline if text == "" then compiletime.error("a header name is empty") else wrap(codec.ASCII.lower(text))
```

```scala
import boilerplate.*

val contentType: Either[HeaderNameError, HeaderName] = HeaderName.parse("Content-Type") // Right(content-type)
val headerCodec: ValueCodec.Aux[HeaderName, HeaderNameError] = summon
```

`parse(x.value) == Right(x)`. `OpaqueType.Wire.Unsafe[A]` adds `parseUnsafe`, as `OpaqueType.Unsafe` adds `ofUnsafe`.

## Value codecs

`ValueCodec[A]` is the `String <-> A` codec for path segments, query parameters, header values, form fields,
environment variables and command-line arguments. Its `Error` type member is the decode failure, so a decode site
matches the codec's own cases.

```scala
import boilerplate.ValueCodec

val port: Either[ValueCodec.Invalid, Int] = summon[ValueCodec[Int]].decode("8080")

val percentage: ValueCodec.Aux[Int, ValueCodec.Invalid] =
  ValueCodec(
    text => summon[ValueCodec[Int]].decode(text).filterOrElse(n => n >= 0 && n <= 100, ValueCodec.Invalid("not 0 to 100")),
    _.toString
  )
```

- Instances ship for `String` (`Error = Nothing`), and for `Int`, `Long` and `Boolean` (`Error = ValueCodec.Invalid`).
  `Int` and `Long` read ASCII digits with an optional leading `-`: no `+`, no Unicode digits, no whitespace; leading
  zeros are accepted and normalise away. `Boolean` reads `true` and `false` alone.
- Pass a codec onward as `ValueCodec.Aux[A, E]`. A bare `ValueCodec[A]` hides `Error`, and with it exhaustive
  matching at the decode site.
- The laws are `decode(encode(a)) == Right(a)`, `encode` yields one text per value, and a normalising `decode` is
  idempotent through re-encoding. `boilerplate-testkit` checks them ([Test kits](testing.md)).
- Summoning a `ValueCodec` for `Secret` or `Slice` is a compile error: encoding would copy secret bytes into an
  immutable `String`, or keep a borrowed view past its owner's lifetime. A local given still overrides the refusal.

An opaque type gets its codec from `OpaqueType.Codec[A, Repr]`: `decode` reads a `Repr` with that type's codec and
passes it through `of`, and `encode` writes `value`. Its `Error` is the union of both stages:

```scala
import boilerplate.*

final case class PortError(detail: String) extends TypedError(detail, None)

opaque type Port = Int
object Port extends OpaqueType[Port, Int], OpaqueType.Eq[Port], OpaqueType.Codec[Port, Int]:
  type Error = PortError
  protected inline def wrap(repr: Int): Port = repr
  extension (port: Port) def value: Int = port
  protected def validate(repr: Int): Either[PortError, Int] =
    if repr >= 1 && repr <= 65535 then Right(repr) else Left(PortError("not 1 to 65535"))
  inline def apply(inline repr: Int): Port =
    inline if repr < 1 || repr > 65535 then compiletime.error("not 1 to 65535") else wrap(repr)
```

```scala
import boilerplate.*

val portCodec: ValueCodec.Aux[Port, PortError | ValueCodec.Invalid] = summon

def describe(text: String): String = portCodec.decode(text) match
  case Right(port)                  => s"port ${port.value}"
  case Left(ValueCodec.Invalid(_)) => "not a number"
  case Left(PortError(detail))     => detail
```

Over `String` the text stage cannot fail, so the codec's `Error` is the companion's own. The derived codec is an
inline given built afresh at each summon: summon it once, where the seam that uses it is built.

## Families over a phantom parameter

An opaque type with a phantom parameter takes one nested companion per instantiation for construction. The compiler
searches the family's companion for `Distance[Metres]`'s givens and extensions, never a nested one, so equality,
`value` and the codecs go there:

```scala
import boilerplate.*

sealed trait Metres
sealed trait Feet

opaque type Distance[U] = Int
object Distance:
  given sameUnit[U]: CanEqual[Distance[U], Distance[U]] = CanEqual.derived
  extension [U](d: Distance[U]) def value: Int = d
  export Metres.valueCodec as metresCodec
  export Feet.valueCodec as feetCodec

  object Metres extends OpaqueType[Distance[Metres], Int], OpaqueType.Codec[Distance[Metres], Int]:
    type Error = Nothing
    protected inline def wrap(repr: Int): Distance[Metres] = repr
    extension (d: Distance[Metres]) def value: Int = d
    protected def validate(repr: Int): Either[Nothing, Int] = Right(repr)
    inline def apply(inline repr: Int): Distance[Metres] = wrap(repr)

  object Feet extends OpaqueType[Distance[Feet], Int], OpaqueType.Codec[Distance[Feet], Int]:
    type Error = Nothing
    protected inline def wrap(repr: Int): Distance[Feet] = repr
    extension (d: Distance[Feet]) def value: Int = d
    protected def validate(repr: Int): Either[Nothing, Int] = Right(repr)
    inline def apply(inline repr: Int): Distance[Feet] = wrap(repr)
```

```scala
val sameRun: Boolean = Distance.Metres(100) == Distance.Metres(100)
```

Comparing a `Distance[Metres]` with a `Distance[Feet]` does not compile under `strictEquality`.

## UUIDs

`boilerplate.UUID` is an RFC 9562 UUID. It takes its randomness and its clock from the caller.

```scala
import boilerplate.{Slice, UUID, ValueCodec}

val id: UUID = UUID.v4(Slice.of(randomBytes(16)))
val ordered: UUID = UUID.v7(System.currentTimeMillis(), Slice.of(randomBytes(16)))
val parsed: Either[ValueCodec.Invalid, UUID] = UUID.parse("0190163d-8694-739b-aea5-966c26f8ad91")
val octets: Array[Byte] = id.toArray
```

- `v4` keeps 122 of the 16 bytes it is given, and `v7` puts the millisecond timestamp in the leading 48 bits and keeps
  74 random bits; both set the version and variant bits and nothing else. Each raises `IllegalArgumentException` for
  a source that is not 16 bytes, and `v7` for a timestamp outside 48 unsigned bits.
- `parse` reads the 36-character 8-4-4-4-12 form in either letter case and nothing else: no braces, no `urn:uuid:`
  prefix, no other group lengths. `render` and `toString` write lower case.
- `UUID.of(bytes)` takes 16 octets verbatim, version and variant included, and refuses any other length.
- The `Ordering` compares as unsigned big-endian octets, the order of the canonical text. `java.util.UUID.compareTo`
  compares signed halves and orders differently.
- `copyInto(dst)` writes the 16 octets into a `Slice[Write]` of at least 16 bytes, with no allocation.
- `nil` and `max` are the all-zero and all-one values; their `version` means nothing.
- The companion holds the `Ordering` and a `ValueCodec.Aux[UUID, ValueCodec.Invalid]`.
