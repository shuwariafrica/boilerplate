# Boilerplate

Scala 3 building blocks for the JVM, Scala.js and Scala Native: validated opaque types, typed errors, bounds-checked byte
views and owned secrets, strict wire codecs, C-binding support on Scala Native, and a typed error channel over
cats-effect `IO`.

> **Status:** pre-release and under active development. The API is not yet stable.

## Modules

| Module                       | Platforms        | What it gives you                                                                 |
|------------------------------|------------------|-----------------------------------------------------------------------------------|
| `boilerplate`                | JVM, JS, Native  | `OpaqueType`, `TypedError`, `nullable`, `Slice`, `Bytes`, `Reader`, `Writer`, `EnumSet`, `Secret`, `Float16`, `BFloat16`, `UUID`, `ValueCodec`, `codec`; on Native, `CText`, `Span`, `NativeBuffer`, `Callbacks`, `StopFlag` |
| `boilerplate-effect`         | JVM, JS, Native  | `Eff` and `EffResource` over cats-effect 3, `Provider`, `Pool`, `RetryPolicy`, `Inbox` |
| `boilerplate-fs2`            | JVM, JS, Native  | `EffStream` and `EffPipe` over fs2 3                                              |
| `boilerplate-native`         | Native           | The build target's OS and architecture as compile-time constants                 |
| `boilerplate-testkit`        | JVM, JS, Native  | `ValueCodec` law suites for munit-scalacheck, throwing constructors for test sources |
| `boilerplate-effect-testkit` | JVM, JS, Native  | `Eff` generators and law instances for cats-effect-testkit                        |

## Adding it to a build

The modules are for Scala 3, Scala.js 1 and Scala Native 0.5; on the JVM they need Java 25 or later. In sbt 2, `%%`
resolves the JVM, Scala.js or Scala Native artefact for the project it is in; in sbt 1, use `%%%` for Scala.js and Scala
Native projects.

```scala sbt
libraryDependencies += "africa.shuwari" %% "boilerplate"                % "0.17.0"
libraryDependencies += "africa.shuwari" %% "boilerplate-effect"         % "0.17.0"
libraryDependencies += "africa.shuwari" %% "boilerplate-fs2"            % "0.17.0"
libraryDependencies += "africa.shuwari" %% "boilerplate-testkit"        % "0.17.0" % Test
libraryDependencies += "africa.shuwari" %% "boilerplate-effect-testkit" % "0.17.0" % Test
```

`boilerplate-native` is published as one NIR jar per OS and architecture, under a classifier such as
`linux-x86_64`. A project built with [sbt-snx](https://github.com/shuwariafrica/sbt-snx) automatically resolves the
jar for the target it builds:

```scala sbt
SNX.dependencies += "africa.shuwari" %% "boilerplate-native" % "0.17.0" % NativeClassifier
```

A build without sbt-snx, such as one using the official sbt-scala-native plugin, appends the target's classifier:
`linux-x86_64`, `linux-aarch_64`, `osx-aarch_64`, `windows-x86_64` or `windows-aarch_64`, the names
[os-maven-plugin](https://github.com/trustin/os-maven-plugin) gives as `os.detected.classifier`.

```scala sbt
libraryDependencies += ("africa.shuwari" %% "boilerplate-native" % "0.17.0").classifier("linux-x86_64")
```

## A first program

A validated identifier and a typed failure, with no exception thrown and no stack trace taken:

```scala
import boilerplate.*

sealed abstract class OrderIdError(message: String) extends TypedError(message, None)
object OrderIdError:
  case object Empty extends OrderIdError("an order id is empty")

opaque type OrderId = String
object OrderId extends OpaqueType[OrderId, String], OpaqueType.Eq[OrderId]:
  type Error = OrderIdError
  protected inline def wrap(repr: String): OrderId = repr
  extension (id: OrderId) def value: String = id
  protected def validate(repr: String): Either[OrderIdError, String] =
    if repr.nonEmpty then Right(repr) else Left(OrderIdError.Empty)
  inline def apply(inline repr: String): OrderId =
    inline if repr == "" then compiletime.error("an order id is empty") else wrap(repr)

val known: OrderId = OrderId("ord-1")                         // a literal, checked at compile time
def received(text: String): Either[OrderIdError, OrderId] = OrderId.of(text)
```

## Documentation

- [Validated values](https://dev.shuwari.africa/boilerplate/docs/values.html) - `OpaqueType`, `ValueCodec`, `UUID`.
- [Typed errors](https://dev.shuwari.africa/boilerplate/docs/errors.html) - `TypedError`, how typed errors compare, `ErrorTest`.
- [Nulls](https://dev.shuwari.africa/boilerplate/docs/nulls.html) - eliminating `A | Null` under explicit nulls.
- [Byte views and secrets](https://dev.shuwari.africa/boilerplate/docs/bytes.html) - `Slice`, `Reader`, `Writer`, `Bytes`, `Float16` and `BFloat16`, `Secret`,
  `EnumSet`, and enforcing a view's lifetime.
- [Text and byte codecs](https://dev.shuwari.africa/boilerplate/docs/codecs.html) - UTF-8 with streaming decode, percent-encoding, Hex, Base32, Base64, ASCII,
  plain decimals.
- [C bindings on Scala Native](https://dev.shuwari.africa/boilerplate/docs/native-interop.html) - `CText`, views over C memory, `NativeBuffer`, `Callbacks`,
  `Inbox` from C's threads, `StopFlag`, `Platform`.
- [Typed effects](https://dev.shuwari.africa/boilerplate/docs/effect.html) - `Eff`, its error channel, cats interop.
- [Resources, wiring, retry and pools](https://dev.shuwari.africa/boilerplate/docs/resources.html) - `EffResource`, `Provider`, `RetryPolicy`, `Pool`.
- [Streams](https://dev.shuwari.africa/boilerplate/docs/streams.html) - fs2 over the typed channel, and chunks as byte views.
- [Test kits](https://dev.shuwari.africa/boilerplate/docs/testing.html) - codec laws, test-only construction, `Eff` law instances.
- [API reference](https://dev.shuwari.africa/boilerplate/docs/api.html) - Scaladoc for each module on the JVM, Scala.js and Scala Native.

## Licence

MIT
