---
title: Test kits
---

# Test kits

`boilerplate-testkit` and `boilerplate-effect-testkit`, on every platform. Add them to the `Test` configuration.

## Codec laws

`ValueCodecLaws` registers the [`ValueCodec` laws](values.md#value-codecs) as properties of a
`munit.ScalaCheckSuite`:

```scala
import boilerplate.testkit.ValueCodecLaws
import boilerplate.testkit.fixtures.*
import munit.ScalaCheckSuite
import org.scalacheck.{Arbitrary, Gen}

class PortLaws extends ScalaCheckSuite, ValueCodecLaws:
  given ports: Arbitrary[Port] = Arbitrary(Gen.choose(1, 65535).map(Port.ofUnsafe))

  valueCodecLaws[Port]("Port")
  valueCodecNormalisation[Port]("Port", Gen.oneOf("80", "080", "65535", "0", "x"))
  valueCodecRefuses[Port]("Port", Gen.oneOf("0", "65536", "+80", " 80", "٨٠"))
  valueCodecRenderWithin[Port]("Port")(c => c >= '0' && c <= '9')
```

- `valueCodecLaws` checks `decode(encode(a)) == Right(a)` and that re-decoding reproduces the same text. Its
  generator must produce values as the companion constructs them, which a generator mapped through the companion's
  `of` or `ofUnsafe` does.
- `valueCodecNormalisation` checks, over the texts given, that an accepted text decodes to a value whose encoding is a
  fixed point. Refused texts are outside the law.
- `valueCodecRefuses` checks that every text given is refused. Give it the spellings the codec must not admit: a
  neighbouring format, a lax form, a non-ASCII numeral.
- `valueCodecRenderWithin` checks that every encoding stays within a character class, such as plain decimal digits.

## Test-only construction

`import boilerplate.testkit.fixtures.*` gives every `OpaqueType` companion `ofUnsafe` and every `OpaqueType.Wire`
companion `parseUnsafe`, each throwing the companion's error, for a generator's in-range values and for values the
operating system supplies. Main sources keep no throwing constructor. A wildcard import of
`boilerplate.testkit` brings the object `fixtures`, not its extensions. A companion that extends
`OpaqueType.Unsafe` or `OpaqueType.Wire.Unsafe` keeps its own member, which is chosen first.

## Eff law instances

`boilerplate-effect-testkit` gives cats-effect-testkit's law suites what they need for `Eff`: `EffGenerators` builds
an `Arbitrary[Eff[E, A]]` from an `Arbitrary[IO[Either[E, A]]]`, and `EffTestInstances` adds `Eq`, `Cogen`, `Pretty`
and the conversion of an `Eff[E, Boolean]` to a `Prop`, each run under a `Ticker`.

```scala
import cats.Eq
import cats.effect.testkit.TestContext
import boilerplate.effect.Eff
import boilerplate.effect.testkit.EffTestInstances

object AccountLaws extends EffTestInstances:
  given ticker: Ticker = Ticker(TestContext())
  val sameOutcome: Eq[Eff[LawError, Int]] = summon
```

Each instance compares the typed channel as an `Either`, so it needs `Eq[E]` and the `ErrorTest[E]` the compiler
derives for a concrete law error.
