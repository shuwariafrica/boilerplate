---
title: Typed errors
---

# Typed errors

`boilerplate`, on every platform.

## A module's error root

Each module declares one sealed root over `TypedError`, an `Exception` with a message, an optional cause and no stack
trace. A typed error is a value on an error channel, matched on where it is handled, so the message and the cases
carry what a stack trace would.

```scala
import boilerplate.*

sealed abstract class StoreError(message: String, cause: Option[Throwable]) extends TypedError(message, cause)
object StoreError:
  case object Missing extends StoreError("no such record", None)
  final case class Stale(version: Long) extends StoreError(s"version $version is stale", None)
  final class Unexpected private (cause: Throwable) extends StoreError("the store failed", Some(cause))
  object Unexpected:
    def apply(cause: Throwable): StoreError =
      TypedError.idempotent[StoreError, Unexpected](cause)(new Unexpected(_))
```

- A case with no payload is a plain `case object`.
- `TypedError.idempotent` returns a cause that is already a `StoreError` unchanged and wraps anything else, so an
  error that crosses the same boundary twice is not nested inside itself.
- A message names the constraint or the condition, never the input or a secret: the caller holds the input already,
  and a logged error must not replay it.

## Comparing typed errors

Typed errors compare with `==` and `!=` within one root, and comparing errors of two roots does not compile. A union,
and a channel such as `Either` or `Option`, carries the roots of its members.

```scala
import boilerplate.*

sealed abstract class QueueError(message: String) extends TypedError(message, None)
object QueueError:
  case object Full extends QueueError("the queue is full")

def take(key: String): Either[StoreError | QueueError, String] =
  if key.isEmpty then Left(StoreError.Missing) else Right(key)

val missing: Boolean = take("") == Left(StoreError.Missing)
val full: Boolean = take("") == Left(QueueError.Full)
// StoreError.Missing == QueueError.Full                         does not compile: unrelated roots
// (Left(StoreError.Missing): Either[StoreError, Int]) == Left(QueueError.Full)   nor this
```

A root is the outermost sealed class or case class below `TypedError`; failing that, a final class or an object. An
enum is a sealed class. A sealed trait is not a root, since errors of several roots may mix it in.

A refusal is the compiler's "cannot be compared with == or !=", followed by one of three rules:

- "X and Y hold errors of unrelated roots": the comparison can never be true.
- "X names no root and Y holds errors of a root", or "X and Y name no root": a side is typed at `TypedError`, at an
  open class, or at a plain class with no sealed or case class above it. Narrow it to its root with a type pattern
  first, or compare with `equals`. Make a plain class meant as one concept final, a case class, or a member of a
  sealed root.

A message that names `TypedError` or an open class where no value of yours has that type comes from comparing two
channels: the compiler widened a channel's union of errors to their common supertype, and the comparison was refused
for the other side's root or for another part of the channels, such as their success types.

Without `-language:strictEquality` the refusals still hold, except for a comparison nested inside another type, such
as two `Option`s, and for values typed at a base that names no root; those fall back to ordinary equality.

## Observing an error channel: `ErrorTest`

`ErrorTest[E]` is the run-time evidence that a `Throwable` is an `E`. The compiler derives it for any concrete
channel - a class, a `case object`, an enum case, or a union of them - so it is written only in code that is generic
in its error type.

```scala
import boilerplate.*

def describe(t: Throwable): String =
  val store = summon[ErrorTest[StoreError]]
  t match
    case store(e) => s"store: ${e.getMessage}"
    case _        => "not a store error"

def known[E <: Throwable](t: Throwable)(using ErrorTest[E]): Boolean =
  summon[ErrorTest[QueueError | E]].test(t)
```

- Holding `ErrorTest[E]`, generic code derives the evidence for `E` widened with concrete arms, as `known` does.
- An abstract `E` with no evidence in scope, a parameterised or refined type, and a class declared inside a method
  are refused at compile time, each with the remedy.
- An intersection is refused too. The compiler infers one for the join of failures from unrelated roots, such as a
  lambda whose `if` branches fail differently; testing it would capture unrelated failures as typed. Name the union
  instead: declare the value's type, or ascribe the branches.
- Observe a union through `ErrorTest` rather than a `scala.reflect.TypeTest`: the compiler casts a `TypeTest`
  extractor's result to one arm of the union, which throws `ClassCastException` at a `case object` arm
  (scala/scala3#22950). `ErrorTest`'s extractor binds the union itself.

[Typed effects](effect.md) builds its error channel on this evidence.
