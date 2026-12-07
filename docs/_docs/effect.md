---
title: Typed effects
---

# Typed effects

`boilerplate-effect`, on every platform, over cats-effect 3. Import it with a wildcard, `import boilerplate.effect.*`;
[cats interop](#cats-interop) says why.

## A first program

```scala
import boilerplate.TypedError
import boilerplate.effect.*
import cats.effect.{IO, IOApp}

sealed abstract class AccountError(message: String) extends TypedError(message, None)
object AccountError:
  final case class NotFound(id: String) extends AccountError(s"no account $id")
  case object Frozen extends AccountError("the account is frozen")

final case class Account(id: String, frozen: Boolean)

def find(id: String): Eff[AccountError.NotFound, Account] =
  if id == "a-1" then Eff.succeed(Account(id, frozen = false)) else Eff.fail(AccountError.NotFound(id))

def active(account: Account): Eff[AccountError.Frozen.type, Account] =
  if account.frozen then Eff.fail(AccountError.Frozen) else Eff.succeed(account)

val opened: Eff[AccountError.NotFound | AccountError.Frozen.type, Account] =
  for
    account <- find("a-1")
    checked <- active(account)
  yield checked

val summary: UEff[String] = opened.fold(
  {
    case AccountError.NotFound(id) => s"no account $id"
    case AccountError.Frozen       => "the account is frozen"
  },
  account => s"account ${account.id}"
)

object Main extends IOApp.Simple:
  def run: IO[Unit] = summary.flatMap(IO.println).absolve
```

`Eff[E, A]` is an `IO[A]` at run time. `E` exists only at compile time: a typed failure is raised on `IO`'s own error
channel, and no `Either` is allocated on the way. `UEff[A]` is `Eff[Nothing, A]`, which cannot fail with a typed
error, and `TEff[A]` is `Eff[Throwable, A]`.

`IO[A]` is a subtype of `Eff[E, A]` for every `E`, so an `IO` goes wherever an `Eff` is expected with nothing to call.
The way back is `absolve`, which returns the same `IO`; an `Eff` is never accepted where an `IO` is expected, and
covariance widens `E` but never narrows it.

## The error channel

Every combinator that joins two channels gives their union, so `opened` above fails with
`AccountError.NotFound | AccountError.Frozen.type` and `fold` matches both. Two shapes lose the union to the
compiler's own widening:

- A lambda whose `if` or `match` branches fail differently infers the join of the branches, not their union, and the
  join of unrelated roots is an intersection, which no observer accepts. Ascribe the lambda's result, or its
  branches.
- An enum's case without parameters is typed as the enum: `Eff.fail(Refused.Malformed)` is `Eff[Refused, Nothing]`.
  A channel that is part of an enum's simple cases takes an ascription. A `case object` and an enum case with
  parameters keep their own type.

The combinators that observe or transform the error - `either`, `fold`, `catchAll`, `catchSome`, `catchOnly`,
`mapError`, `tapError`, `option`, `alt`, `orElseFail`, `valueOr`, `retry` among them - filter the caught `Throwable`
through [`ErrorTest[E]`](errors.md#observing-an-error-channel-errortest), which the compiler derives at the call site
for a concrete channel. Anything that is not an `E` - a defect, a bug - passes through unhandled. On a `UEff` there is
no typed error to observe, so a handler there never runs.

`catchOnly` handles one arm of a union and keeps the rest:

```scala
val stillFrozen: Eff[AccountError.Frozen.type, Account] =
  opened.catchOnly((missing: AccountError.NotFound) => Eff.succeed(Account(missing.id, frozen = false)))
```

The residual channel is inferred for a handler that cannot fail. A handler that can fail into the residual ascribes
its failure to the residual type (`Eff.fail(e): Eff[R, Nothing]`), or the residual is inferred as that failure's own
type.

## An `IO` step before a typed step

In a for-comprehension each generator's `flatMap` is chosen by its own receiver, and `IO`'s member `flatMap` is chosen
before `Eff`'s extension. An `IO` generator followed by any `Eff` generator therefore does not compile. Mark each such
`IO` with `.eff`, which views it as a `UEff`:

```scala
val traced: Eff[AccountError.NotFound, Account] =
  for
    _       <- IO.println("looking up a-1").eff
    account <- find("a-1")
  yield account
```

An `IO` generator after the typed ones needs no mark. `Resource[IO, A]` takes `.eff` the same way in an `EffResource`
comprehension, and `Stream[IO, O]` in an `EffStream` one.

## Constructors and combinators

| Kind              | On `Eff`                                                                                     |
|-------------------|----------------------------------------------------------------------------------------------|
| Values            | `succeed`, `fail`, `unit`, `from(Either)`, `from(Option, ifNone)`, `from(Try, ifFailure)`, `from(EitherT)` |
| From `IO`         | `lift(IO[Either])`, `lift(IO[Option], ifNone)`, `attempt(io, ifFailure)`, `attempt(io)(pf)`  |
| Suspended         | `delay(Either)`, `blocking(Either)`, `suspend(a)`, `suspendBlocking(a)`, `defer(eff)`        |
| Callbacks         | `async`, `asyncAttempt(ifDefect)`, `fromFuture(io, ifFailure)`, `fromFuture(io)(pf)`         |
| Conditions        | `when`, `unless`, `raiseWhen`, `raiseUnless`, `cond`                                         |
| Collections       | `traverse`, `sequence`, `parTraverse`, `parSequence`, and the `_` forms that discard results  |
| Time and control  | `sleep`, `monotonic`, `realTime`, `cede`, `canceled`, `never`, `retry`                       |

| Kind              | On a value `eff: Eff[E, A]`                                                                  |
|-------------------|----------------------------------------------------------------------------------------------|
| Success           | `map`, `flatMap`, `subflatMap`, `flatTap`, `as`, `void`, `*>`, `<*`, `product`, `collectSome`, `collectRight` |
| Error             | `catchAll`, `catchSome`, `catchOnly`, `mapError`, `mapErrorPartial`, `alt`, `orElseSucceed`, `orElseFail`, `valueOr` |
| Both              | `fold`, `foldF`, `redeemAll`, `transform`, `attemptTap`, `tapError`, `flatTapError`          |
| Leaving the channel | `either` (a `UEff[Either[E, A]]`), `option`, `eitherT`, `absolve`                          |
| Concurrency       | `start`, `background`, `race`, `both`, `&>`, `<&`, `evalOn`                                  |
| Time              | `timeout(duration, error)`, `timeoutTo`, `timed`, `delayBy`, `andWait`                       |
| Lifecycle         | `bracket`, `bracketCase`, `guarantee`, `guaranteeCase`, `onCancel`, `cancelable`             |

A fibre started from an `Eff` completes with `Outcome.Errored(e)` for a typed failure. `fiber.joinNever` returns its
value or raises `e` on the joining effect's channel, and never completes if the fibre was cancelled;
`fiber.joinOrFail(error)` fails with `error` instead.

## Status codes as typed errors

`Eff.delay` and `Eff.blocking` take an `Either` that is evaluated each time the effect runs, as one `IO` step. A C
call's or a Java API's status becomes a typed error at the cost of the call:

```scala
def stepRow(stmt: Stmt): Eff[SqliteError, Boolean] =
  Eff.blocking(sqlite3_step(stmt) match
    case SQLITE_ROW  => Right(true)
    case SQLITE_DONE => Right(false)
    case code        => Left(SqliteError(code)))
```

The `Left` is raised from inside the step, so its error must be non-fatal, as every `TypedError` is. A blocking step
cannot be interrupted; [`StopFlag`](native-interop.md#stopping-a-blocking-c-call-stopflag) makes cancellation reach
one.

## Code generic in the error type

A function generic in `E` that observes the channel takes `using ErrorTest[E]`, fixes `E` from a value parameter that
comes before the evidence, and adds an overload for `Eff[Nothing, A]`:

```scala
import scala.annotation.{targetName, unused}
import boilerplate.ErrorTest

def audited[E <: Throwable, A](body: Eff[E, A], name: String)(using ErrorTest[E]): Eff[E, A] =
  body.tapError(e => IO.println(s"$name failed: ${e.getMessage}"))

@targetName("auditedInfallible")
def audited[A](body: Eff[Nothing, A], @unused name: String): Eff[Nothing, A] = body
```

Without the overload, a `UEff` or a bare `IO` argument leaves `E` to be solved from the evidence alone, which solves it
to `Throwable`; that test matches every throwable, and the handler then takes defects as typed errors. With it, the
infallible argument selects the overload, as it does for this library's own observers and `retry`.

## Views across an effect

`wiping` and `Secret.useEff` lend a view to a continuation that returns an effect, and the view stays valid until that
effect completes:

```scala
import boilerplate.*

def digestOf(material: Array[Byte]): UEff[Array[Byte]] =
  IO(Slice.of(material.clone())).wiping(view => Eff.suspend(sha256(view)))

def signed(message: Slice[Read]): UEff[Array[Byte]] =
  Secret.scoped(32)(fillRandom).use(key => key.useEff(view => Eff.suspend(hmac(view, message))))
```

- `IO[Slice[Write]].wiping(f)` runs `f` on the slice the `IO` acquires and then wipes it, after success, a typed
  failure or cancellation. Allocate the working copy inside the `IO`, so it is erased from the moment it exists.
- `useEff` holds the secret's read guard until the returned effect completes, where `use` holds it for the call
  alone. `Secret.scoped(n)(init)` is a resource that destroys the secret on release.
- Under [capture checking](bytes.md#enforcing-a-views-lifetime), returning the view, a view re-sliced from it or a
  closure over it, or storing it in a `Ref`, does not compile. A fibre started inside the continuation is not
  tracked: it must not outlive the returned effect.

## cats interop

Every cats and cats-effect instance for `IO` serves `Eff.Of[E]` (`[A] =>> Eff[E, A]`):

- `Async`, and with it `Sync`, `GenTemporal`, `GenConcurrent`, `GenSpawn`, `MonadCancel`, `Clock`, `Unique`, `Defer`;
  also `Monad`, `Parallel`, and `Semigroup` and `Monoid` over a `Semigroup` or `Monoid` success type.
- `MonadError[Eff.Of[E], E]`, whose `handleErrorWith` catches only an `E`, and `SemigroupK`, whose `combineK` falls back
  on a typed failure. Both need `ErrorTest[E]`.
- `EffResource.Of[E]` has `Async`, and with it `MonadCancel`.

There is no `Bifunctor`, `Foldable` or `Traverse`: the error is a `Throwable` on `IO`'s channel, not a value to fold.
There is no `Show` or `Eq`; `boilerplate-effect-testkit` provides the `Eq` law suites need.

```scala
import cats.effect.kernel.GenConcurrent
import cats.syntax.all.*

val concurrency: GenConcurrent[Eff.Of[AccountError], Throwable] = summon
val both: Eff[AccountError, (Account, Account)] = (find("a-1"), find("a-2")).parTupled
```

Import `boilerplate.effect.*` with a wildcard in every file that also imports `cats.syntax.all.*` or
`cats.effect.syntax.all.*`. The combinators whose names cats syntax also defines are declared at package level as
well, and only the wildcard import puts them ahead of cats syntax's conversions. A file that imports `Eff` by name has
its `map`, `flatMap`, `*>`, `race`, `timeout` and the rest captured by the conversion, which solves both operands to
one error type: the union is lost, and the loss surfaces later as an observer asking for evidence at the wrong type.
Where this library's signature differs from the conversion's, the captured call does not compile.

The cats names this library does not define - `recover`, `recoverWith`, `onError`, `adaptError`, `ensure`, `rethrow`,
`redeem`, `redeemWith`, `parMapN`, `parTupled`, `<+>` - resolve through the instances above.
