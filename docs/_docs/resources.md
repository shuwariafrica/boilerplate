---
title: Resources, wiring, retry and pools
---

# Resources, wiring, retry and pools

`boilerplate-effect`, on every platform.

## EffResource

`EffResource[E, A]` is a `cats.effect.Resource[IO, A]` whose acquisition fails with `E`. Resources composed in sequence
fail with the union of their channels, as `Eff` steps do.

```scala
import boilerplate.TypedError
import boilerplate.effect.*

final case class ConfigError(detail: String) extends TypedError(detail, None)
final case class DbError(detail: String) extends TypedError(detail, None)

val config: EffResource[ConfigError, Config] = EffResource.eval(loadConfig)
val database: EffResource[DbError, Db] = EffResource.make(connect)(closeDb)

val app: EffResource[ConfigError | DbError, (Config, Db)] =
  for
    c  <- config
    db <- database
  yield (c, db)

val rowCount: Eff[ConfigError | DbError, Int] = app.use((_, db) => count(db))
```

- A finaliser runs after success, a typed failure and cancellation alike. Release has no typed channel: whatever it
  raises is a defect.
- `use(f)` gives `f`'s channel joined with the acquisition's. The value is alive only until release, and nothing stops
  `f` returning it; a payload that release erases is lent through a continuation instead
  ([Views across an effect](effect.md#views-across-an-effect)).
- `make`, `makeFull`, `eval`, `pure` and `unit` construct; `use`, `use_` and `surround` run; `map`, `flatMap`,
  `evalMap`, `evalTap`, `both` and `onFinalize` compose. `absolve` gives the `Resource[IO, A]`, and a
  `Resource[IO, A]` is accepted wherever an `EffResource` is expected.

## Wiring services: `Provider`

A `Provider` is a recipe for one service: the `EffResource` that builds it, from the services it depends on.
`Provider.wire[Target]` assembles a set of them, at compile time, into the resource that builds `Target`.

```scala
val configProvider = Provider(config)
val databaseProvider = Provider((c: Config) => EffResource.make(connectTo(c))(closeDb))
val cacheProvider = Provider((c: Config) => EffResource.make(openCache(c))(closeCache))
val serverProvider = Provider((db: Db, cache: Cache) => EffResource.make(startServer(db, cache))(stopServer))

val server: EffResource[ConfigError | DbError, Server] =
  Provider.wire[Server](serverProvider, databaseProvider, cacheProvider, configProvider)
```

- A dependency is matched to the provider whose output is exactly its type; argument order does not matter.
- Each service is built once however many others need it - `Config` above is built once for both `Db` and `Cache` -
  and finalisers run in reverse order of construction.
- The result's channel is the union of the providers' channels.
- `Provider.apply` takes a resource with no dependencies or a function of up to eight.
- The expansion is the nested `EffResource` composition, with no registry and no look-up at run time.

The set must be exact. Every way it can be wrong is a compile error, and they are reported together:

```text
Provider.wire[Server] failed:
  - missing: no provider for Config
      required by: Db (argument 2), Cache (argument 3)
      note: argument 4 provides PgConfig <: Config; ascribe it to Provider[?, ?, Config] to supply it
  - unused: argument 4 (provides PgConfig) is not reachable from Server - remove it
  - unused: argument 5 (provides Metrics) is not reachable from Server - remove it
```

A service provided twice, a provider whose dependencies are not concrete types, and a cycle (reported alone, with its
path) are refused the same way. A provider publishes its service at a wider type by ascription:
`Provider[?, ?, Config]`.

## Retry

`RetryPolicy` describes how attempts are paced and bounded, and nothing about which errors to retry, so one policy
serves effects of any channel. `Eff.retry` and `EffResource.retry` interpret it.

```scala
import scala.concurrent.duration.*

val policy: RetryPolicy = RetryPolicy.fullJitter(100.millis).withMaxAttempts(5).withMaxDelay(2.seconds)

val connected: Eff[DbError, Db] = Eff.retry(connect, policy)
val transient: Eff[DbError, Db] = Eff.retry(connect, policy, (e: DbError) => e.detail != "bad password")
val reconnecting: EffResource[DbError, Db] = EffResource.retry(database, policy)
val supervised: Eff[DbError, Unit] =
  Eff.retry(worker, RetryPolicy.exponential(1.second).withMaxAttempts(5).withResetAfter(10.minutes))
```

| Backoff                         | Delay before retry `n`                                            |
|---------------------------------|-------------------------------------------------------------------|
| `constant(d)`                   | `d`                                                               |
| `exponential(d[, factor])`      | `d * factor^(n-1)`, factor 2 by default                           |
| `fullJitter(d[, factor])`       | Uniform in `[0, d * factor^(n-1)]`, factor 2 by default           |
| `decorrelated(d[, factor])`     | Uniform between `d` and the previous delay times `factor`, 3 by default; bound it with `withMaxDelay` |

- `withMaxAttempts(n)` counts every execution, the first included. With neither it nor `withMaxCumulativeDelay`,
  retrying never stops.
- `withMaxDelay(d)` caps each delay; `withMaxCumulativeDelay(d)` caps the total time slept, and retrying stops rather
  than sleep past it.
- `withResetAfter(d)` starts the schedule over - first delay, fresh bounds - after an attempt that ran at least `d`
  before failing, so a long-running worker restarts after each healthy run while a crash loop still backs off and
  stops.
- A third argument `retryOn: E => Boolean` chooses which typed errors to retry; another, `onRetry`, is told the
  attempt number, the error and the delay before each sleep.
- A defect is never retried. An infallible effect, a `UEff` or a bare `IO`, runs once.
- Jitter is spread for load, not secrecy: each run of the effect draws a fresh, non-cryptographic sequence.
- `EffResource.retry` retries acquisition alone. A failed attempt has released what it had acquired, the next attempt
  acquires the whole composed resource again, and the code using the resource never runs twice. Retry an inner
  resource before composing to repeat that stage alone.

## Pool

`Pool[E, A]` is a bounded pool of values built by an `EffResource[E, A]`. A lease is itself a resource: it holds an
entry for its scope and returns it on release.

```scala
import scala.concurrent.duration.*

val pool: EffResource[Nothing, Pool[DbError, Db]] =
  Pool(database, Pool.Config(8).withIdleTimeout(30.seconds))

val leased: Eff[DbError | Pool.Exhausted, Int] =
  pool.use(p => p.lease.use(db => count(db)))

val resetting: EffResource[Nothing, Pool[DbError, Db]] =
  Pool(
    database,
    Pool.Config(4).withExhaustion(Pool.Exhaustion.Wait(5.seconds, 16)),
    Pool.Hooks.reset(db => rollback(db))
  )
```

`Pool.keyed` keeps entries apart by a key, such as the host a connection reaches, building an entry of key `k` with
`create(k)`, and a lease names its key:

```scala
final case class Host(name: String, port: Int)

val clients: EffResource[Nothing, Pool.Keyed[Host, NetError, Socket]] =
  Pool.keyed(
    (host: Host) => EffResource.make(dial(host))(hangUp),
    Pool.Config(4).withTotal(64).withIdleTimeout(90.seconds),
    Pool.Hooks.healthy((socket, age) => if age.idle < 30.seconds then Eff.succeed(true) else ping(socket))
  )

val answer: Eff[NetError | Pool.Exhausted, Reply] =
  clients.use(p => p.lease(Host("db-1", 5432)).use(socket => send(socket, query)))
```

- A lease fails with the factory's own error or with `Pool.Exhausted`, and nothing else. Under `Exhaustion.Fail`, the
  default, an exhausted pool raises at once. Under `Exhaustion.Wait(deadline, most)` the lease waits and raises at the
  deadline, or at once where `most` leases already wait for its key: what an overloaded program sheds rather than let
  every lease wait out the deadline. A `most` of 0 waits for none, and `Int.MaxValue` bounds nothing. `withExhaustion`
  raises for a negative deadline or bound. A waiting lease that is cancelled leaves at once.
- `Pool.Config(capacity)` bounds the entries of each key, idle ones counted, and `withTotal(n)` bounds them across
  keys; a keyed pool has no bound across keys unless it is set. A pool with no key has one bound, the smaller of the
  two.
- A lease of a key under its bound, at the total bound, destroys another key's longest-idle entry and builds its own
  rather than waiting (`Pool.Reason.Displaced`). Waiting leases are served in the order they arrived, each as soon as
  there is room for its key.
- An entry returns on release after success, a typed failure and cancellation alike. A typed failure during use does
  not mark the entry broken; `p.invalidate(entry)` does, and the entry is destroyed when its lease releases it.
- The pool runs no background fibre and no timer. An idle entry past its idle timeout or its lifetime, or one its
  health check refuses, is destroyed when a lease next reaches for it, and no such entry is ever lent. `Pool.sweep(p)`
  destroys every idle entry past either across keys, and forgets keys left with no entry: a program whose idle entries
  hold sockets runs it on its own schedule.

A pool of connections to servers behind failover, a redeployment or a balancer sets each entry's lifetime, and one
under overload bounds the leases that may wait:

```scala
val behindFailover: EffResource[Nothing, Pool.Keyed[Host, NetError, Socket]] =
  Pool.keyed(
    (host: Host) => EffResource.make(dial(host))(hangUp),
    Pool
      .Config(8)
      .withTotal(64)
      .withLifetime(least = 25.minutes, most = 30.minutes)
      .withExhaustion(Pool.Exhaustion.Wait(deadline = 2.seconds, most = 32))
      .withObserver[Host]((host, event) => record(host, event))
  )
```

- `withLifetime(least, most)` draws each entry's lifetime between the two as it is built, so entries built together
  retire apart, and destroys it past that (`Pool.Reason.Retired`) when a lease next reaches for it, when it comes back,
  or when it is swept: a busy pool's entries, never idle for long, still follow a server that moves or rotates its
  credentials. A `least` that is not positive, or past `most`, raises.

```scala
import cats.effect.IO

def sweeping(p: Pool.Keyed[Host, NetError, Socket]): IO[Nothing] =
  (IO.sleep(1.minute) *> Pool.sweep(p).absolve).foreverM
```

- `Pool.Hooks.healthy(f)` checks an idle entry before lending it. `f` takes the entry, or the entry and its `Pool.Age`:
  how long it has sat idle and how long it has lived, for a probe run only after an idle spell. A check that raises or
  is cancelled destroys the entry, since a probe cut off part-way can leave a connection mid-exchange, and a raised
  defect propagates from the lease.
- `Pool.Hooks.reset(f)` runs as an entry comes back, before any waiting lease can receive it, so a statement's read
  transaction ends while the entry sits idle. `false` from either hook destroys the entry; a reset that raises destroys
  it, and the defect propagates from the releasing lease. `withHealthy` and `withReset` add the other hook.
- A finaliser that raises does so to whoever ended its entry: the releasing lease, `Pool.sweep`, or the pool's close. A
  sweep and a close destroy every entry they take and raise the first defect after. An entry a lease discards on its way
  to another - expired, retired, refused, displaced - sends its finaliser's defect to the failure reporter of the
  execution context the lease runs on, and the lease goes on. Either way the entry's place is given back.
- When the pool's own scope ends, idle entries are destroyed, and each lent entry is destroyed when its lease releases
  it. A lease from a closed pool raises `IllegalStateException`.
- The pooled type is a reference type (`A <: AnyRef`), since entries are tracked by identity; an opaque handle over a
  reference declares `<: AnyRef` to be poolable. Keys compare by `equals` and `hashCode`.
- `Pool.keyed` builds a `Pool.Keyed[K, E, A]`, and `Pool[E, A]` is the keyed pool whose key is `Unit`, so a function
  written over `Pool.Keyed`, as `Pool.stats`, `Pool.sweep` and `invalidate` are, takes either.
- `Pool.Config(capacity).withObserver(f)` reports each `Pool.Event`, and `withObserver((key, event) => ...)` each
  with the key it was done for, a displaced entry's its own. `Event.Shed` is a lease the waiting bound refused, and
  `Event.Exhausted` one that found no entry in time.
- `Pool.Config(capacity)` is a `Pool.Config[Any]`, which serves a pool of any key; `withObserver` with a key narrows
  it to the key's type. That type comes from the pool where the config is written in `Pool.keyed`'s call with
  `withObserver` the last of its `with` methods and the call's result type is not declared; elsewhere name it, as
  above. `Pool.stats(p)` counts idle, lent and waiting across keys, and `Pool.stats(p, key)` for one key.
- Retrying entry creation is `EffResource.retry` on the factory; the pool has no retry setting of its own.
