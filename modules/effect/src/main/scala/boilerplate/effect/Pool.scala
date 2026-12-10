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

import scala.collection.immutable.Queue
import scala.concurrent.duration.FiniteDuration
import scala.concurrent.duration.NANOSECONDS

import cats.effect.IO
import cats.effect.kernel.Deferred
import cats.effect.kernel.Outcome
import cats.effect.kernel.Poll
import cats.effect.kernel.Ref
import cats.effect.kernel.Resource
import cats.syntax.foldable.*

import boilerplate.Check
import boilerplate.TypedError

/** A pool with no key: one set of entries - connections, statements, contexts - leased by `lease`.
  * It is a [[Pool$.Keyed keyed pool]] whose key is `Unit`: its behaviour is described there, and
  * `stats`, `sweep` and `invalidate` take it as they take any keyed pool.
  */
// Its parameters pass straight to the engine's fields, so they take names of their own: under the fields' names they
// would shadow them.
final class Pool[E <: Throwable, A <: AnyRef] private[effect] (
  c: Pool.Config[Unit],
  s: Ref[IO, Pool.State[Unit, A]],
  f: Unit => EffResource[E, A],
  h: Pool.Hooks[A]
) extends Pool.Keyed[Unit, E, A](c, s, f, h)

object Pool:
  /** A bounded pool of `A`s, kept apart by a key `K`: connections by the target they reach;
    * [[Pool]] is the one with no key. A lease hands out an idle entry of its key or builds one
    * within the bounds, and returns it on release; entries are destroyed when unhealthy, expired,
    * retired at the end of their lifetime, invalidated, displaced, or when the pool's own scope
    * ends.
    *
    * Two bounds hold: at most `capacity` entries of one key, and, where `withTotal` sets one, at
    * most `total` across keys, idle entries counted. A lease whose key is under its bound, at the
    * total bound, displaces the longest-idle entry of another key. Leases that wait are served in
    * the order they arrived.
    *
    * A pool holds no background fibre and no timer: an idle entry that has expired, outlived its
    * lifetime or gone unhealthy is destroyed when it is next reached for, or by
    * [[Pool$.sweep sweep]], which a program runs on its own schedule, and an entry past its
    * lifetime is destroyed when it comes back. No stale entry is ever lent.
    *
    * A finaliser that raises does so to whoever ended its entry: the releasing lease,
    * [[Pool$.sweep sweep]], or the pool's close. An entry a lease discards on its way to another -
    * expired, refused by its check, displaced, or granted to a waiter that left - has no such
    * caller: its finaliser's defect goes to the failure reporter of the execution context the lease
    * runs on (the runtime's, unless the program moved it with `evalOn`), and the lease goes on.
    * Either way the entry's place is given back.
    *
    * A pooled value is a reference: entries are tracked by identity, so an opaque handle type over
    * a reference declares `<: AnyRef` to be poolable. Keys are compared by value, through `equals`
    * and `hashCode`.
    */
  sealed class Keyed[K, E <: Throwable, A <: AnyRef] private[effect] (
    private[effect] val config: Pool.Config[K],
    private[effect] val state: Ref[IO, Pool.State[K, A]],
    private[effect] val create: K => EffResource[E, A],
    private[effect] val hooks: Pool.Hooks[A]
  )

  /** A lease found no entry free: raised at once under [[Exhaustion.Fail Fail]], and under
    * [[Exhaustion.Wait Wait]] at its deadline, or at once where as many leases as it allows already
    * wait for the same key.
    */
  final case class Exhausted(capacity: Int) extends TypedError(s"pool of $capacity exhausted", None)

  /** What a lease does when every entry it could have is in use. */
  enum Exhaustion derives CanEqual:
    /** Raise [[Exhausted]] immediately. */
    case Fail

    /** Wait for an entry, raising [[Exhausted]] once `deadline` passes, or at once where `most`
      * leases already wait for the same key: what a program overloaded sheds, rather than every
      * lease past the bounds waiting out the deadline. A `most` of 0 waits for none.
      */
    case Wait(deadline: FiniteDuration, most: Int)

  /** What a pool did, as reported, with the key it was done for, to
    * [[Config.withObserver withObserver]].
    */
  enum Event derives CanEqual:
    /** An entry was built by `create`. */
    case Created

    /** An entry came back to the idle list. */
    case Returned

    /** An entry was handed to a lease; `idle` distinguishes reuse from a fresh build. */
    case Leased(idle: Boolean)

    /** An entry's finaliser ran. */
    case Destroyed(reason: Reason)

    /** A lease found no entry free: at once under [[Exhaustion.Fail Fail]], at its deadline under
      * [[Exhaustion.Wait Wait]].
      */
    case Exhausted

    /** A lease was refused at once because `Wait`'s bound of leases already waiting for its key was
      * reached: the bound shed it, where `Exhausted` reports a lease that found no entry in time.
      */
    case Shed
  end Event

  /** Why an entry was destroyed. */
  enum Reason derives CanEqual:
    /** The health check refused the idle entry a lease had reached for. */
    case Unhealthy

    /** The entry had been idle for longer than `idleTimeout`. */
    case Expired

    /** A consumer called `invalidate` on the entry before releasing its lease. */
    case Invalidated

    /** The pool's own scope ended, so the entry was destroyed instead of kept. */
    case Closed

    /** The reset hook refused the returning entry, or raised. */
    case Unreset

    /** The entry was idle when a lease of another key needed its place under the total bound. */
    case Displaced

    /** The entry had lived out the lifetime [[Config.withLifetime withLifetime]] drew for it. */
    case Retired
  end Reason

  /** How long an idle entry has been idle, and how long it has lived since it was built: what a
    * health check weighs, such as probing a connection only once it has sat idle long enough.
    */
  final case class Age(idle: FiniteDuration, lived: FiniteDuration) derives CanEqual

  /** What a pool checks of its entries: `healthy` on an idle entry before lending it, given its
    * [[Age]], and `reset` on an entry coming back, before any waiting lease can receive it -
    * `false` from either destroys the entry. A health check that raises or is cancelled destroys
    * the entry too, since a probe cut off part-way can leave a connection mid-exchange; the check's
    * defect propagates from the lease, as a reset's does from the releasing one.
    */
  final case class Hooks[A](healthy: (A, Age) => UEff[Boolean], reset: A => UEff[Boolean])

  object Hooks:
    /** Checks nothing. */
    def none[A]: Hooks[A] = Hooks((_, _) => Eff.succeed(true), _ => Eff.succeed(true))

    /** Checks an idle entry's health before lending it, whatever its age. */
    def healthy[A](f: A => UEff[Boolean]): Hooks[A] = Hooks((a, _) => f(a), _ => Eff.succeed(true))

    /** Checks an idle entry's health before lending it, given how long it has been idle and lived. */
    def healthy[A](f: (A, Age) => UEff[Boolean]): Hooks[A] = Hooks(f, _ => Eff.succeed(true))

    /** Resets an entry as it comes back: a statement's `sqlite3_reset` and
      * `sqlite3_clear_bindings`, a context's `llama_memory_clear`.
      */
    def reset[A](f: A => UEff[Boolean]): Hooks[A] = Hooks((_, _) => Eff.succeed(true), f)

    extension [A](h: Hooks[A])
      /** The same hooks, checking health with `f`, whatever the entry's age. */
      def withHealthy(f: A => UEff[Boolean]): Hooks[A] = h.copy(healthy = (a, _) => f(a))

      /** The same hooks, checking health with `f`, given the entry's age. */
      def withHealthy(f: (A, Age) => UEff[Boolean]): Hooks[A] = h.copy(healthy = f)

      /** The same hooks, resetting with `f`. */
      def withReset(f: A => UEff[Boolean]): Hooks[A] = h.copy(reset = f)
  end Hooks

  /** A pool's settings, for a pool whose keys are `K`s (or any, as `Config(capacity)` is); build
    * with `Config(capacity)` and refine through the `with` methods.
    */
  final case class Config[-K] private (
    capacity: Int,
    total: Option[Int],
    exhaustion: Exhaustion,
    idleTimeout: Option[FiniteDuration],
    lifetime: Option[(FiniteDuration, FiniteDuration)],
    observer: (K, Event) => IO[Unit]
  )

  object Config:
    /** A pool of `capacity` entries a key, with no bound across keys, that fails rather than waits,
      * keeps idle entries indefinitely, and observes nothing. A non-positive `capacity` is a
      * programmer error and raises.
      */
    def apply(capacity: Int): Config[Any] =
      Check(capacity > 0, "capacity must be positive")
      Config(capacity, None, Exhaustion.Fail, None, None, (_, _) => IO.unit)

    extension [K](c: Config[K])
      /** The same settings, holding at most `total` entries across every key. A non-positive
        * `total` raises.
        */
      def withTotal(total: Int): Config[K] =
        Check(total > 0, "total must be positive")
        c.copy(total = Some(total))

      /** The same settings, with `e` deciding what an exhausted lease does. A `Wait` with a
        * negative deadline or bound raises.
        */
      def withExhaustion(e: Exhaustion): Config[K] =
        val sound = e match
          case Exhaustion.Wait(deadline, most) => deadline.length >= 0 && most >= 0
          case Exhaustion.Fail                 => true
        Check(sound, "a Wait's deadline and bound must not be negative")
        c.copy(exhaustion = e)

      /** The same settings, destroying an entry idle for longer than `d` when it is next reached
        * for, or swept.
        */
      def withIdleTimeout(d: FiniteDuration): Config[K] = c.copy(idleTimeout = Some(d))

      /** The same settings, each entry living between `least` and `most`, drawn when it is built so
        * that entries built together do not end together, and destroyed past it when it is next
        * reached for, comes back, or is swept: how a busy pool, whose entries are never idle for
        * long, follows a server that moves or rotates. A `least` that is not positive, or past
        * `most`, raises.
        */
      def withLifetime(least: FiniteDuration, most: FiniteDuration): Config[K] =
        Check(least.length > 0 && least <= most, "lifetime must be positive, least to most")
        c.copy(lifetime = Some((least, most)))

      /** The same settings, reporting every [[Event]] to `f`; anything `f` raises is a defect. */
      def withObserver(f: Event => IO[Unit]): Config[K] = c.copy(observer = (_, e) => f(e))

      /** The same settings, reporting every [[Event]] with the key it was done for to `f`: a keyed
        * pool's events by target. Anything `f` raises is a defect. The key's type is the pool's
        * where the settings are written in `Pool.keyed`'s call with this the last of their `with`
        * methods and the call's result type is not declared; elsewhere name it,
        * `withObserver[Peer]((key, event) => ...)`, or the key is an `Any`.
        */
      def withObserver[K2 <: K](f: (K2, Event) => IO[Unit]): Config[K2] = c.copy(observer = f)
    end extension
  end Config

  /** A snapshot of a pool, or of one key's part of it: its bound (`Int.MaxValue` across the keys of
    * a pool with no total), how many entries are idle, how many are lent, and how many leases are
    * waiting for one.
    */
  final case class Stats(capacity: Int, idle: Int, inUse: Int, waiting: Int) derives CanEqual

  final private[effect] case class Entry[K, A <: AnyRef](
    key: K,
    value: A,
    release: Resource.ExitCase => IO[Unit],
    born: FiniteDuration,
    idleSince: FiniteDuration,
    retires: Option[FiniteDuration]
  )

  // One key's part: its idle entries, most recently returned first, and how many it holds - idle, lent and being
  // built.
  final private[effect] case class Slot[K, A <: AnyRef](idle: List[Entry[K, A]], count: Int, lent: Int)

  final private[effect] class Waiter[K, A <: AnyRef](val key: K, val grant: Deferred[IO, Grant[K, A]])

  // What a waiting lease is handed.
  private[effect] enum Grant[K, A <: AnyRef]:
    case Reuse(entry: Entry[K, A])
    case Build(displaced: Option[Entry[K, A]])
    case Shut()

  final private[effect] case class State[K, A <: AnyRef](
    slots: Map[K, Slot[K, A]],
    total: Int,
    waiting: Queue[Waiter[K, A]],
    invalidated: List[A],
    closed: Boolean
  )

  // A lease's next step, decided against the state.
  private enum Step[K, A <: AnyRef]:
    case Reuse(entry: Entry[K, A])
    case Build(displaced: Option[Entry[K, A]])
    case Wait(waiter: Waiter[K, A])
    case Full()
    case Shed()
    case Shut()

  /** A pool over `create`, with no key, closed when its own scope ends: every idle entry is
    * destroyed then, and an entry still lent is destroyed when its lease releases it.
    */
  def apply[E <: Throwable, A <: AnyRef](create: EffResource[E, A], config: Config[Unit]): EffResource[Nothing, Pool[E, A]] =
    apply(create, config, Hooks.none[A])

  /** As the two-argument form, with `hooks` checking idle entries before a lease and resetting
    * entries as they come back.
    */
  def apply[E <: Throwable, A <: AnyRef](
    create: EffResource[E, A],
    config: Config[Unit],
    hooks: Hooks[A]
  ): EffResource[Nothing, Pool[E, A]] =
    // One key, so the smaller of its two bounds is the pool's, and what its stats report.
    val bounded = config.withTotal(bound(config))
    open[Unit, E, A, Pool[E, A]](s => new Pool(bounded, s, _ => create, hooks))

  /** A pool that builds an entry of key `k` with `create(k)`: connections by target. */
  def keyed[K, E <: Throwable, A <: AnyRef](create: K => EffResource[E, A], config: Config[K]): EffResource[Nothing, Keyed[K, E, A]] =
    keyed(create, config, Hooks.none[A])

  /** As the two-argument form of `keyed`, with `hooks`. */
  // Not an overload of `apply`: four alternatives of two arities each would leave a hook's lambda untyped, where one
  // of each arity gives it the entry's type from `create`.
  def keyed[K, E <: Throwable, A <: AnyRef](
    create: K => EffResource[E, A],
    config: Config[K],
    hooks: Hooks[A]
  ): EffResource[Nothing, Keyed[K, E, A]] =
    open[K, E, A, Keyed[K, E, A]](s => new Keyed(config, s, create, hooks))

  // A pool of either kind over an empty state, closed when its scope ends.
  private def open[K, E <: Throwable, A <: AnyRef, P <: Keyed[K, E, A]](make: Ref[IO, State[K, A]] => P): EffResource[Nothing, P] =
    Resource.make(IO.ref(State[K, A](Map.empty, 0, Queue.empty, Nil, closed = false)).map(make))(p => close(p))

  private def most(c: Config[?]): Int = c.total.getOrElse(Int.MaxValue)

  private def bound(c: Config[?]): Int = math.min(c.capacity, most(c))

  // Why an idle entry ends at `now`, if it does: its lifetime lived out, or idle past the idle timeout.
  private def ending(c: Config[?], e: Entry[?, ?], now: FiniteDuration): Option[Reason] =
    if e.retires.exists(now >= _) then Some(Reason.Retired)
    else if c.idleTimeout.exists(t => now - e.idleSince > t) then Some(Reason.Expired)
    else None

  // When an entry built at `now` retires: drawn between the lifetime's bounds, where the pool sets one.
  // The draw is total (`least` is positive, so the span plus one stays within a `Long`) and the sum saturates, so no
  // bound makes a build raise once its entry exists. The source is the library's own, not a parameter: what the spread
  // is for, entries and processes retiring apart, needs no source a caller chooses, and a test that needs one instant
  // sets `least` to `most`.
  private def retirement(c: Config[?], now: FiniteDuration): IO[Option[FiniteDuration]] =
    c.lifetime.fold(IO.pure(None)) { (least, most) =>
      IO {
        val lived = least.toNanos + scala.util.Random.nextLong(most.toNanos - least.toNanos + 1)
        Some(FiniteDuration(if now.toNanos > Long.MaxValue - lived then Long.MaxValue else now.toNanos + lived, NANOSECONDS))
      }
    }

  private def close[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A]): IO[Unit] =
    p.state
      .modify { s =>
        val idle = s.slots.values.toList.flatMap(_.idle)
        val slots = s.slots.map((k, sl) => k -> sl.copy[K, A](idle = Nil, count = sl.count - sl.idle.length))
        (s.copy(slots = slots, total = s.total - idle.length, waiting = Queue.empty, closed = true), (idle, s.waiting))
      }
      .flatMap { (idle, waiting) =>
        waiting.toList.traverse_(w => w.grant.complete(Grant.Shut()).void) *> destroyAll(p, idle.map(_ -> Reason.Closed))
      }

  private def destroyAll[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A], es: List[(Entry[K, A], Reason)]): IO[Unit] =
    es.foldLeft(IO.pure(Option.empty[Throwable]))((acc, er) =>
      acc.flatMap(first => destroy(p, er._1, er._2).attempt.map(r => first.orElse(r.left.toOption)))
    ).flatMap(_.fold(IO.unit)(t => IO.raiseError(t)))

  private def destroy[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A], e: Entry[K, A], reason: Reason): IO[Unit] =
    e.release(Resource.ExitCase.Succeeded).guarantee(p.config.observer(e.key, Event.Destroyed(reason)))

  /** A snapshot of `p` across its keys, consistent at one instant. */
  def stats[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A]): UEff[Stats] =
    p.state.get.map { s =>
      Stats(most(p.config), s.slots.values.map(_.idle.length).sum, s.slots.values.map(_.lent).sum, s.waiting.length)
    }

  /** A snapshot of `p`'s entries of `key`, consistent at one instant. */
  def stats[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A], key: K): UEff[Stats] =
    p.state.get.map { s =>
      val sl = s.slots.get(key)
      Stats(bound(p.config), sl.fold(0)(_.idle.length), sl.fold(0)(_.lent), s.waiting.count(_.key.equals(key)))
    }

  /** Destroys every idle entry of `p` past its idle timeout or its lifetime, across keys: what a
    * program runs on its own schedule where idle entries hold what they should give back, such as
    * sockets, between leases.
    */
  def sweep[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A]): UEff[Unit] =
    if p.config.idleTimeout.isEmpty && p.config.lifetime.isEmpty then IO.unit
    else
      IO.uncancelable(_ =>
        IO.monotonic.flatMap { now =>
          p.state
            .modify { s =>
              val ended = s.slots.values.toList.flatMap(_.idle.flatMap(e => ending(p.config, e, now).map(e -> _)))
              val slots = s.slots.flatMap { (k, sl) =>
                val kept = sl.idle.filter(e => ending(p.config, e, now).isEmpty)
                val left = sl.copy(idle = kept, count = sl.count - (sl.idle.length - kept.length))
                if left.count == 0 then None else Some(k -> left)
              }
              dispatch(p, s.copy(slots = slots, total = s.total - ended.length)) match
                case (s2, grants) => (s2, (ended, grants))
            }
            .flatMap { (ended, grants) =>
              destroyAll(p, ended).guarantee(handOut(grants))
            }
        }
      )

  extension [K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A])
    /** Leases an entry of `key` for the resource's scope: an idle one, health-checked and
      * unexpired, or a freshly built one within the bounds. The entry returns to the pool on
      * release - after success, after a typed failure, and after cancellation alike - so the
      * channel is the factory's own error or [[Exhausted]] and nothing else. Leasing from a pool
      * whose scope has already ended is a programmer error and raises rather than joining that
      * channel.
      */
    def lease(key: K): EffResource[E | Exhausted, A] =
      Resource
        .applyFull[IO, (A, Boolean)] { poll =>
          IO.monotonic.flatMap { start =>
            val deadline = p.config.exhaustion match
              case Exhaustion.Wait(d, _) => Some(start + d)
              case Exhaustion.Fail       => None
            obtain(p, key, poll, deadline).map((e, built) => ((e.value, built), (ec: Resource.ExitCase) => giveBack(p, e, ec)))
          }
        }
        // Reported once the entry is the lease's, so an observer that raises fails the lease and the entry goes back.
        .evalMap { (a, built) =>
          val reported =
            if built then p.config.observer(key, Event.Created) *> p.config.observer(key, Event.Leased(false))
            else p.config.observer(key, Event.Leased(true))
          reported.as(a)
        }

    /** Marks the leased `a` for destruction on return instead of reuse - the seam for a consumer
      * that knows the entry is broken, which a typed failure during use does not by itself imply.
      */
    def invalidate(a: A): UEff[Unit] = p.state.update(s => s.copy(invalidated = a :: s.invalidated))
  end extension

  extension [E <: Throwable, A <: AnyRef](p: Pool[E, A])
    /** Leases an entry of a pool with no key; see `lease(key)`. */
    def lease: EffResource[E | Exhausted, A] = (p: Keyed[Unit, E, A]).lease(())

  // The next step for a lease of `key`: an idle entry of the key; a build within both bounds, displacing another
  // key's longest-idle entry at the total bound; else a place in the queue, or none under Fail.
  private def decide[K, A <: AnyRef](c: Config[K], s: State[K, A], key: K, waiter: => Waiter[K, A]): (State[K, A], Step[K, A]) =
    if s.closed then (s, Step.Shut())
    else
      val sl = s.slots.getOrElse(key, Slot[K, A](Nil, 0, 0))
      // A waiting lease waits on what a lease of its key would wait on, and is served in the same step that frees
      // room, so a lease that finds room takes it without passing one that could have used it.
      sl.idle match
        case e :: rest =>
          (s.copy(slots = s.slots.updated(key, sl.copy(idle = rest, lent = sl.lent + 1))), Step.Reuse(e))
        case Nil =>
          if sl.count < c.capacity && s.total < most(c) then
            (s.copy(slots = s.slots.updated(key, sl.copy(count = sl.count + 1, lent = sl.lent + 1)), total = s.total + 1), Step.Build(None))
          else if sl.count < c.capacity then
            longestIdle(s, key) match
              case Some((k2, e)) =>
                val s2 = take(s, k2, e)
                val sl2 = s2.slots.getOrElse(key, Slot[K, A](Nil, 0, 0))
                (s2.copy(slots = s2.slots.updated(key, sl2.copy(count = sl2.count + 1, lent = sl2.lent + 1)), total = s2.total + 1),
                 Step.Build(Some(e))
                )
              case None => queue(c, s, key, waiter)
          else queue(c, s, key, waiter)
      end match

  // A place in the queue, under Wait while fewer than its `most` leases wait for the key; else none.
  private def queue[K, A <: AnyRef](c: Config[K], s: State[K, A], key: K, waiter: => Waiter[K, A]): (State[K, A], Step[K, A]) =
    c.exhaustion match
      case Exhaustion.Wait(_, most) =>
        if s.waiting.count(_.key.equals(key)) < most then
          val w = waiter
          (s.copy(waiting = s.waiting.enqueue(w)), Step.Wait(w))
        else (s, Step.Shed())
      case Exhaustion.Fail => (s, Step.Full())

  // The longest-idle entry of a key other than `key`.
  private def longestIdle[K, A <: AnyRef](s: State[K, A], key: K): Option[(K, Entry[K, A])] =
    s.slots.iterator
      .filter((k, sl) => !k.equals(key) && sl.idle.nonEmpty)
      .map((k, sl) => (k, sl.idle.minBy(_.idleSince)))
      .minByOption(_._2.idleSince)

  // Removes idle `e` of `k`, counting it gone.
  private def take[K, A <: AnyRef](s: State[K, A], k: K, e: Entry[K, A]): State[K, A] =
    val sl = s.slots(k)
    val left = sl.copy(idle = sl.idle.filterNot(_ eq e), count = sl.count - 1)
    s.copy(slots = if left.count == 0 then s.slots - k else s.slots.updated(k, left), total = s.total - 1)

  // Serves waiting leases in arrival order while the state allows: an idle entry of the waiter's key, else a build
  // within both bounds, displacing another key's longest-idle entry at the total bound. A waiter its key's bound
  // holds back keeps its place, and those behind it may still be served.
  private def dispatch[K, E <: Throwable, A <: AnyRef](
    p: Keyed[K, E, A],
    s: State[K, A]): (State[K, A], List[(Waiter[K, A], Grant[K, A])]) =
    val c = p.config
    @scala.annotation.tailrec
    def go(
      rest: List[Waiter[K, A]],
      kept: Queue[Waiter[K, A]],
      st: State[K, A],
      out: List[(Waiter[K, A], Grant[K, A])]): (State[K, A], List[(Waiter[K, A], Grant[K, A])]) =
      rest match
        case Nil       => (st.copy(waiting = kept), out.reverse)
        case w :: tail =>
          val sl = st.slots.getOrElse(w.key, Slot[K, A](Nil, 0, 0))
          sl.idle match
            case e :: more =>
              go(tail, kept, st.copy(slots = st.slots.updated(w.key, sl.copy(idle = more, lent = sl.lent + 1))), (w, Grant.Reuse(e)) :: out)
            case Nil if sl.count < c.capacity && st.total < most(c) =>
              val st2 = st.copy(slots = st.slots.updated(w.key, sl.copy(count = sl.count + 1, lent = sl.lent + 1)), total = st.total + 1)
              go(tail, kept, st2, (w, Grant.Build(None)) :: out)
            case Nil if sl.count < c.capacity =>
              longestIdle(st, w.key) match
                case Some((k2, e)) =>
                  val st2 = take(st, k2, e)
                  val sl2 = st2.slots.getOrElse(w.key, Slot[K, A](Nil, 0, 0))
                  val st3 =
                    st2.copy(slots = st2.slots.updated(w.key, sl2.copy(count = sl2.count + 1, lent = sl2.lent + 1)), total = st2.total + 1)
                  go(tail, kept, st3, (w, Grant.Build(Some(e))) :: out)
                case None => go(tail, kept.enqueue(w), st, out)
            case Nil => go(tail, kept.enqueue(w), st, out)
          end match
    go(s.waiting.toList, Queue.empty, s, Nil)
  end dispatch

  // Completes the grants a dispatch made. A waiter that left before its grant landed gives it back (`abandon`).
  private def handOut[K, A <: AnyRef](grants: List[(Waiter[K, A], Grant[K, A])]): IO[Unit] =
    grants.traverse_((w, g) => w.grant.complete(g).void)

  // A lease's entry: reached for, vetted, built or waited for, until one is lent or the lease fails; whether it was
  // built for the lease.
  private def obtain[K, E <: Throwable, A <: AnyRef](
    p: Keyed[K, E, A],
    key: K,
    poll: Poll[IO],
    deadline: Option[FiniteDuration]
  ): IO[(Entry[K, A], Boolean)] =
    IO.monotonic.flatMap { now =>
      IO.deferred[Grant[K, A]].flatMap { d =>
        p.state.modify(s => decide(p.config, s, key, new Waiter(key, d))).flatMap {
          case Step.Shut()           => IO.raiseError(new IllegalStateException("pool is closed"))
          case Step.Full()           => p.config.observer(key, Event.Exhausted) *> IO.raiseError(Exhausted(bound(p.config)))
          case Step.Shed()           => p.config.observer(key, Event.Shed) *> IO.raiseError(Exhausted(bound(p.config)))
          case Step.Reuse(e)         => vet(p, key, e, now, poll, deadline)
          case Step.Build(displaced) => build(p, key, displaced, now, poll)
          case Step.Wait(w)          =>
            val left = deadline.fold(FiniteDuration(0, "s"))(_ - now)
            poll(w.grant.get.map(Option(_)).timeoutTo(left, IO.pure(None)))
              .onCancel(abandon(p, w))
              .flatMap {
                case None => abandon(p, w) *> p.config.observer(key, Event.Exhausted) *> IO.raiseError(Exhausted(bound(p.config)))
                case Some(Grant.Reuse(e))         => IO.monotonic.flatMap(t => vet(p, key, e, t, poll, deadline))
                case Some(Grant.Build(displaced)) => IO.monotonic.flatMap(t => build(p, key, displaced, t, poll))
                case Some(Grant.Shut())           => IO.raiseError(new IllegalStateException("pool is closed"))
              }
        }
      }
    }

  // A waiter that leaves: out of the queue, or, where its grant has landed, the grant given back.
  private def abandon[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A], w: Waiter[K, A]): IO[Unit] =
    p.state
      .modify(s => (s.copy(waiting = s.waiting.filterNot(_ eq w)), s.waiting.exists(_ eq w)))
      .flatMap { queued =>
        if queued then IO.unit
        else
          w.grant.get.flatMap {
            case Grant.Reuse(e)         => unlend(p, e, idle = true).flatMap(_.fold(IO.unit)(drop(p, _, Reason.Closed)))
            case Grant.Build(displaced) => displaced.fold(IO.unit)(discard(p, _, Reason.Displaced)).guarantee(release(p, w.key))
            case Grant.Shut()           => IO.unit
          }
      }

  // An idle entry a lease reached for: lent when unexpired, within its lifetime and healthy, else destroyed and the
  // lease tried again.
  private def vet[K, E <: Throwable, A <: AnyRef](
    p: Keyed[K, E, A],
    key: K,
    e: Entry[K, A],
    now: FiniteDuration,
    poll: Poll[IO],
    deadline: Option[FiniteDuration]
  ): IO[(Entry[K, A], Boolean)] =
    val ended = ending(p.config, e, now)
    val verdict: IO[Option[Reason]] =
      if ended.nonEmpty then IO.pure(ended)
      else poll(p.hooks.healthy(e.value, Age(now - e.idleSince, now - e.born)).absolve).map(ok => if ok then None else Some(Reason.Unhealthy))
    // A check that raises or is cancelled destroys the entry: nothing vouched for it, and a probe cut off part-way can
    // leave a connection mid-exchange.
    verdict
      .guaranteeCase {
        case Outcome.Succeeded(_) => IO.unit
        case _                    => drop(p, e, Reason.Unhealthy)
      }
      .flatMap {
        case None         => IO.pure((e, false))
        case Some(reason) => drop(p, e, reason) *> obtain(p, key, poll, deadline)
      }
  end vet

  // An entry built for a lease, the displaced entry discarded first; a build that fails or is cancelled gives its
  // place back.
  private def build[K, E <: Throwable, A <: AnyRef](
    p: Keyed[K, E, A],
    key: K,
    displaced: Option[Entry[K, A]],
    now: FiniteDuration,
    poll: Poll[IO]
  ): IO[(Entry[K, A], Boolean)] =
    // `discard` raises only where the failure reporter itself throws; the lease's place goes back then too.
    displaced.fold(IO.unit)(discard(p, _, Reason.Displaced)).onError(_ => release(p, key)) *>
      poll(p.create(key).absolve.allocatedCase)
        .guaranteeCase {
          case Outcome.Succeeded(_) => IO.unit
          case _                    => release(p, key)
        }
        .flatMap((a, rel) => retirement(p.config, now).map(r => (Entry(key, a, rel, now, now, r), true)))

  // A lent place of `key` given back with no entry in it - a build that failed, an entry destroyed - and waiting
  // leases served from the room it leaves.
  // Uncancelable whatever its caller: a waiter that has left the queue awaits the grant this step hands out.
  private def release[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A], key: K): IO[Unit] =
    IO.uncancelable(_ =>
      p.state
        .modify { s =>
          val sl = s.slots.getOrElse(key, Slot[K, A](Nil, 1, 1))
          val left = sl.copy(count = sl.count - 1, lent = sl.lent - 1)
          val s2 = s.copy(slots = if left.count == 0 then s.slots - key else s.slots.updated(key, left), total = s.total - 1)
          dispatch(p, s2)
        }
        .flatMap(handOut)
    )

  // A lent entry back to its key's idle list, and waiting leases served from it; where the pool has closed, the entry
  // handed back for the caller to destroy. `idle` keeps the time it went idle, for a grant its waiter left unused.
  private def unlend[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A], e: Entry[K, A], idle: Boolean): IO[Option[Entry[K, A]]] =
    IO.uncancelable(_ =>
      IO.monotonic.flatMap { now =>
        p.state
          .modify { s =>
            if s.closed then (s, (Some(e), Nil))
            else
              val sl = s.slots.getOrElse(e.key, Slot[K, A](Nil, 1, 1))
              val back = if idle then e else e.copy(idleSince = now)
              val s2 = s.copy(slots = s.slots.updated(e.key, sl.copy(idle = back :: sl.idle, lent = sl.lent - 1)))
              val (s3, grants) = dispatch(p, s2)
              (s3, (None, grants))
          }
          .flatMap((gone, grants) => handOut(grants).as(gone))
      }
    )

  // An entry whose end its caller asked for - its own lease's release, a reset that refused it - destroyed and its
  // place given back, the finaliser's defect raised to that caller.
  private def end[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A], e: Entry[K, A], reason: Reason): IO[Unit] =
    destroy(p, e, reason).guarantee(release(p, e.key))

  // An entry a lease discards on its way to another, destroyed with its place given back. No caller asked for its
  // end, so its finaliser's defect goes to the current execution context's failure reporter, where cats-effect sends
  // a finaliser's defect no fibre receives, and the lease goes on.
  private def drop[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A], e: Entry[K, A], reason: Reason): IO[Unit] =
    discard(p, e, reason).guarantee(release(p, e.key))

  // As `drop`, for an entry whose place has already moved to the lease that displaced it.
  private def discard[K, E <: Throwable, A <: AnyRef](p: Keyed[K, E, A], e: Entry[K, A], reason: Reason): IO[Unit] =
    destroy(p, e, reason).handleErrorWith(t => IO.executionContext.flatMap(ec => IO(ec.reportFailure(t))))

  // An entry comes back: destroyed when the pool closed, it was invalidated, or it has lived out its lifetime; otherwise
  // reset, and kept only when the reset says so - all before any waiting lease can receive it.
  private def giveBack[K, E <: Throwable, A <: AnyRef](
    p: Keyed[K, E, A],
    e: Entry[K, A],
    @scala.annotation.unused ec: Resource.ExitCase): IO[Unit] =
    val decide: IO[Option[Reason]] =
      IO.monotonic.flatMap { now =>
        p.state.modify[Option[Reason]] { s =>
          val invalid = s.invalidated.exists(_ eq e.value)
          val cleared = s.invalidated.filterNot(_ eq e.value)
          if s.closed then (s.copy(invalidated = cleared), Some(Reason.Closed))
          else if invalid then (s.copy(invalidated = cleared), Some(Reason.Invalidated))
          else if e.retires.exists(now >= _) then (s.copy(invalidated = cleared), Some(Reason.Retired))
          else (s.copy(invalidated = cleared), None)
        }
      }
    decide.flatMap {
      case Some(reason) => end(p, e, reason)
      case None         =>
        p.hooks.reset(e.value).absolve.attempt.flatMap {
          case Right(true) => unlend(p, e, idle = false).flatMap(_.fold(p.config.observer(e.key, Event.Returned))(end(p, _, Reason.Closed)))
          case Right(false) => end(p, e, Reason.Unreset)
          case Left(defect) => end(p, e, Reason.Unreset) *> IO.raiseError(defect)
        }
    }
  end giveBack
end Pool
