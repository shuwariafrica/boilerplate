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

import scala.concurrent.duration.*

import cats.effect.IO
import cats.effect.kernel.Ref
import cats.effect.kernel.Resource
import cats.effect.std.Random
import cats.effect.testkit.TestControl
import cats.syntax.all.*
import munit.CatsEffectSuite

import boilerplate.effect.Pool.*

final case class Peer(host: String) derives CanEqual

final class Link(val target: Peer, val id: Int)

// The keyed pool: bounds a key and across keys, displacement, the health check's age, sweep, and a randomised
// workload whose invariants are checked at every event. Every row runs under TestControl.
class KeyedPoolSuite extends CatsEffectSuite:
  private val a = Peer("a")
  private val b = Peer("b")
  private val c = Peer("c")

  // A connect that counts what it built and destroyed per target.
  final private class Net(built: Ref[IO, Map[Peer, Int]], gone: Ref[IO, Map[Peer, Int]], ids: Ref[IO, Int]):
    def connect(t: Peer): EffResource[ConnError, Link] =
      Resource.make(ids.updateAndGet(_ + 1).flatMap(i => built.update(m => m.updated(t, m.getOrElse(t, 0) + 1)).as(new Link(t, i))))(l =>
        gone.update(m => m.updated(l.target, m.getOrElse(l.target, 0) + 1))
      )
    def counts: IO[(Map[Peer, Int], Map[Peer, Int])] = built.get.product(gone.get)

  private object Net:
    def make: IO[Net] = (IO.ref(Map.empty[Peer, Int]), IO.ref(Map.empty[Peer, Int]), IO.ref(0)).mapN(new Net(_, _, _))

  private def run[A](io: IO[A]): IO[A] = TestControl.executeEmbed(io)

  test("a key's bound: leases of two targets each reach the bound; one more of a target is Exhausted"):
    run {
      for
        n <- Net.make
        r <- Pool
               .keyed(n.connect, Config(2).withTotal(10))
               .use { p =>
                 (p.lease(a), p.lease(a), p.lease(b), p.lease(b)).tupled.use { _ =>
                   p.lease(a)
                     .use(_ => IO.unit)
                     .absolve
                     .attempt
                     .flatMap(e => Pool.stats(p, a).absolve.map(s => (e.left.map(_.getClass.getSimpleName), s)))
                 }.absolve
               }
               .absolve
      yield assertEquals(r, (Left("Exhausted"), Stats(2, 0, 2, 0)))
    }

  test("the total bound: a lease of another target waits for room, and gets it when an entry is returned"):
    run {
      for
        n <- Net.make
        log <- IO.ref(List.empty[String])
        _ <- Pool
               .keyed(n.connect, Config(2).withTotal(3).withExhaustion(Exhaustion.Wait(1.minute, Int.MaxValue)))
               .use { p =>
                 val holdA = p.lease(a).use(_ => IO.sleep(5.seconds) *> log.update("a released" :: _)).absolve
                 val holdAB = (p.lease(a), p.lease(b)).tupled.use(_ => IO.sleep(10.seconds)).absolve
                 val waitB = IO.sleep(1.second) *> p
                   .lease(b)
                   .use(_ => IO.monotonic.flatMap(t => log.update(s"b leased at ${t.toSeconds}" :: _)))
                   .absolve
                 (holdA, holdAB, waitB).parTupled.void
               }
               .absolve
        seen <- log.get
        counts <- n.counts
      yield
        assertEquals(seen.reverse, List("a released", "b leased at 5"))
        assertEquals(counts._1, Map(a -> 2, b -> 2))
    }

  test("at the total bound a lease of another target displaces the longest-idle entry, with no wait"):
    run {
      for
        n <- Net.make
        events <- IO.ref(List.empty[Event])
        r <- Pool
               .keyed(n.connect, Config(2).withTotal(2).withObserver(e => events.update(e :: _)))
               .use { p =>
                 (p.lease(a), p.lease(a)).tupled.use(_ => IO.unit).absolve *> IO.sleep(1.second) *>
                   p.lease(b)
                     .use(l => IO.pure(l.target))
                     .absolve
                     .product(Pool.stats(p, a).absolve)
                     .product(Pool.stats(p).absolve)
                     .product(n.counts.map(_._2))
               }
               .absolve
        es <- events.get
      yield
        assertEquals(r, (((b, Stats(2, 1, 0, 0)), Stats(2, 2, 0, 0)), Map(a -> 1)))
        assertEquals(es.count(_ == Event.Destroyed(Reason.Displaced)), 1)
    }

  test("the health check sees how long the entry sat idle and how long it has lived"):
    run {
      for
        n <- Net.make
        seen <- IO.ref(List.empty[Age])
        hooks = Hooks.healthy[Link]((_, age) => seen.update(age :: _).as(true))
        _ <- Pool
               .keyed(n.connect, Config(1), hooks)
               .use { p =>
                 p.lease(a).use(_ => IO.sleep(3.seconds)).absolve *> IO.sleep(7.seconds) *>
                   p.lease(a).use(_ => IO.sleep(2.seconds)).absolve *> IO.sleep(30.seconds) *> p.lease(a).use(_ => IO.unit).absolve
               }
               .absolve
        ages <- seen.get
      yield assertEquals(ages.reverse, List(Age(7.seconds, 10.seconds), Age(30.seconds, 42.seconds)))
    }

  test("a check that probes only an entry idle 30 seconds or more, as a hook"):
    run {
      for
        n <- Net.make
        probes <- IO.ref(0)
        hooks = Hooks.healthy[Link]((_, age) => if age.idle < 30.seconds then Eff.succeed(true) else probes.update(_ + 1).as(true))
        _ <- Pool
               .keyed(n.connect, Config(1), hooks)
               .use { p =>
                 val use = p.lease(a).use(_ => IO.unit).absolve
                 use *> IO.sleep(10.seconds) *> use *> IO.sleep(45.seconds) *> use *> IO.sleep(1.second) *> use
               }
               .absolve
        k <- probes.get
      yield assertEquals(k, 1)
    }

  test("an entry the check refuses is destroyed and replaced; one whose check raises is destroyed, not lost"):
    run {
      for
        n <- Net.make
        mode <- IO.ref(0)
        hooks = Hooks.healthy[Link](_ =>
                  mode.get.flatMap(m => if m == 2 then IO.raiseError(new IllegalStateException("probe broke")) else IO.pure(m == 0))
                )
        r <-
          Pool
            .keyed(n.connect, Config(1), hooks)
            .use { p =>
              p.lease(a).use(_ => IO.unit).absolve *> mode.set(1) *> p.lease(a).use(l => IO.pure(l.id)).absolve.flatTap(_ => mode.set(2)) *>
                p.lease(a).use(_ => IO.unit).absolve.attempt.map(_.isLeft)
            }
            .absolve
        counts <- n.counts
      yield
        assert(r)
        assertEquals(counts._1(a), counts._2(a))
    }

  test("sweep destroys every idle entry past the idle timeout, across targets, and forgets empty targets"):
    run {
      for
        n <- Net.make
        r <- Pool
               .keyed(n.connect, Config(2).withTotal(6).withIdleTimeout(1.minute))
               .use { p =>
                 List(a, b, c).traverse_(t => p.lease(t).use(_ => IO.unit).absolve) *> IO.sleep(30.seconds) *>
                   p.lease(c).use(_ => IO.unit).absolve *> IO.sleep(45.seconds) *> Pool.sweep(p).absolve *>
                   (Pool.stats(p).absolve, p.state.get.map(_.slots.keySet), n.counts.map(_._2)).tupled
               }
               .absolve
      yield assertEquals(r, (Stats(6, 1, 0, 0), Set(c), Map(a -> 1, b -> 1)))
    }

  test("a waiter is served when the entry it waited on is destroyed instead of returned"):
    run {
      for
        n <- Net.make
        r <- Pool
               .keyed(n.connect, Config(1).withExhaustion(Exhaustion.Wait(1.minute, Int.MaxValue)))
               .use { p =>
                 val first = p.lease(a).use(l => IO.sleep(2.seconds) *> p.invalidate(l).absolve).absolve
                 val second = IO.sleep(1.second) *> p.lease(a).use(l => IO.monotonic.map(t => (l.id, t.toSeconds))).absolve
                 (first, second).parTupled.map(_._2)
               }
               .absolve
      yield assertEquals(r, (2, 2L))
    }

  test("a waiter of a full target cancelled while it waits leaves the pool as it was"):
    run {
      for
        n <- Net.make
        r <- Pool
               .keyed(n.connect, Config(1).withTotal(4).withExhaustion(Exhaustion.Wait(1.minute, Int.MaxValue)))
               .use { p =>
                 p.lease(a)
                   .use { _ =>
                     p.lease(a).use(_ => IO.unit).absolve.start.flatMap(f => IO.sleep(1.second) *> f.cancel) *> Pool.stats(p).absolve
                   }
                   .absolve
                   .product(Pool.stats(p).absolve)
               }
               .absolve
      yield assertEquals(r, (Stats(4, 0, 1, 0), Stats(4, 1, 0, 0)))
    }

  test("a keyed pool with no total bounds each target alone"):
    run {
      for
        n <- Net.make
        r <- Pool
               .keyed(n.connect, Config(1))
               .use { p =>
                 (p.lease(a), p.lease(b), p.lease(c)).tupled.use(_ => Pool.stats(p).absolve).absolve
               }
               .absolve
      yield assertEquals(r, Stats(Int.MaxValue, 0, 3, 0))
    }

  test("displacement takes the key's longest-idle entry, not the one most recently returned"):
    run {
      for
        n <- Net.make
        r <- Pool
               .keyed(n.connect, Config(2).withTotal(2))
               .use { p =>
                 // Two entries of target a: `old` (leased inside `young`) back at 0 s, `young` back at 10 s, at the head.
                 val build = p.lease(a).use(young => p.lease(a).use(old => IO.pure((young.id, old.id))) <* IO.sleep(10.seconds)).absolve
                 // At the total bound a lease of b displaces a's longest idle, `old`; the next lease of a gets `young`.
                 build.flatMap { (young, _) =>
                   IO.sleep(5.seconds) *> p.lease(b).use(_ => IO.unit).absolve *> p.lease(a).use(l => IO.pure(l.id == young)).absolve
                 }
               }
               .absolve
      yield assert(r)
    }

  test("a constructor for keyed pools overloading apply would leave a hook's lambda untyped"):
    val errors = scala.compiletime.testing.typeCheckErrors("""
      object P:
        def apply[E <: Throwable, A <: AnyRef](create: boilerplate.effect.EffResource[E, A], hooks: boilerplate.effect.Pool.Hooks[A]): Int = 0
        def apply[K, E <: Throwable, A <: AnyRef](create: K => boilerplate.effect.EffResource[E, A], hooks: boilerplate.effect.Pool.Hooks[A]): Int = 1
      def f(r: boilerplate.effect.EffResource[boilerplate.effect.ConnError, boilerplate.effect.Conn]) =
        P(r, boilerplate.effect.Pool.Hooks.healthy(c => boilerplate.effect.Eff.succeed(c.id != 1)))
    """)
    assert(errors.exists(_.message.contains("not a member of Any")), errors.map(_.message).mkString("; "))

  test("a pool with no key is declared as 0.16.0 declared it, Pool[E, A]"):
    assert(
      scala.compiletime.testing.typeChecks("val p: boilerplate.effect.Pool[boilerplate.effect.ConnError, boilerplate.effect.Conn] = ???")
    )

  test("the type inferred for a pool with no key is reported as Pool[E, A]"):
    // The type a lease's scope infers, as an error reports it to the program that never wrote it.
    val inferred = scala.compiletime.testing.typeCheckErrors("""
      def f(c: boilerplate.effect.EffResource[boilerplate.effect.ConnError, boilerplate.effect.Conn]) =
        boilerplate.effect.Pool(c, boilerplate.effect.Pool.Config(1)).use(p => { val x: Int = p; boilerplate.effect.Eff.succeed(x) })
    """)
    assert(
      // The compiler wraps a long message across lines.
      inferred.exists(
        _.message.replaceAll("\\s+", " ").contains("(p : boilerplate.effect.Pool[boilerplate.effect.ConnError, boilerplate.effect.Conn] )")
      ),
      inferred.map(_.message).mkString("; ")
    )

  test("a pool with no key is a keyed pool at Unit, which an operation over keyed pools takes"):
    assert(scala.compiletime.testing.typeChecks("""
      def g[K, E <: Throwable, A <: AnyRef](p: boilerplate.effect.Pool.Keyed[K, E, A]) = boilerplate.effect.Pool.stats(p)
      def f(p: boilerplate.effect.Pool[boilerplate.effect.ConnError, boilerplate.effect.Conn]) = g(p)
    """))

  test("a pool with no key refuses a key"):
    val keyGiven = scala.compiletime.testing.typeCheckErrors(
      "def f(p: boilerplate.effect.Pool[boilerplate.effect.ConnError, boilerplate.effect.Conn]) = p.lease(())"
    )
    assert(keyGiven.exists(_.message.contains("method lease in object Pool does not take more parameters")),
           keyGiven.map(_.message).mkString("; ")
    )

  test("a keyed pool's lease used with no key is refused naming the key it takes"):
    val keyMissing = scala.compiletime.testing.typeCheckErrors(
      "def f(p: boilerplate.effect.Pool.Keyed[boilerplate.effect.Peer, boilerplate.effect.ConnError, boilerplate.effect.Link]) = p.lease.use(l => boilerplate.effect.Eff.succeed(l.id))"
    )
    assert(keyMissing.exists(_.message.contains("value use is not a member of boilerplate.effect.Peer =>")),
           keyMissing.map(_.message).mkString("; ")
    )

  test("a pool with no key holds the smaller of its capacity and total, and its stats report that bound"):
    run {
      for
        n <- Net.make
        wide <- Pool(n.connect(a), Config(4).withTotal(10)).use { p =>
                  (p.lease, p.lease, p.lease, p.lease).tupled
                    .use(_ => (p.lease.use(_ => IO.unit).absolve.attempt, Pool.stats(p).absolve).tupled)
                    .absolve
                }.absolve
        narrow <- Pool(n.connect(a), Config(4).withTotal(2)).use { p =>
                    (p.lease, p.lease).tupled.use(_ => (p.lease.use(_ => IO.unit).absolve.attempt, Pool.stats(p).absolve).tupled).absolve
                  }.absolve
      yield
        assertEquals((wide._1.left.map(_.getMessage), wide._2), (Left("pool of 4 exhausted"), Stats(4, 0, 4, 0)))
        assertEquals((narrow._1.left.map(_.getMessage), narrow._2), (Left("pool of 2 exhausted"), Stats(2, 0, 2, 0)))
    }

  // A randomised workload over three targets: leases of random targets and lengths, some cancelled, some timing
  // out, some invalidating, checked at every event the observer reports.
  test("a randomised workload keeps both bounds at every event, and every entry built is destroyed by close (20 seeds)"):
    run {
      (1 to 20).toList
        .traverse { seed =>
          for
            n <- Net.make
            rnd <- Random.scalaUtilRandomSeedInt[IO](seed)
            broke <- IO.ref(List.empty[String])
            poolRef <- IO.ref(Option.empty[Pool.Keyed[Peer, ConnError, Link]])
            check = poolRef.get.flatMap(_.fold(IO.unit) { p =>
                      p.state.get.flatMap { s =>
                        val perKey = s.slots.values.forall(_.count <= 2)
                        val total = s.total <= 4 && s.total == s.slots.values.map(_.count).sum
                        val lent = s.slots.values.forall(sl => sl.lent >= 0 && sl.idle.length + sl.lent <= sl.count)
                        if perKey && total && lent then IO.unit else broke.update(("seed " + seed.toString + ": " + s.toString) :: _)
                      }
                    })
            cfg = Config(2).withTotal(4).withExhaustion(Exhaustion.Wait(3.seconds, Int.MaxValue)).withObserver(_ => check)
            _ <- Pool
                   .keyed(n.connect, cfg)
                   .use { p =>
                     poolRef.set(Some(p)) *> (1 to 60).toList.parTraverse_ { i =>
                       for
                         t <- rnd.elementOf(List(a, b, c))
                         d <- rnd.betweenInt(0, 2000)
                         k <- rnd.betweenInt(0, 10)
                         job = p.lease(t)
                                 .use(l => IO.sleep(d.millis) *> (if k == 0 then p.invalidate(l).absolve else IO.unit))
                                 .absolve
                                 .attempt
                                 .void
                         _ <- IO.sleep((i * 37 % 1000).millis) *> (if k == 1 then job.timeout(500.millis).attempt.void else job)
                       yield ()
                     }
                   }
                   .absolve
            bad <- broke.get
            counts <- n.counts
          yield bad.isEmpty && counts._1 == counts._2
        }
        .map(results => assertEquals(results.count(identity), 20))
    }
end KeyedPoolSuite
