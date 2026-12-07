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

import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicLong
import java.util.concurrent.atomic.AtomicLongArray

import scala.annotation.internal.unshared
import scala.annotation.tailrec
import scala.concurrent.duration.*
import scala.scalanative.runtime.Intrinsics
import scala.scalanative.runtime.fromRawPtr
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import boilerplate.Callbacks.Shared
import boilerplate.Callbacks.Token
import boilerplate.nullable.*

final class Probe(@volatile var id: Long) // scalafix:ok DisableSyntax.var

object Hammered:
  val registry: Callbacks.Shared[Probe] = Callbacks.Shared[Probe]()

  // Each probe's id is its own token's value, so a callback can tell its own object from another's.
  val callback: CFuncPtr1[CVoidPtr, CInt] = CFuncPtr1.fromScalaFunction { (data: CVoidPtr) =>
    val t = Token.of(data)
    registry.fold(t)(0)(p => if p.id == t.toPtr.toLong then 1 else -1)
  }

// A confined registry an object holds, its confinement stated on the val as -Ycheck-reentrant requires.
object Looped:
  @unshared val registry: Callbacks.Confined[Probe] = Callbacks.Confined[Probe]()

@extern object Hammer:
  @blocking
  @name("boilerplate_test_hammer")
  def run(callback: CFuncPtr1[CVoidPtr, CInt], tokens: Ptr[CVoidPtr], n: CInt, threads: CInt, iterations: CInt, out: Ptr[Long]): Unit =
    extern

class CallbacksSuite extends munit.FunSuite:

  // Each callback from a thread the runtime did not start passes Scala Native's entry guard, which
  // takes the collector's process-wide thread-list lock (0.5.13, gc/immix/MutatorThread.c:36-46). On
  // Windows that lock is a kernel mutex, so eight contending threads serialise through the kernel at
  // microseconds a callback and the churn race below runs for minutes.
  override val munitTimeout: Duration = 10.minutes

  // Runs `threads` foreign threads of `iterations` callbacks each over the first `n` of `tokens`;
  // returns found, absent and wrong, and the wall time in nanoseconds per callback per thread.
  private def hammer(tokens: Ptr[CVoidPtr], n: Int, threads: Int, iterations: Int): (Long, Long, Long, Long) =
    val out = stackalloc[Long](3.toUSize)
    val start = System.nanoTime()
    Hammer.run(Hammered.callback, tokens, n, threads, iterations, out)
    val elapsed = System.nanoTime() - start
    (out(0), out(1), out(2), elapsed / iterations)
  test("a confined registry finds what it stored, and a token is released once"):
    val r = Callbacks.Confined[Probe]()
    val a = r.store(Probe(1))
    val b = r.store(Probe(2))
    assertEquals(r.fold(a)(-1L)(_.id), 1L)
    assertEquals(r.fold(b)(-1L)(_.id), 2L)
    assert(r.release(a))
    assert(!r.release(a))

  test("a released token finds nothing, even once its slot holds another object"):
    val r = Callbacks.Confined[Probe]()
    val a = r.store(Probe(1))
    val _ = r.release(a)
    assertEquals(r.fold(a)(-1L)(_.id), -1L)
    val c = r.store(Probe(3))
    assertEquals(r.fold(a)(-1L)(_.id), -1L)
    assertEquals(r.fold(c)(-1L)(_.id), 3L)

  test("a NULL user data and another registry's token find nothing"):
    val r = Callbacks.Confined[Probe]()
    val _ = r.store(Probe(1))
    assertEquals(r.fold(Token.of(null))(-1L)(_.id), -1L) // scalafix:ok DisableSyntax.null
    val other = Callbacks.Confined[Probe]()
    assertEquals(r.fold(other.store(Probe(9)))(-1L)(_.id), -1L)
    val shared = Callbacks.Shared[Probe]()
    val _ = shared.store(Probe(1))
    assertEquals(shared.fold(Token.of(null))(-1L)(_.id), -1L) // scalafix:ok DisableSyntax.null
    assertEquals(shared.fold(other.store(Probe(9)))(-1L)(_.id), -1L)

  test("a token survives the round trip through C's void*"):
    val r = Looped.registry
    val t = r.store(Probe(5))
    assertEquals(r.fold(Token.of(t.toPtr))(-1L)(_.id), 5L)
    assert(r.release(t))

  test("a confined registry grows past its first size and keeps every entry"):
    val r = Callbacks.Confined[Probe]()
    val tokens = (0 until 10000).map(i => r.store(Probe(100L + i)))
    assert(tokens.zipWithIndex.forall((t, i) => r.fold(t)(-1L)(_.id) == 100L + i))
    assert(tokens.forall(r.release))

  test("a million store, look-up and release cycles on one confined registry"):
    val r = Callbacks.Confined[Probe]()
    val p = Probe(7)
    val failures = (0 until 1000000).count { _ =>
      val t = r.store(p)
      r.fold(t)(-1L)(_.id) != 7L || !r.release(t)
    }
    assertEquals(failures, 0)

  test("a shared registry: released, reused and live tokens under release-and-refill"):
    val r = Callbacks.Shared[Probe]()
    val a = r.store(Probe(1))
    assert(r.release(a))
    assert(!r.release(a))
    val b = r.store(Probe(2))
    assertEquals(r.fold(a)(-1L)(_.id), -1L)
    assertEquals(r.fold(b)(-1L)(_.id), 2L)
    val many = (0 until 1000).map(i => r.store(Probe(10L + i)))
    assert(many.zipWithIndex.forall((t, i) => r.fold(t)(-1L)(_.id) == 10L + i))

  test("foreign threads find every live token, alone and eight at once"):
    val n = 32
    val tokens = stackalloc[CVoidPtr](n.toUSize)
    val stored = (0 until n).map { i =>
      val p = Probe(-1)
      val t = Hammered.registry.store(p)
      p.id = t.toPtr.toLong
      tokens(i) = t.toPtr
      t
    }
    val (found1, absent1, wrong1, one) = hammer(tokens, n, 1, 200000)
    val (found8, absent8, wrong8, eight) = hammer(tokens, n, 8, 200000)
    stored.foreach(t => assert(Hammered.registry.release(t)))
    // Read in CI's log: the entry guard's cost on each platform, alone and contended.
    println(s"CallbacksSuite: ${one.toString} ns a callback on one foreign thread, ${eight.toString} ns a callback a thread on eight")
    assertEquals((found1, absent1, wrong1), (200000L, 0L, 0L))
    assertEquals((found8, absent8, wrong8), (1600000L, 0L, 0L))

  test("foreign threads look up a shared registry while another thread releases and refills it"):
    val n = 64
    val tokens = stackalloc[CVoidPtr](n.toUSize)
    val ids = (0 until n).map { i =>
      val p = Probe(-1)
      val t = Hammered.registry.store(p)
      p.id = t.toPtr.toLong
      tokens(i) = t.toPtr
      t
    }
    // Tokens 0..31 stay live; 32..63 are released and their slots refilled at once, round and round, while
    // the foreign threads run - so a stale token races a new occupant of its own slot.
    val done = new AtomicBoolean(false)
    val cycles = new AtomicLong(0)
    val churn = new Thread(() =>
      val live = Array.from(ids.drop(32))
      Iterator.from(0).takeWhile(_ => !done.get()).foreach { round =>
        val k = round % 32
        val _ = Hammered.registry.release(live(k))
        live(k) = Hammered.registry.store(Probe(Long.MinValue))
        val _ = cycles.incrementAndGet()
      }
    )
    churn.start()
    val (found, absent, wrong, each) = hammer(tokens, n, 8, 2000000)
    done.set(true)
    churn.join()
    println(s"CallbacksSuite: ${each.toString} ns a callback a thread on eight under churn, ${cycles.get().toString} cycles")
    assertEquals(wrong, 0L, "a look-up found another object than the one its token was stored for")
    assertEquals(found + absent, 16000000L)
    assert(found > 0L && absent > 0L, s"found ${found.toString}, absent ${absent.toString}")
    assert(cycles.get() > 1000L, s"only ${cycles.get().toString} release-and-refill cycles ran")

  // A token's layout is Token's documented one: the slot index in the low 24 bits, the generation above.
  private def tokenOf(value: Long): Token = Token.of(fromRawPtr[Byte](Intrinsics.castLongToRawPtr(value)))
  private def indexOf(t: Token): Int = (t.toPtr.toLong & 0xffffffL).toInt
  private def generationOf(t: Token): Long = t.toPtr.toLong >>> 24
  private def found(x: AnyRef | Null): Boolean = x.fold(false)(_ => true)
  private def slotsHeld(r: Shared[?]): Int = r.directory.map(_.length()).sum

  // A probe whose id is its own token's value.
  private def stored(r: Shared[Probe]): Token =
    val p = Probe(-1)
    val t = r.store(p)
    p.id = t.toPtr.toLong
    t

  test("every index a shared registry issues names the slot after the last one's: Capacity of them in 4,159 chunks"):
    import Shared.{after, chunkOf, offsetOf, sizeOf}
    // The last index issued, how many, and the first index that does not follow its predecessor's slot.
    @tailrec def walk(i: Int, count: Int): (Int, Int, Option[Int]) =
      val j = after(i)
      if j >= (1 << 24) then (i, count, None)
      else
        val (k0, o0, k, o) = (chunkOf(i), offsetOf(i), chunkOf(j), offsetOf(j))
        val follows = if o0 + 1 < sizeOf(k0) then k == k0 && o == o0 + 1 else k == k0 + 1 && o == 0
        if !follows || o >= sizeOf(k) then (i, count, Some(j)) else walk(j, count + 1)
    val (last, count, broken) = walk(0, 1)
    assertEquals((chunkOf(0), offsetOf(0)), (0, 0))
    assertEquals(broken, None)
    assertEquals((count, chunkOf(last) + 1), (Callbacks.Capacity, 4159))

  test("a shared registry holds the most entries it has held, rounded up to 64 slots and past 4,096 to the next 4,092"):
    val held = List(1, 63, 64, 65, 1000, 4097, 65537, 300000).map { h =>
      val r = Shared[Probe]()
      val p = Probe(0)
      (0 until h).foreach(_ => r.store(p))
      slotsHeld(r)
    }
    assertEquals(held, List(64, 64, 64, 128, 1024, 8188, 69568, 302812))

  // 200 stored leave the directory's last chunk a 64-slot one; 4,200 a 4,092-slot one.
  List(200, 4200).foreach { first =>
    test(s"after $first stored, every chunk, its words and every entry stored before later grows are the same objects after"):
      val r = Shared[Probe]()
      val firsts = (0 until first).map(i => r.store(Probe(i.toLong)))
      val before = r.directory
      val entries = before.map(c => Array.tabulate(c.length())(c.get))
      val words = before.map(_.words)
      (0 until 70000).foreach(_ => r.store(Probe(0)))
      val after = r.directory
      assert(after.length > before.length, "the registry did not grow")
      assert(before.indices.forall(k => (before(k) eq after(k)) && (words(k) eq after(k).words)), "a chunk was copied")
      assert(
        before.indices.forall(k => entries(k).indices.forall(o => entries(k)(o).fold(true)(_ eq after(k).get(o)))),
        "an entry was copied"
      )
      assert(firsts.zipWithIndex.forall((t, i) => r.fold(t)(-1L)(_.id) == i.toLong))
  }

  // None stored leaves the last chunk a 64-slot one; 4,200 a 4,092-slot one.
  List(0, 4200).foreach { first =>
    test(s"after $first stored, a directory read before later grows finds a live entry and nothing released since"):
      val r = Shared[Probe]()
      (0 until first).foreach(_ => r.store(Probe(0)))
      val live = r.store(Probe(1))
      val doomed = r.store(Probe(2))
      val before = r.directory
      (0 until 70000).foreach(_ => r.store(Probe(0)))
      assert(r.release(doomed))
      assert(!(before eq r.directory), "the registry did not grow")
      assert(!found(Shared.find(before, doomed)), "the older directory found a released entry")
      assert(Shared.find(before, live).fold(false)(o => r.fold(live)(false)(_ eq o)))
  }

  test("10,000 released then 10,000 stored reuse their slots; the first tokens find nothing, one more store takes a slot of its own"):
    val r = Shared[Probe]()
    val first = (0 until 10000).map(i => r.store(Probe(i.toLong)))
    assert(first.forall(r.release))
    val held = r.directory
    val second = (0 until 10000).map(i => r.store(Probe(10000L + i)))
    assert(r.directory eq held, "a store grew the registry while free slots remained")
    val extra = r.store(Probe(-1))
    assert(first.forall(t => r.fold(t)(true)(_ => false)), "a released token found an object")
    assert(second.zipWithIndex.forall((t, i) => r.fold(t)(-1L)(_.id) == 10000L + i))
    assertEquals((second :+ extra).map(indexOf).distinct.length, 10001)
    assert(!first.exists(r.release))

  test("another shared registry's token finds nothing and releases nothing; each finds its own"):
    val a = Shared[Probe]()
    val b = Shared[Probe]()
    val ta = (0 until 100).map(i => a.store(Probe(i.toLong)))
    val tb = (0 until 100).map(i => b.store(Probe(i.toLong)))
    assertEquals(ta.count(t => b.fold(t)(false)(_ => true)) + tb.count(t => a.fold(t)(false)(_ => true)), 0)
    assertEquals(ta.count(b.release) + tb.count(a.release), 0)
    assert(ta.zipWithIndex.forall((t, i) => a.fold(t)(-1L)(_.id) == i.toLong))
    assert(tb.zipWithIndex.forall((t, i) => b.fold(t)(-1L)(_.id) == i.toLong))

  test("a shared registry's token finds nothing in a confined registry and releases nothing there"):
    val shared = Shared[Probe]()
    val confined = Callbacks.Confined[Probe]()
    val ts = (0 until 100).map(i => shared.store(Probe(i.toLong)))
    val tc = (0 until 100).map(i => confined.store(Probe(i.toLong)))
    assertEquals(ts.count(t => confined.fold(t)(false)(_ => true)), 0)
    assertEquals(ts.count(confined.release), 0)
    assert(tc.zipWithIndex.forall((t, i) => confined.fold(t)(-1L)(_.id) == i.toLong))

  // 8,300 entries fill the first 4,092-slot chunk, so release reaches its own check of an unused position.
  test(
    "with 8,300 stored, tokens naming the last index, one past the last chunk, a slot never issued and an unused position find and release nothing"
  ):
    val r = Shared[Probe]()
    val live = (0 until 8300).map(i => r.store(Probe(i.toLong)))
    assertEquals(r.directory.length, 66)
    val g = generationOf(live(0))
    val forged = List((1 << 24) - 1, 12288, 12283, 8188).map(i => tokenOf((g << 24) | i.toLong))
    assert(forged.forall(t => r.fold(t)(true)(_ => false)), "a forged token found an object")
    assert(!forged.exists(r.release), "a forged token released an object")
    assert(live.zipWithIndex.forall((t, i) => r.fold(t)(-1L)(_.id) == i.toLong))

  test("eight threads look up a shared registry while a ninth grows it: live tokens find their object, released ones nothing"):
    val readers = 8
    // Per reader: live-before found, absent, wrong; live-since found, absent, wrong; released found, absent;
    // directory lengths seen.
    val counts = new AtomicLongArray(readers * 9)
    val rounds = 8
    val grows = (0 until rounds).map { _ =>
      val r = Shared[Probe]()
      val perm = Array.fill(64)(stored(r).toPtr.toLong)
      val fresh = new AtomicLongArray(1024)
      val stale = new AtomicLongArray(1024)
      val done = new AtomicBoolean(false)
      val started = new CountDownLatch(readers)
      val threads = Array.tabulate(readers)(id => new Thread(() => read(r, perm, fresh, stale, done, started, counts, id)))
      threads.foreach(_.start())
      started.await()
      val chunks = r.directory.length
      (0 until 65536).foreach { n =>
        fresh.set(n & 1023, stored(r).toPtr.toLong)
        if (n & 7) == 0 then
          val x = stored(r)
          val _ = r.release(x)
          stale.set((n >>> 3) & 1023, x.toPtr.toLong)
      }
      done.set(true)
      threads.foreach(_.join())
      r.directory.length - chunks
    }.sum
    def sum(k: Int): Long = (0 until readers).map(id => counts.get(id * 9 + k)).sum
    val seen = (0 until readers).map(id => counts.get(id * 9 + 8)).min
    val figures = (0 until 8).map(sum).mkString(", ")
    assertEquals((sum(1), sum(2), sum(4), sum(5), sum(6)), (0L, 0L, 0L, 0L, 0L), s"counts: $figures")
    assert(sum(0) > 0L && sum(3) > 0L && sum(7) > 0L, s"counts: $figures")
    assert(grows >= rounds && seen >= 2L, s"${grows.toString} chunks added; a reader saw ${seen.toString} directory lengths")

  private def read(
    r: Shared[Probe],
    perm: Array[Long],
    fresh: AtomicLongArray,
    stale: AtomicLongArray,
    done: AtomicBoolean,
    started: CountDownLatch,
    counts: AtomicLongArray,
    id: Int
  ): Unit =
    val n = new Array[Long](9)
    def live(t: Long, at: Int): Unit = r.fold(tokenOf(t))(n(at + 1) += 1)(p => if p.id == t then n(at) += 1 else n(at + 2) += 1)
    started.countDown()
    @tailrec def loop(j: Int, lastSeen: Int): Unit =
      if !done.get() then
        live(perm(j & 63), 0)
        val f = fresh.get(j & 1023)
        if f != 0L then live(f, 3)
        val s = stale.get((j * 31) & 1023)
        if s != 0L then r.fold(tokenOf(s))(n(7) += 1)(_ => n(6) += 1)
        val seen = if (j & 255) == 0 then r.directory.length else lastSeen
        if seen != lastSeen then n(8) += 1
        loop(j + 1, seen)
    loop(id * 7919, -1)
    n.indices.foreach(k => counts.addAndGet(id * 9 + k, n(k)))
  end read
end CallbacksSuite
