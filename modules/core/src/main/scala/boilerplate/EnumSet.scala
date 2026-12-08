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
import scala.annotation.tailrec
import scala.annotation.targetName
import scala.annotation.unused
import scala.compiletime.constValue
import scala.compiletime.error
import scala.compiletime.summonAll
import scala.deriving.Mirror

/** A set of an enum's cases, held as one bit a case over the cases' ordinals: built, tested,
  * compared and combined with no allocation, and mapped to and from a C bit mask through a
  * [[EnumSet$.Mask Mask]]: `set.mask`, and `EnumSet[E](mask)`. Takes an enum of at most 64 cases
  * with no parameters, which derives [[EnumSet$.Cases Cases]]:
  *
  * {{{
  * enum Weekday derives CanEqual, EnumSet.Cases:
  *   case Monday, Tuesday, Wednesday, Thursday, Friday, Saturday, Sunday
  *
  * val weekend = EnumSet(Weekday.Saturday, Weekday.Sunday)
  * }}}
  *
  * Two sets of one enum compare by value with `==`. A set is its bits at run time, so its
  * `toString` is a number: `toList` gives its cases.
  */
opaque type EnumSet[E] = Long

object EnumSet:
  /** The set of no cases. */
  // `Cases` is the proof that E has at most 64 cases, so every way to build a set takes it, this one included.
  def empty[E](using @unused proof: Cases[E]): EnumSet[E] = 0L

  /** The set of `cases`; a collection's cases are `EnumSet(cases*)`. */
  // `Cases` is the proof that E has at most 64 cases, so no ordinal shifts past the set's bits.
  def apply[E <: scala.reflect.Enum](cases: E*)(using @unused proof: Cases[E]): EnumSet[E] =
    cases.foldLeft(0L)((bits, e) => bits | bit(e))

  /** The set of every case of `E`. */
  def all[E](using c: Cases[E]): EnumSet[E] = c.every

  /** The cases whose C bits are all set in `mask`, a C bit mask; bits no case names are left out. */
  def apply[E](mask: Long)(using m: Mask[E]): EnumSet[E] =
    if m.identity then mask & m.every
    else
      @tailrec def go(i: Int, bits: Long): Long =
        if i == m.bits.length then bits
        else go(i + 1, if (mask & m.bits(i)) == m.bits(i) then bits | (1L << i) else bits)
      go(0, 0L)

  given equality: [E] => CanEqual[EnumSet[E], EnumSet[E]] = CanEqual.derived

  extension [E <: scala.reflect.Enum](s: EnumSet[E])
    /** Whether `e` is in the set. */
    def contains(e: E): Boolean = (s & bit(e)) != 0L

    /** The set with `e`. */
    @targetName("plus") def +(e: E): EnumSet[E] = s | bit(e)

    /** The set without `e`. */
    @targetName("minus") def -(e: E): EnumSet[E] = s & ~bit(e)

  extension [E](s: EnumSet[E])
    /** The cases in either set. */
    @targetName("union") def |(that: EnumSet[E]): EnumSet[E] = s | that

    /** The cases in both sets. */
    @targetName("intersect") def &(that: EnumSet[E]): EnumSet[E] = s & that

    /** The cases in this set and not in `that`. */
    @targetName("diff") def &~(that: EnumSet[E]): EnumSet[E] = s & ~that

    /** Whether every case in this set is in `that`. */
    def subsetOf(that: EnumSet[E]): Boolean = (s & ~that) == 0L

    def isEmpty: Boolean = s == 0L

    def nonEmpty: Boolean = s != 0L

    /** The number of cases in the set. */
    def size: Int = java.lang.Long.bitCount(s)

    /** The set as a C bit mask: the bits of each case in it. */
    def mask(using m: Mask[E]): Long =
      if m.identity then s
      else
        @tailrec def go(rest: Long, out: Long): Long =
          if rest == 0L then out else go(rest & (rest - 1), out | m.bits(java.lang.Long.numberOfTrailingZeros(rest)))
        go(s, 0L)

    /** Runs `f` on each case in the set, in ordinal order. */
    def foreach(f: E => Unit)(using c: Cases[E]): Unit =
      @tailrec def go(rest: Long): Unit =
        if rest != 0L then
          f(c.at(java.lang.Long.numberOfTrailingZeros(rest)))
          go(rest & (rest - 1))
      go(s)

    /** The cases in the set, in ordinal order. */
    def toList(using c: Cases[E]): List[E] =
      @tailrec def go(rest: Long, out: List[E]): List[E] =
        if rest == 0L then out
        else
          val i = 63 - java.lang.Long.numberOfLeadingZeros(rest)
          go(rest & ~(1L << i), c.at(i) :: out)
      go(s, Nil)
  end extension

  /** The cases of `E` in ordinal order, at most 64: derived by `derives EnumSet.Cases` on an enum
    * whose cases take no parameters.
    */
  final class Cases[E] @publicInBinary private (private val values: Array[AnyRef]):
    private[EnumSet] def at(i: Int): E = values(i).asInstanceOf[E] // scalafix:ok DisableSyntax.asInstanceOf
    private[EnumSet] def every: Long = if values.length == 64 then -1L else (1L << values.length) - 1

  object Cases:
    /** The cases of `E`, an enum of at most 64 cases that take no parameters. */
    inline def derived[E](using m: Mirror.SumOf[E]): Cases[E] =
      inline if constValue[Tuple.Size[m.MirroredElemTypes]] > 64 then error("An EnumSet takes an enum of at most 64 cases")
      else new Cases(summonAll[Tuple.Map[m.MirroredElemTypes, ValueOf]].toArray.map(_.asInstanceOf[ValueOf[AnyRef]].value)) // scalafix:ok DisableSyntax.asInstanceOf

  /** The C bit or bits that stand for each case of `E` in a mask, made with [[Mask$.apply apply]]. */
  final class Mask[E] private (private[EnumSet] val bits: Array[Long], private[EnumSet] val every: Long):
    // Where each case's bit is the bit of its ordinal, a set is its own mask.
    private[EnumSet] val identity: Boolean = bits.indices.forall(i => bits(i) == 1L << i)

  object Mask:
    /** Each case's C bits, given by `bitsOf`: the readiness flags of a poll, a file's open flags.
      * Requires each case at least one bit, and no two cases a bit in common.
      */
    def apply[E](bitsOf: E => Long)(using c: Cases[E]): Mask[E] =
      val bits = Array.tabulate(java.lang.Long.bitCount(c.every))(i => bitsOf(c.at(i)))
      Check(bits.forall(_ != 0L), "each case needs a bit")
      Check(bits.indices.forall(i => bits.indices.forall(j => i == j || (bits(i) & bits(j)) == 0L)), "two cases share a bit")
      new Mask(bits, c.every)

  private def bit[E <: scala.reflect.Enum](e: E): Long = 1L << e.ordinal
end EnumSet
