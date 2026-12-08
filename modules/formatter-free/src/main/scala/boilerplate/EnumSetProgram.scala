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

// The readiness events of a poll, with C bits that are not their ordinals' bits.
enum Readiness derives CanEqual, EnumSet.Cases:
  case Readable, Writable, Disconnect, Prioritized

// What a binding does with EnumSet, linked as a release links it: checkFormatterFree reads the binary for the
// Formatter, which the library Set links on Scala Native. The exit status keeps every result live.
@main def enumSetProgram(): Unit =
  given EnumSet.Mask[Readiness] = EnumSet.Mask:
    case Readiness.Readable    => 0x1
    case Readiness.Writable    => 0x4
    case Readiness.Disconnect  => 0x10
    case Readiness.Prioritized => 0x2
  val read = EnumSet(Readiness.Readable)
  val both = read | EnumSet(Readiness.Writable)
  val polled = EnumSet[Readiness](0x1 | 0x4 | 0x40)
  val ok =
    both.contains(Readiness.Writable) && !read.contains(Readiness.Writable) &&
      polled == both && both.mask == 0x5L && EnumSet[Readiness](both.mask) == both &&
      (both & read) == read && (both &~ read) == EnumSet(Readiness.Writable) && read.subsetOf(both) &&
      (both + Readiness.Disconnect - Readiness.Readable).size == 2 && EnumSet.empty[Readiness].isEmpty &&
      EnumSet.all[Readiness].toList == Readiness.values.toList
  System.exit(if ok then 0 else 1)
end enumSetProgram
