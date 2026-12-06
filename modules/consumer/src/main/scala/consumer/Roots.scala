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
package consumer

// Roots under an open intermediate base: each sealed class is a root, a final refusal with no
// sealed ancestor is its own root, and the open base names none.
abstract class AppError(message: String) extends TypedError(message, None)
sealed abstract class StoreError(message: String) extends AppError(message)
object StoreError:
  case object Missing extends StoreError("missing")
  sealed trait Transient extends StoreError
  case object Busy extends StoreError("busy"), Transient
sealed abstract class QueueError(message: String) extends AppError(message)
object QueueError:
  case object Full extends QueueError("full")
final case class Undefined(detail: String) extends AppError(detail)

// A facet several roots' refusals mix in: never a root itself.
sealed trait Retryable extends TypedError
object Retryable:
  case object Timeout extends StoreError("timeout"), Retryable
  case object Throttled extends QueueError("throttled"), Retryable

// Refusal classes with no sealed ancestor: a case class, its own root, with an object extending it
// in the same concept; and a plain class, which names no root.
case class NotFound(id: String) extends TypedError(s"not found: $id", None)
object Lost extends NotFound("lost")
class Plain extends TypedError("plain", None)
