---
title: Byte views and secrets
---

# Byte views and secrets

`boilerplate`, on every platform. [C bindings on Scala Native](native-interop.md) covers views over C memory.

## Slice

A `Slice` is a bounds-checked view over bytes another owner keeps: an array, a receive buffer, memory C returned. It
never owns, frees or copies them, and it is valid only while its owner keeps that memory as it was.

```scala
import boilerplate.*

// A frame: a big-endian u16 length, then that many bytes.
def payload(packet: Array[Byte]): Either[SliceError, Slice[Write]] =
  val view = Slice.of(packet)
  if view.length < 2 then Left(SliceError.OutOfBounds(0, 2, view.length))
  else view.sliceOrError(2, 2 + (view.readBE[Short](0) & 0xffff))

def header(kind: Byte, length: Int): Array[Byte] =
  val out = new Array[Byte](5)
  val view = Slice.of(out)
  view(0) = kind
  view.writeBE[Int](1, length)
  out
```

- `take`, `drop` and `slice` give a view of the same memory with no copy; `toArray` copies out, and
  `copyInto(dst)` copies into a writable view, returning the count, `min(length, dst.length)`. The two views may
  overlap.
- `apply`, `readBE`, `readLE` and `indexOf` read; `update` (`view(i) = b`), `writeBE` and `writeLE` write.
  `readBE`/`readLE`/`writeBE`/`writeLE` take `Short`, `Int`, `Long`, `Float` or `Double` and allocate nothing; any
  other type does not compile. A `Float` or `Double` keeps its raw bits, `-0.0` and every NaN payload included, except
  that Scala.js quiets a signalling `Float` NaN.
- Those operations trust their bounds: an index or range outside the view raises `IllegalArgumentException`. For a
  range read from untrusted input, `sliceOrError(from, until)` returns `Left(SliceError.OutOfBounds(from, until,
  length))` instead.
- `Slice.of(array, offset, length)` views part of an array. A zero length gives `Slice.empty`, which keeps no
  reference to the array.

### Read and write permission

`Slice[Read]` reads. `Slice[Write]` also writes in place, and is a `Slice[Read]` by subtyping. Re-slicing keeps the
permission, so a function takes `Slice[Read]` to accept any view, `Slice[Write]` where it writes, and is generic where
it passes the view on:

```scala
import boilerplate.*

def checksum(data: Slice[Read]): Int = (0 until data.length).foldLeft(0)((acc, i) => acc ^ data(i))
def body[P <: Read](frame: Slice[P]): Slice[P] = frame.drop(2)
```

The permission is erased at run time, so a type test `case w: Slice[Write]` on a `Slice[Read]` always matches; the
compiler warns that it cannot be checked. `unsafeArray` and `unsafeOffset` (JVM and Scala.js) and `unsafePtr` (Scala
Native) hand the memory to an API that needs it raw, such as a JDK digest or a C function, and a write through them is
not refused whatever the permission.

### Equality and erasure

`Slice` has no `CanEqual`, so under `strictEquality` `==` between views does not compile; without it, `==` compares
references. `contentEquals` compares bytes and returns at the first difference. `constantTimeEquals` takes the same
time wherever the bytes differ, for MACs, authentication tags and other secrets; views of different lengths are
unequal at once, since lengths are taken to be public.

`wipe()` zeros a writable view in place once a secret is consumed.

| Platform     | `constantTimeEquals`                                        | `wipe()`                                                  |
|--------------|-------------------------------------------------------------|-----------------------------------------------------------|
| JVM          | No data-dependent exit as C2 compiles it; rests on the JIT  | Best effort: a moving collector or the JIT may keep copies |
| Scala.js     | No data-dependent exit in the source; the engine's JIT unverified | Best effort, as on the JVM                          |
| Scala Native | Bundled C that no optimiser can see through                 | A volatile store the optimiser keeps                      |

## Reading a wire format: `Reader`

`Reader.parse(bytes)(f)` runs `f` on a reader that takes the next bytes at each read, for input whose structure the
input itself claims. A read the bytes left cannot satisfy ends the whole parse with a `ReadError`, so each read returns
its value with nothing to unwrap:

```scala
import boilerplate.*

final case class Header(version: Int, flags: Long, name: String) derives CanEqual

// A u16 version, u32 flags, then a block of a u16 length holding a u16-prefixed name, which must fill it.
def decode(bytes: Slice[Read]): Either[ReadError, Header] =
  Reader.parse(bytes) { r =>
    val version = r.readBE[Short]() & 0xffff
    if version != 1 then r.refuse(s"version $version unsupported")
    val flags = r.readBE[Int]() & 0xffffffffL
    val block = r.child(r.readBE[Short]() & 0xffff)
    val name = block.text(block.readBE[Short]() & 0xffff)
    block.end()
    r.end()
    Header(version, flags, name)
  }
```

- `u8`, `readBE[A]` and `readLE[A]` for `Short`, `Int`, `Long`, `Float` and `Double`, `readBE(width)` for an
  unsigned number of 1 to 8 bytes, `bytes(n)` (a view with the input's permission, no copy), `text(n)` (strict UTF-8),
  `skip(n)` and `rest()` read; `position` and `remaining` say where the reader is. No read allocates.
- A read past the bytes left is `ReadError.Truncated(at, needed, available)`; `refuse(detail)`, a negative length,
  ill-formed text and a width outside 1 to 8 are `Invalid(at, detail)`; `end()` with bytes left is
  `Trailing(at, remaining)`. `at` counts from the start of the parse's input.
- `child(n)` reads the next `n` bytes alone, so a length a nested structure claims past its parent is `Truncated`
  whatever follows in the input. No bound is checked by adding to an offset, so a claimed length near `Int.MaxValue`
  is refused, never wrapped.
- A refusal leaves the parse as a control throwable: a `NonFatal` handler inside `f` does not catch it, and a parse
  inside `f` catches only its own readers' refusals. A reader kept past its parse raises `IllegalStateException`
  when it next refuses.

## Building bytes: `Writer`

`Writer.build(f)` runs `f` on a writer that appends to memory growing as it needs, and gives the bytes written as a
view the caller owns:

```scala
import boilerplate.*
import boilerplate.codec.Malformed

// The header above: the block's length and the name's are filled in once the name is written.
def encode(h: Header): Either[Malformed | SliceError.TooLong, Slice[Write]] =
  Writer.build { w =>
    w.writeBE[Short](h.version.toShort)
    w.writeBE[Int](h.flags.toInt)
    val block = w.reserve(2)
    val name = w.reserve(2)
    val n = w.text(h.name)
    w.writeBE[Short](name, n.toShort)
    w.writeBE[Short](block, (n + 2).toShort)
  }
```

- `u8`, `writeBE[A]` and `writeLE[A]` for the same scalars as `Reader`, `bytes(view)`, and `text(s)`, which returns the
  bytes it wrote, append. `reserve(n)` appends `n` zero bytes and returns their offset, for `writeBE(offset, v)` or
  `writeLE(offset, v)` to fill with a `Short`, `Int` or `Long` once it is known; `position` is the count written.
- An unpaired surrogate in `text` ends the build with `Malformed`, and more than `Int.MaxValue - 8` bytes with
  `SliceError.TooLong`.
- The memory starts at 64 bytes, or `build(capacity)(f)`'s, and doubles. A writer kept past its build writes to fresh
  memory, never the bytes it gave.

### Into an array the program holds: `Writer.into`

`Writer.into(buffer)(f)` builds from the start of an array the program already holds, such as the one its write
takes, and gives a view of the bytes written: in `buffer` when they fit, with nothing allocated for them, and past it
in fresh memory grown as `build` grows, the view's length saying which.

```scala
import boilerplate.*
import boilerplate.codec.Malformed

def sendFrame(held: Array[Byte], payload: Slice[Read]): Either[Malformed | SliceError.TooLong, Unit] =
  Writer.into(held)(w => { w.writeBE[Int](payload.length); w.bytes(payload) }).map { frame =>
    if frame.length <= held.length then send(held, frame.length) else sendView(frame)
  }
```

- Where the bytes fit, the view is `buffer`'s, changed by its next use, another `into` among them: copy it out before
  reusing `buffer` while anything still reads it. Past `buffer`, its first bytes hold the message's first ones, so a
  caller that built a secret wipes both; the memory a build grows through, and a refused or raised build's, is
  cleared before it is let go.
- `bytes` raises `IllegalArgumentException` for a view of bytes the build has already written over, such as a payload
  an earlier `into` built in the same array. To frame a message in `buffer`, reserve its header, write the message and
  fill the header in, in one build. `f` starts no other `into` on `buffer`, which would write over this build's bytes.
- `reserve` zeroes what it reserves, whatever `buffer` held. Refusals are `build`'s, and a writer kept past the build
  writes fresh memory, never `buffer`.

## Enforcing a view's lifetime

The functions that lend a view to a continuation - `Secret.use`, `Secret.fill`, `Bytes.fill`, and on Scala Native
`Slice.borrowing`, `NativeBuffer.use`, `span` and `fit`; in `boilerplate-effect`, `wiping` and `useEff` - declare it
as `Slice[P]^`. A file that imports `language.experimental.captureChecking` cannot then return the view, or a view
re-sliced from it, from the call, nor store it in a field typed for a view. `Reader.parse` and `Writer.build` lend
their reader and writer the same way, and a view or a child a reader gives is held to the parse likewise. A view held
by a closure or an effect value, added to a Java collection, or widened to `Any` is not refused in every form, so copy
it out with `toArray` before anything that runs after the call. A file without the import compiles as before, so the
check is opted into per file.

```scala
import language.experimental.captureChecking
import boilerplate.*

def tagOf(key: Secret, message: Slice[Read]^): Array[Byte] =
  key.use(view => hmac(view, message))
// key.use(view => view)           does not compile: the view outlives its scope
// key.use(view => view.take(4))   nor does a view re-sliced from it
```

Only a copy, such as `toArray`, or a result that holds no view leaves the continuation.

## Secret

A `Secret` owns secret bytes and erases them. They are reachable only through `use`, which lends a read view for one
call; there is no accessor and no copy-out.

```scala
import boilerplate.*

val key: Secret = Secret.fill(32)(view => fillRandom(view))
val received: Secret = Secret.adopt(Slice.of(keyFromBackend()))  // the backend's array is zeroed
val same: Boolean = key == received                              // constant-time
def sign(message: Slice[Read]): Array[Byte] = key.use(view => hmac(view, message))
def retire(): Unit = key.destroy()
```

- `fill(n)(init)` allocates `n` zeroed bytes inside the secret and lends them to `init`; if `init` throws, the bytes
  are erased before the throwable propagates.
- `Secret.of(view)` copies and leaves the source the caller's. `Secret.adopt(view)` copies and wipes the source,
  whether or not the copy succeeds, so the secret holds the only copy.
- `destroy()` erases the bytes. It is idempotent, and it raises `IllegalStateException` while a `use` is in flight.
  `use` on a destroyed secret raises `IllegalStateException` rather than read zeros. Both are programmer errors.
- `==` compares contents in constant time while holding the read guard on both secrets, so a concurrent `destroy`
  raises rather than erasing mid-comparison. A destroyed secret equals only itself.
- `toString` gives the length alone, `hashCode` is constant, and summoning a `ValueCodec[Secret]` does not compile.
- On the JVM and Scala.js the erasure is `wipe()`'s best effort.

`boilerplate-effect` adds `useEff`, which holds the read guard until the effect the continuation returns completes,
and `Secret.scoped`, a resource that destroys the secret on release ([Typed effects](effect.md#views-across-an-effect)).

## Owned bytes: `Bytes`

A `Bytes` owns bytes that are data - a change log's payload, a column's value, a key, a salt - where a `Slice` borrows
memory another owner keeps and a `Secret` erases what it holds. It is equal, hashed and ordered by its contents and
printed in hex, so a case class or a map key holding one compares as its bytes do:

```scala
import boilerplate.*

final case class Change(key: Bytes, payload: Bytes) derives CanEqual

def change(key: Array[Byte], column: Slice[Read]): Change =
  Change(Bytes(key), Bytes.fill(column.length)(view => { val _ = column.copyInto(view) }))
```

- `Bytes(source)` copies a view or an array. `Bytes.fill(n)(init)` lends `init` a writable view of the value's own
  `n` bytes for that call, so no copy is made; a negative `n` raises `IllegalArgumentException`.
- `toSlice` is a read view of the bytes themselves, with no copy, for a `Reader`, a write or C; `toArray` copies.
  `length`, `isEmpty` and `b(i)` read. A value does not change while nothing that runs after `fill` writes through
  `fill`'s view and C writes nothing through `toSlice`'s pointer.
- The `Ordering` compares byte by byte as unsigned numbers, a shorter run before every longer one it begins: the order
  SQLite gives BLOBs and a store keeps its keys in.
- `toString` shows the bytes in hex up to 32 of them, and past that the first 32 and the length.
- In `boilerplate-fs2`, `toChunk` gives fs2 the bytes themselves and `chunk.toBytes` copies a chunk once
  ([Streams](streams.md)).

## Half-precision values: `Float16` and `BFloat16`

`Float16` is IEEE 754 binary16, whose largest finite value is 65,504, and `BFloat16` is bfloat16, a `Float`'s range at
a third of its precision: numbers kept at half a `Float`'s size, as a vector store or a model's tensors keep them, and
computed on as `Float`s. Each is its 16-bit encoding, a `Short` at run time, read and written as one:

```scala
import boilerplate.*

// The i-th value of a vector stored as little-endian binary16.
def element(vector: Slice[Read], i: Int): Float = Float16.bits(vector.readLE[Short](2 * i)).toFloat
def store(vector: Slice[Write], i: Int, x: Float): Unit = vector.writeLE[Short](2 * i, Float16(x).bits)
```

- `Float16(f)` and `BFloat16(f)` round to the nearest value, ties to even, and to infinity past the largest finite
  value; a NaN stays a NaN of its sign. `toFloat` is exact, a NaN as a quiet NaN of its sign.
- `bits(encoding)` takes an encoding and the accessor `bits` gives it back. An `Int` literal is not narrowed to an
  encoding: write a constant as `0x3c00.toShort`.
- Two values are equal when their encodings are, so `+0` and `-0` differ and a NaN equals its own encoding. `toString`
  shows the encoding's number; print `toFloat`.
- On the JVM, binary16 converts through the JDK's `Float.floatToFloat16` and `Float.float16ToFloat`, which give a
  NaN's payload bits as the JDK's code is compiled at the time; whether it is a NaN, and its sign, never vary. Every
  other conversion, on every platform, gives the same results.

## A set of an enum's cases: `EnumSet`

`EnumSet[E]` holds a set of an enum's cases as one bit a case, for an enum of at most 64 cases with no parameters
that derives `EnumSet.Cases`:

```scala
import boilerplate.*

enum Weekday derives CanEqual, EnumSet.Cases:
  case Monday, Tuesday, Wednesday, Thursday, Friday, Saturday, Sunday

val weekend: EnumSet[Weekday] = EnumSet(Weekday.Saturday, Weekday.Sunday)
def isWorkday(day: Weekday): Boolean = !weekend.contains(day)
```

- `EnumSet(cases*)`, `EnumSet.empty` and `EnumSet.all` build a set; each needs `Cases`, and `derives EnumSet.Cases`
  refuses an enum of more than 64 cases at compile time.
- `contains`, `+`, `-`, `|`, `&`, `&~`, `subsetOf`, `isEmpty`, `nonEmpty` and `size` test and combine; `foreach` and
  `toList` give the cases in ordinal order. `==` compares by value.
- None of them allocates: a set is a `Long` at run time, so its `toString`, and that of a case class holding one,
  shows a number. On Scala Native it links no `java.util.Formatter`, which the library `Set` does.

A C bit mask maps to a set through an `EnumSet.Mask`, each case's bits given by an exhaustive match:

```scala
import boilerplate.*

enum Event derives CanEqual, EnumSet.Cases:
  case Readable, Writable, Disconnect, Prioritized

object Event:
  given mask: EnumSet.Mask[Event] = EnumSet.Mask {
    case Readable    => 1L
    case Writable    => 2L
    case Disconnect  => 4L
    case Prioritized => 8L
  }

def returned(events: Int): EnumSet[Event] = EnumSet[Event](events.toLong)
def wanted(events: EnumSet[Event]): Int = events.mask.toInt
```

- `Mask` refuses, with `IllegalArgumentException`, a case with no bit and two cases sharing one.
- `EnumSet[E](mask)` leaves out bits no case names; `EnumSet[E](m).mask != m` tells a caller that must know. Where
  each case's bit is its ordinal's, as here, both directions cost nothing.
