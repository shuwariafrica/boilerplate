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
  `readBE`/`readLE`/`writeBE`/`writeLE` take `Short`, `Int` or `Long` and allocate nothing; any other type does not
  compile.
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

## Enforcing a view's lifetime

The functions that lend a view to a continuation - `Secret.use`, `Secret.fill`, and on Scala Native
`Slice.borrowing`, `NativeBuffer.use` and `span`; in `boilerplate-effect`, `wiping` and `useEff` - declare it as
`Slice[P]^`. A file that imports `language.experimental.captureChecking` cannot then let the view, a view re-sliced
from it, or a closure over it outlive the call. A file without the import compiles as before, so the check is opted
into per file.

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
