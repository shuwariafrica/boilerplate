---
title: Nulls
---

# Nulls

`boilerplate`, on every platform.

Under `-Yexplicit-nulls` a Java or C API returns `A | Null`. `boilerplate.nullable` eliminates the `Null` with an
inline extension that names what happens to it; each expands at the call site to one reference comparison.

```scala
import boilerplate.nullable.*

def home(env: String => String | Null): String = env("HOME").getOrElse("/")
def width(text: String | Null): Int = text.fold(0)(_.length)
def required(text: String | Null): String = text.unsafe("the configuration names no host")

val port: Option[Int] = (System.getProperty("port"): String | Null).flatMapOpt(_.toIntOption)
val present: Either[String, String] = (System.getProperty("user"): String | Null).either("no user")
```

| On `A \| Null`                      | Gives                                                  |
|-------------------------------------|--------------------------------------------------------|
| `option`                            | `Option[A]`                                            |
| `either(left)`                      | `Either[E, A]`, `Left(left)` for null                  |
| `getOrElse(default)`                | `A`, the default evaluated only for null               |
| `fold(ifNull)(f)`                   | `B`, with no `Option` allocated                         |
| `mapOpt(f)`, `flatMapOpt(f)`        | `Option[B]`                                            |
| `unsafe`, `unsafe(message)`         | `A`, or `NullPointerException` for null                |

`Option[A | Null]` takes `flattenNull`, `mapNull` and `flatMapNull`, which treat `Some(null)` as `None`.
`Either[E, A | Null]` takes the same three with a `Left` value for `Right(null)`: `flattenNull(left)`,
`mapNull(left)(f)`, `flatMapNull(left)(f)`.
