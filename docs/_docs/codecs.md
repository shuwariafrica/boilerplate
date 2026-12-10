---
title: Text and byte codecs
---

# Text and byte codecs

`boilerplate.codec`, on every platform. A decode failure is `codec.Malformed(detail)`, whose detail names the
constraint, or the index, where the input fails.

## Base64, Base32 and Hex

```scala
import boilerplate.codec.*

val credentials: String = Base64.encode("user:pass".getBytes("UTF-8"))
val token: Either[Malformed, Array[Byte]] = Base64Url.decode("q83vEjRWeJA")
val salt: Either[Malformed, Array[Byte]] = Base64Unpadded.decode("c29tZXNhbHQ")  // a PHC string's salt
val fingerprint: String = Hex.encode(Array[Byte](0x0f, 0x1e))  // "0f1e"
```

| Codec            | Form                                        | Encodes to          | Decode accepts                                     |
|------------------|---------------------------------------------|---------------------|----------------------------------------------------|
| `Base64`         | RFC 4648 section 4                          | Padded              | The one canonical encoding                         |
| `Base64Url`      | RFC 4648 section 5                          | Unpadded            | The one canonical encoding; no padding, `+` or `/` |
| `Base64Unpadded` | RFC 4648 section 4, as PHC strings carry it | Unpadded            | The one canonical encoding; no padding, `-` or `_` |
| `Base32`         | RFC 4648 section 6                          | Unpadded upper case | The one canonical encoding; no lower case, no `=`  |
| `Hex`            | RFC 4648 section 8                          | Lower case          | Either case                                        |

The base-N decoders admit exactly one text per octet string: wrong padding, a character outside the alphabet, an
impossible length and set trailing bits are each `Malformed`. A replay cache, a denylist or a unique column keyed on
the text therefore cannot be bypassed by spelling the same bytes another way. `Hex` accepts both letter cases, so key
anything on the decoded bytes, not on hex text.

`encode` takes a `Slice[Read]` or an `Array[Byte]`. `decode` returns a fresh array the caller owns and may wipe.
`Base64`, `Base64Url` and `Base64Unpadded` convert each character without a table look-up or a branch on its value.
`Base32` decodes with table look-ups, so its time depends on the input; it is meant for values a person transcribes.

## UTF-8

`UTF8` decodes from and encodes into a `Slice` with no intermediate byte array. Well-formedness is the Unicode
Standard's (section 3.9, Table 3-7): overlong forms, surrogates and code points past U+10FFFF are ill-formed.

```scala
import boilerplate.*
import boilerplate.codec.*

def strict(bytes: Slice[Read]): Either[Malformed, String] = UTF8.decode(bytes)
def display(bytes: Slice[Read]): String = UTF8.decodeLenient(bytes)
def into(text: String, out: Slice[Write]): Either[Malformed | SliceError.OutOfBounds, Int] = UTF8.encode(text, out)
def bytesOf(text: String): Either[Malformed | SliceError.TooLong, Slice[Write]] = UTF8.encode(text)
```

- `decode` refuses ill-formed bytes with the byte index where they stop being well-formed.
- `decodeLenient` replaces each maximal ill-formed subpart with one U+FFFD (Table 3-8), the same on every platform.
- `scan` gives `Scan.WellFormed`, `Scan.Truncated(valid)` for a tail more bytes may complete, or
  `Scan.IllFormed(valid)`.
- `encode` returns the byte count. A view too short gives `OutOfBounds`, whose `until` is the length needed
  (`Int.MaxValue` when that does not fit an `Int`); an unpaired surrogate gives `Malformed`. Either way the bytes that
  fitted before the refusal stay written.
- `encode(text)` gives a fresh view of exactly the text's bytes, for a C function that takes a length beside the
  text. An unpaired surrogate is `Malformed`, where `String.getBytes` writes `?`, and an encoding past `Int.MaxValue`
  bytes is `SliceError.TooLong`.

Text that arrives in pieces, which may split a character, decodes through `decodeLenient(pending, bytes)`. It returns
the text up to a trailing sequence that a later piece may complete, and that sequence as the next `pending`:

```scala
import boilerplate.*
import boilerplate.codec.UTF8

def text(pieces: Iterator[Slice[Read]]): String =
  val out = StringBuilder()
  val last = pieces.foldLeft(UTF8.Pending.empty) { (pending, piece) =>
    val step = UTF8.decodeLenient(pending, piece)
    out ++= step.text
    step.pending
  }
  out.append(UTF8.decodeLenient(last)).result()
```

`decodeLenient(pending)` is what the held bytes mean when no piece follows: U+FFFD, or nothing. A `Pending` is an
`Int` that keeps no reference to the piece, so the buffer the piece was read into may be reused at once.

## Percent-encoding

`Percent` is RFC 3986 percent-encoding over UTF-8. `encode` escapes every byte of a character outside the keep-set it
is given, writing upper-case hex; `keepUnreserved` is RFC 3986's `unreserved`, and each URI component widens it with
the characters it may carry.

```scala
import boilerplate.codec.*

def segment(text: String): String = Percent.encode(text, Percent.keepUnreserved)
def component(text: String): Either[Malformed, String] = Percent.decode(text)
def formField(text: String): String = Percent.decodeLenient(text.replace('+', ' '))
```

- `decode` is for a URI component: a truncated or non-hex escape, escaped bytes that are not well-formed UTF-8, and
  an unpaired surrogate are `Malformed`, with the index in the input.
- `decodeLenient` never fails, for form parsing: an invalid escape passes through as written, and ill-formed UTF-8
  and an unpaired surrogate become U+FFFD.
- Neither decode reads `+` as a space. In `application/x-www-form-urlencoded` it is one, so replace it before
  decoding, as `formField` does; an encoded plus, `%2B`, is unaffected.
- `encode` writes an unpaired surrogate as U+FFFD (`%EF%BF%BD`).

## ASCII

`ASCII` holds the locale-free operations protocol parsers need. `String.toLowerCase` follows the default locale, which
maps `I` to a dotless `i` under a Turkish one, and `Character.isDigit` admits every Unicode decimal digit; neither
belongs in a wire field.

- `lower`, `upper`: fold `A-Z` or `a-z` alone, returning the input itself when nothing changes.
- `isDigit`, `isLetter`, `isAlphanumeric`, on a `Char` or a whole `String`; `isDigits` and `isLetters` on a `String`.
  The `String` forms are false for an empty string.
- `isTokenChar`, `isToken`: RFC 9110 `tchar` and `token`.
- `uint`, `ulong`: an unsigned decimal of ASCII digits alone, `None` on any other character or on overflow.
  `uint(text, width)` and `ulong(text, width)` also require exactly `width` digits, for zero-padded fixed-width fields.

## Plain decimals

`Decimal` renders and parses `BigDecimal` in one plain form, for amounts on the wire.

```scala
import boilerplate.codec.*

val amount: String = Decimal.render(BigDecimal("250.00"))   // "250", never "2.5E+2"
val parsed: Either[Malformed, BigDecimal] = Decimal.parse("19.990")
```

`render` strips trailing zeros and never writes an exponent. `parse` accepts an optional `-`, ASCII digits, and an
optional `.` with digits on both sides: an exponent, a `+`, a grouping separator and a non-ASCII digit are
`Malformed`, though `BigDecimal(String)` accepts each. Leading and trailing zeros are accepted and normalise away.
