# Decoding

`cfg-decoder` turns a tree into the program's own types: a node into an `Int`, a `List[String]`, a case class. It reads
what any loader gives, and it only reads: nothing writes a value back as a tree.

```scala
libraryDependencies += "io.h8" %% "cfg-decoder" % "@VERSION@"
```

It depends on `cfg` alone; the loader is a dependency of its own.

```scala mdoc:silent
import h8io.cfg.decoder.{Decoder, Secret}
import h8io.cfg.decoder.semiauto.deriveDecoder
import h8io.cfg.impl.psi.Psi

import scala.concurrent.duration.*

case class Database(host: String, port: Int = 5432, password: Secret[String], timeout: Option[FiniteDuration])

object Database {
  implicit val decoder: Decoder[Database] = deriveDecoder[Database].strict
}

case class Config(name: String, databases: Map[String, Database])

object Config {
  implicit val decoder: Decoder[Config] = deriveDecoder[Config]
}
```

`Decoder.decode` reads a node by the decoder of the type asked for:

```scala mdoc:silent
val shop = Psi.parse("app.psi", """
name: shop
databases.main { host: db.local, password: !"hunter2", timeout: 30s }
""")
```

```scala mdoc
shop.flatMap(Decoder.decode[Config](_)).fold(_.toString, _.toString)
```

`Psi` gives an `Either` and the other loaders a tree, or throw: `Decoder.decode[Config](YAML(url))`.

## Errors

Every error is found, not the first one alone, each with its path and its place:

```scala mdoc:silent
val broken = Psi.parse("app.psi", """
databases.main {
  host: null
  prot: 5433
  password: !"hunter2"
  timeout: 30
}
""").flatMap(Decoder.decode[Config](_))
```

```scala mdoc:passthrough
println("```\n" + broken.fold(_.toString, _.toString) + "\n```")
```

They are `DecodingErrors`, a `CfgError`, whose `errors` is the list and whose `message` is this report. Each is a
`DecodingError`, with the `node`, a `location`, a `message`, and the `reason`, which is what is wrong without the path
and the place, for a program that shows those in its own way: "not an Int". An error shows no text of a value marked
[secret](tree.md#secrets).

## What is read

These are found with nothing imported:

| Type | What is taken |
|---|---|
| `String` | any scalar, as written |
| `Boolean` | `true` and `false`, no other word |
| `Byte`, `Short`, `Int`, `Long`, `BigInt` | an optional sign and digits, in range; not `1e3` or `5.0` |
| `Float`, `Double`, `BigDecimal` | a fraction and an exponent as well, with digits on both sides of the point: not `.5` |
| `FiniteDuration`, `java.time.Duration` | a number and a unit: `30s`, `1.5 hours`, `5 minutes` |
| `scala.concurrent.duration.Duration` | the same, or `Inf` or `-Inf` |
| `Instant`, `OffsetDateTime` | ISO 8601 with an offset: `2027-01-01T09:30:00Z` |
| `LocalDateTime`, `LocalDate`, `LocalTime` | ISO 8601 with none: `2027-01-01T09:30:00`, `2027-01-01`, `09:30` |
| `ZoneId` | `UTC`, an offset, `+01:00`, with seconds or not, or an IANA name, `Europe/Paris`; no abbreviation |
| `Option[A]` | `None` for a key that is missing and for a null; a value that is wrong is an error |
| `Vector[A]`, `List[A]`, `Seq[A]` | a sequence; a single value is not taken for a sequence of one |
| `Map[String, A]` | a map |
| `Secret[A]` | what `A` takes |

- **The units** are those of Scala's `Duration`: `d`, `h`, `m` or `min`, `s`, `ms`, `µs` and `ns`, and their names. A
  number with no unit is an error, and not milliseconds as in HOCON.
- **A `BigInt` and a `BigDecimal`** have at most 1000 characters, and the exponent of a `BigDecimal` is from -10000 to
  10000.
- **`1e5` in HOCON** comes as `100000`, its parser typing values first, and is an `Int` there. In YAML and Psi it stays
  `1e5`, which is none.
- **Tags are ignored.** A decoder of your own is given the node, and may read its `tag`.
- **In Scala.js** there is no `java.time`, and the rest is there.

## Case classes

`deriveDecoder` writes the decoder of a case class. It is asked for, class by class: a field whose type has no decoder
in scope does not compile, and the error names it.

- **The keys are the names of the fields**, as written.
- **A default value** stands for a key that is missing. It does not stand for a null, which is an error but for an
  `Option`, nor for a value that is wrong.
- **A map that is missing** is an error, even where every field in it has a default: give the field that holds it a
  default, or make it an `Option`.
- **A class that contains itself** is read, its decoder having its type written, as above.
- **A sealed trait does not compile**: nothing in a tree says which class is meant.
  [A decoder of your own](#a-decoder-of-your-own) chooses.

### Unknown keys

A key that is no field is ignored, and a misspelt one with it: `prot` leaves `port` at its default, and nobody is told.
`strict` refuses such keys, as above. It holds for one class, not for those in its fields, which are strict or not by
themselves. A root is often better left as it is: with HOCON it may hold the system properties, and in Psi maps that
are there only to be referred to.

### By hand

Where the keys are not the names of the fields, a decoder is made of its fields:

```scala mdoc:silent
import h8io.cfg.decoder.Decoder.field

case class Pool(maxSize: Int, idle: FiniteDuration)

object Pool {
  implicit val decoder: Decoder[Pool] =
    Decoder.of(field[Int]("max-size").or(10), field[FiniteDuration]("idle"))(Pool(_, _)).strict
}
```

`or` gives a default, evaluated each time it is needed. `of` takes up to 22 fields; more are joined by `zip`.

## Making one of another

```scala mdoc:silent
import java.net.URI

val port = Decoder[Int].emap(n => if (n > 0 && n < 65536) Right(n) else Left(s"$n is no port"))
val uri = Decoder[String].attempt(URI.create)
val hosts = Decoder[List[String]].orElse(Decoder[String].map(List(_)))
```

- `map(f)`, for an `f` that cannot fail.
- `emap(f)`, where `f` gives an `Either`, its `Left` the reason.
- `attempt(f)`, where `f` throws: the message of the exception is the reason. An exception in `map` or `emap` is not
  caught.
- `orElse(other)`, where the first fails; where both do, the errors are those of both.

A reason is the program's own words and may quote the value, so it is not shown where the node is a secret or holds one.

## A decoder of your own

A `Decoder[A]` is a function of a node, one that is [missing](tree.md#nodes) included. `Decoder.refuse` makes the error
for a node it does not take, and `Decoder.fail` one with a reason. Here one key says which class is meant:

```scala mdoc:silent
import h8io.cfg.Node

sealed trait Storage
case class Disk(path: String) extends Storage
case class Bucket(name: String, region: String) extends Storage

object Storage {
  private val disk = deriveDecoder[Disk].strict
  private val bucket = deriveDecoder[Bucket].strict

  implicit val decoder: Decoder[Storage] = {
    case map: Node.IMap[?] =>
      val kind = map("type")
      Decoder.decode[String](kind).flatMap {
        case "disk" => disk(map - "type")
        case "bucket" => bucket(map - "type")
        case other => Decoder.fail(kind, s"$other is no storage")
      }
    case other => Decoder.refuse(other, "a map")
  }
}
```

`map - "type"` is the map without the key already read, which a strict decoder would refuse.

An error may also be a class of your own, a `DecodingError` with the `node` and the `reason`, given as
`Left(DecodingErrors(error))`. Unlike the reason given to `Decoder.fail`, its `reason` is shown whatever the node is, so
it should quote nothing of one that may be [secret](#secrets).

## Secrets

A value marked secret is read as any other, and a `String` made of it is printed by whatever prints the class it is in.
`Secret[A]` is not: its `toString` is `***`, and its `value` is the `A`. It takes a value that is not marked as well,
YAML and HOCON having no way to mark one, and its errors quote nothing of it either way.

What takes the `value` out answers for it: a reason given after that, by an `emap` on a `Decoder[Secret[String]]`, is
shown where the source did not mark the value.
