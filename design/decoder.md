# cfg-decoder — design notes

Working document for a module that turns a config tree into the program's own types: a `Node` into an
`Int`, a `List[String]`, a case class.

**Status:** everything in §10 is coded, and the module is published from the first release after 0.12.1. §1 lists what the user has decided, the questions that stood before coding
among it (§9); what is not coded of §§2–8 is proposed, and stands unless the user objects. As in
[`format.md`](format.md), a decision is recorded in its section and logged in §11, so that a question
already argued through is not reopened.

## 1. Decisions already taken

| Decision | Value |
|---|---|
| Artifact | `cfg-decoder` |
| Direction | Reading only, `Node` to `A`; nothing writes an `A` back as a `Node` |
| Objects | A decoder derived on request, as circe's `semiauto` does, or built from fields by hand (§6) |
| Unknown keys | The program's choice: ignored, or refused by `strict` on the decoder of the object (§6) |
| Defaults | For a missing key, not for a `null`; a derived decoder uses those of the case class (§6) |
| `Boolean` | `true` and `false`, no other word (§4) |
| Secrets | A `Secret[A]` that prints as `***`, in the first release (§3) |
| Java | Not promised in the first release |
| Tags | Ignored: no decoder of the module reads one (§4) |

Proposed with them, following from the name:

| What | Value |
|---|---|
| Package | `h8io.cfg.decoder` |
| Directory | `decoder/`, beside `cfg/` and not under `impl/`: it is no loader |
| sbt projects | `decoderJVM`, `decoderJS` |
| Dependencies | `cfg` alone |

Depending on `cfg` alone is what lets it read what any loader gives, YAML's and HOCON's trees as
Psi's. A type in a message is therefore named by the decoder's author, in a string, and not by
`h8io.reflect`.

## 2. The decoder

```scala
trait Decoder[A] {
  def apply(node: Node): Either[DecodingErrors, A]
}
```

- **It takes any node, a missing one included.** `Option[Int]` has to give `None` for a key that is not
  there, so absence has to reach the decoder, and it does as an `INone`, whose `location` is that of the
  container it is missing from: the error can say where with nothing more given to it.
- **One method**, so a decoder is a lambda, and `map` and the other combinators pass a missing node on
  as they do any other: none of them can forget it.
- **A decoder that has no value for an `INone` or an `INull` refuses it.** `Decoder.refuse(node, "an
  Int")` makes the error for whatever node it is given, so that `case other => Decoder.refuse(other, …)`
  is enough: a key that is missing, a `null`, and a map where a scalar was expected each have a message
  of their own. What it is told is what the decoder takes, never what it found.
- **`Decoder.fail(node, reason)`** is for a decoder that says itself what is wrong, and hides the reason
  where it may quote a secret (§3).
- **Invariant in `A`.** Were it covariant, a `Decoder[Some[Int]]` in scope would do for an
  `Option[Int]`, and implicit resolution would choose between them by rules nobody remembers.
- **Not Psi's `Decoder`.** `h8io.cfg.impl.psi.Decoder[O]` is a link of a formatter's chain: it has
  parameters, a `Type` from `h8io.reflect`, one error with no place of its own, and is never given a
  node that is missing. The two share a name and meet only in a program that writes both, which renames
  one as it imports it: `import h8io.cfg.decoder.{Decoder as NodeDecoder}`.

`Decoder.decode[A](node)` is the way in. `Psi.parse` gives an `Either` and `cfg-yaml` and `cfg-hocon` a
tree or an exception, so:

```scala
val config: Either[CfgError, Config] = Psi(url).flatMap(Decoder.decode[Config](_))
val config: Either[CfgError, Config] = Decoder.decode[Config](YAML(url))
```

## 3. Errors

`DecodingErrors` is a non-empty list and a `CfgError`, as `PsiErrors` is; there is no Cats here either.
A `DecodingError` is a `NodeError`, with a `location`, a `reason` and a `message`, not sealed, and promising those
alone from 1.0 on, as `PsiError` does (`format.md` §12).

- **All of them at once.** The fields of an object and the elements of a sequence are decoded each on
  its own, and their errors joined: `{port: abc}` for a `host` and a `port` gives two.
- **One mistake, one error.** A `database` that is missing is one error, not one for each of its
  fields.
- **Each says which path and where**: `database.port` is not an `Int`, at the place of the value; for a
  key that is missing, the place of the map it is missing from. The message says so, "is missing from the
  map at", or the place would read as that of the key. The message holds the path and the place, and is
  what an error prints as: its node may be a map, which `toString` would write whole.
- **The `reason` is what is wrong alone**, "not an Int", without the path and the place, for a program that
  shows those itself. An error of a program's own gives the node and the reason, and has its message made
  of them: "database.port: taken, at f:3:7". `DecodingErrors(error)` is what its decoder gives as a `Left`.
- **A path is written by `Id.path`**, which takes no stack, however deep the tree.

### Secrets

A decoder reads a secret's value as any other's, and must not show it in an error: that would undo the
`!` the author wrote.

- **The JVM's exceptions quote what they were given**: `Integer.parseInt("hunter2")` says `For input
  string: "hunter2"`. No error holds such an exception or its message; a built-in decoder says what it
  expected.
- **A program's own message may quote it too**, `emap(s => Left(s + " is no URL"))`. As in Psi
  (`format.md` §11), what a function of the program says of a secret, or of a map or a sequence holding
  one, is not kept: the error says that the value at this path was refused, and no more.
- **The search for one is bounded**, at 10 000 nodes, and takes no stack. The aliases of YAML share
  nodes, so that thirty levels of two aliases each are a tree of a billion, and HOCON's depth has no limit. What
  holds more is taken to hold a secret: the reason is lost, never the secret.
- **Past the decoder it is the program's.** A `password: String` in a case class is printed by its
  `toString`, so there is a type to ask for instead, `password: Secret[String]`:
  - Its `toString` is `***`, and `value` gives the `A`. It is a final class and no case class, for the
    reason `IScalar.Secret` is none (`format.md` §5): a `Product` hands its fields to whatever prints it.
  - It takes a value not marked as well, YAML and HOCON having no way to mark one. The program has said
    that it is a secret, so what is wrong with it is reported as for one marked: the decoder inside is given
    the node with every scalar in it marked, and has nothing else to know.
  - What takes the `value` out answers for it: an `emap` on a `Decoder[Secret[String]]`, or on the object it
    is a field of, that quotes the `value` of one not marked in the source shows it. A `Secret` put in a message whole is
    `***`.
  - A marked value is still read as a plain `String` where the program asks for one.

## 4. Scalars

A scalar is the text written, so what counts as an `Int` is decided here, and should not be whatever
the platform's parser accepts. What the JVM's accept, checked on JDK 25:

| Text | Gives |
|---|---|
| `1d`, `0x1p3`, `" 1 "` as a `Double` | `1.0`, `8.0`, `1.0` |
| `1e400` as a `Double`, `1e50` as a `Float` | `Infinity` |
| `٣`, an Arabic digit, as an `Int` | `3` |
| a million digits as a `BigInteger` | the number, after 9.5 s |

So each text is matched here first, and only then given to the platform:

- **Integers**, `Byte` to `Long` and `BigInt`: an optional sign and ASCII digits, in range. Not `1e3`,
  not `0x10`. HOCON's `1e5` reaches us as `100000` (`format.md` §1), and is read.
- **`Double`, `Float`, `BigDecimal`**: an optional sign, digits, a fraction, an exponent. A finite text
  that overflows to `Infinity` is an error, not a value. Digits stand on both sides of the point: `.5` and `5.`,
  numbers in YAML, are refused.
- **Length is limited** for `BigInt` and `BigDecimal`, whose parsing is worse than linear, and so is the
  exponent of a `BigDecimal`: `1e1000000000` is parsed at once and fills the memory as soon as it is
  turned into an integer. The limits are 1000 characters, and an exponent from -10000 to 10000.
- **`Boolean`**: `true` and `false`, in lower case. HOCON's `yes`, `no`, `on` and `off` and YAML's `True` are
  errors, and the message says which words there are.
- **`String`**: any scalar's text. A `null` is an error.
- **`FiniteDuration`, `Duration`**: a number and a unit, `30s`, `5 minutes`, the units named as Scala names
  them; and `Inf` and `-Inf` for a `Duration`. Scala's own parser is not used: it drops spaces anywhere and reads
  a fraction as a `Double`, `1d s` being a second to it. A fraction, `1.5 minutes`, is taken where it comes to a
  whole number of nanoseconds. A number with no unit, milliseconds in HOCON, is refused.
- **The message says what is taken**, the range of a whole number included: "is not an Int (a whole number from
  -2147483648 to 2147483647)", so that `3000000000` is not said to be no number.
- **`java.time`** on the JVM only, Scala.js having none without a library: `Instant`, `OffsetDateTime`,
  `LocalDateTime`, `LocalDate` and `LocalTime` in ISO 8601, matched before they are parsed, since `Instant.parse`
  takes an offset on some JDKs and only `Z` on others. An offset may have seconds, as what `#now` writes may. A `ZoneId` is `UTC`, an offset or a name with a `/`, as
  for Psi's `#now`. Its `Duration` is written `30s`, as Scala's, and not `PT30S`: a file does not say which of the
  two the program uses. No `ZonedDateTime`, whose offset and zone may disagree, and no `Period`.

**Tags are ignored**, here and in the rest of the module: `!!int 5` in YAML carries one, and refusing the
tags a decoder does not know would refuse it. A program that wants a tag reads it in a decoder of its
own, `apply` being given the node.

## 5. `null`, `Option` and collections

- **`Option[A]`** is `None` for a key that is missing and for a `null`, and `Some` otherwise. A value that
  is there and wrong is an error, never `None`.
- **`Vector`, `List`, `Seq`** from a sequence, **`Map[String, A]`** from a map. A `null` in one goes to
  the decoder of its elements, so it is an error unless they are `Option`s. Every element is read, and the errors
  of all are given. The removed `cfg-schema`
  dropped it from a map without a word and refused it in a sequence.
- **No value is made a sequence of one**: `hosts: a` is an error for a `List[String]`.

## 6. Objects

### Derived

```scala
import h8io.cfg.decoder.semiauto.deriveDecoder

final case class Database(host: String, port: Int, user: Option[String])

object Database {
  implicit val decoder: Decoder[Database] = deriveDecoder[Database].strict
}
```

- **On request alone**: a field whose type has no decoder in scope does not compile, and nothing is
  derived for it unasked.
- **For case classes.** A sealed trait does not compile: with tags ignored, nothing in the tree says
  which of its classes is meant. A program chooses in a decoder of its own (§7).
  So does a class with a second list of parameters, `case class A(a: Int)(b: Int)`, or an object.
- **The error names the field** that has no decoder, and every such field at once: "no decoder of Config can be
  derived: no Decoder[Plain] is in scope for its plain".
- **The keys are the names of the fields**, as written. There is no limit of 22. A repeated parameter,
  `names: String*`, is read as a `Seq`.
- **Two implementations of one thing**, a macro on 2.13 and a `Mirror` on 3, which build what the fields
  by hand build, below, so that errors, absence and unknown keys are written once.
- **A default value of the case class** is the field's default, `port: Int = 5432` being `.or(5432)`,
  evaluated each time it is needed. A `Mirror` does not give default values, so 3 has a macro for them.
  On 2.13 those of a class defined in a method cannot be reached, its companion being unknown to a macro: it does not
  compile, where a class with none does.

### Unknown keys

Both ways give an `ObjectDecoder[A]`, a `Decoder[A]` that knows its keys, with one property more:

- **`strict`** gives the same decoder refusing every key it does not know, each an error at its own
  place. Without it they are ignored. The name is circe's for the same thing; `exact` says less, and
  `ignoreUnknownFields` would name what happens anyway.
- **It holds for one object**, not for those inside it, whose decoders are values of their own, made
  strict or not where they are built.
- **It comes before `map`**, whose result is a plain `Decoder` and knows no keys.
- **Why ignoring is what happens when nothing is said**: `HOCON()` loads the system properties into the
  root, `java.version` among them, and a Psi file may hold maps that are there only to be substituted,
  so a strict root would nearly always be refused. The cost is that `prot: 5433` leaves a `port` with a
  default at that default, with no error.

### By hand

```scala
import h8io.cfg.decoder.Decoder.field

final case class Database(host: String, port: Int, user: Option[String])

object Database {
  implicit val decoder: Decoder[Database] =
    Decoder.of(
      field[String]("host"),
      field[Int]("port").or(5432),
      field[Option[String]]("user")
    )(Database(_, _, _))
}
```

- **A field is a value**, a `Field[A]` with its name, and `Fields[A]` is several of them joined by `zip`,
  each read whatever the others gave. That is how every error is collected with no Cats, and it means a
  decoder knows its keys before it reads anything, which finding unknown ones needs (above). A decoder
  written as a function of the map, `map => for { host <- …; port <- … } …`, would stop at the first
  error and know nothing of its keys.
- **`Decoder.of` is overloaded** for 1 to 22 fields. More are joined by `zip`, or, better, grouped.
- **A default belongs to the field**, not to the type, and stands for a key that is missing. It is not
  used where the value is wrong, nor for a `null`, which goes to the decoder: `timeout: null` over a
  default of 30 s is an error for a `FiniteDuration`, not 30 s given to someone who meant none.
- **An `Option` with a default** tells the three apart: with `Option[FiniteDuration] = Some(30.seconds)`, a
  missing key is the default, a `null` is `None`, and a value is itself.
- **A type that contains itself** has an `implicit lazy val`, and the decoder of a field is taken by
  name. Decoding recurses as deep as the tree goes, which Psi and `cfg-yaml` limit and `cfg-hocon`, for
  trusted input only, does not.

- **A map that is missing is an error**, `database` and not its fields, even where every field has a default: what
  to do without it is said where it is a field, by `.or(…)` or an `Option`.
- **An unknown key's error names those there are**, "database.prot is not a known key, at …; the map takes
  host, port, user", and comes after the errors of the fields.

## 7. Combinators

- `map(f)`, for an `f` that cannot fail, and `emap(f)`, `f` giving `Either[String, B]`, whose message is
  the error's.
- `attempt(f)`, for the many constructors that throw, `attempt(java.net.URI.create)`: a non-fatal
  exception is an error, its message kept unless the value is a secret. Nowhere else is an exception
  caught: one thrown in `map` is a fault of the program's, and goes on up.
- `orElse(other)`, whose error, where both fail, holds what each said, and what both said, a key that is
  missing, once.

`Decoder[Int]` is the decoder in scope, to start from: `Decoder[Int].map(…)`.

There is no `flatMap`: a monad whose `zip` collects errors and whose `flatMap` does not is two
behaviours under one name. Where what is read chooses how the rest is read, the classes of a sealed
trait for one, a program writes the decoder itself: `apply` is given the node, looks at a key of it, and
calls the decoder of the class. Where that one is `strict`, the key is unknown to it, so it is given the
map without it: `map - "type"`.

## 8. What it leaves out

- **Writing**, §1.
- **Sealed traits**, and any meaning of a tag (§6, §4).
- **Validation** beyond a value of its own: `emap` on an object checks its fields against one another.
- **A schema**, one document of what a config may hold. The names of fields are a start towards one,
  nothing more.

## 9. Questions before coding

All settled in session 1, and written where they belong:

1. Does a default stand for a `null`? No, a `null` is an error for any decoder but an `Option`'s (§6). The
   cost: a file cannot unset what an earlier one set and get the default back.
2. Which words are a `Boolean`? `true` and `false` (§4). The cost falls on those coming from HOCON.
3. Are unknown keys ignored? The program chooses, by `strict` (§6).
4. How does a program using HOCON choose among the classes of a sealed trait? By a decoder of its own;
   tags are ignored with any loader (§7).
5. Is there a `Secret[A]`? Yes, in the first release (§3).
6. Is it called from Java, as Psi is? Not promised in the first release.
7. Does a derived decoder use the default values of the case class? Yes (§6), where circe's `semiauto`
   does not: someone who writes a default in a class of settings means it.

## 10. Steps

One PR each, green on `./test.sh` with 100% coverage, unpublished (`publish / skip := true`) until the last.

1. The module on both platforms, `Decoder`, the errors, secrets in them.
2. Scalars (§4), `Option` and collections (§5).
3. Objects by hand and `strict` (§6), combinators (§7), `Secret` (§3).
4. Derivation (§6), default values included, on 2.13 and 3 in one PR, one set of tests for both.
5. `java.time`, the docs, `AGENTS.md`.
6. The release, when the user says: `publish / skip` goes, and the exclusion from unidoc; `docs/compatibility.md`
   and the table of `docs/README.md` list the artifact, and the notes that it is not published go from there and from
   `docs/decoder.md`.

Every artifact has one version (`plan.md`, "Towards 1.0"), so once published this one reaches 1.0 with
the rest, however new it is then. If it is not trusted by that time, it stays unpublished until it is.

## 11. Decision log

### Session 1 — 2026-12-31

- **The name.** The user asked between `cfg-map` and `cfg-mapper`. `Map` is a kind of node here, and a
  mapper suggests both directions, so I proposed `cfg-decoder`, the word `format.md` already uses for
  what converts types, with `cfg-codec` if objects were to be written back. The user: reading only,
  `cfg-decoder`.
- **`cfg-schema`**, removed on 2026-11-08 (#137), had a `Decoder` on Cats and izumi-reflect. Kept from
  it: errors collected, `null` as `None`. Not kept: both dependencies; numbers read by whatever the JVM
  accepts; exceptions held in errors, their messages quoting the value; a `null` in a map dropped.
- **Absence** (§2). I first argued that a decoder has to take an `INone`, unlike Psi's. Writing it down
  showed that an `INone` could not say where it was missing from, hence a second method, `missing`, given
  the container's location. The user then gave `INone` that location itself (#304), which left one
  method.
- **Unknown keys** (§6). I proposed ignoring them, with `exact` to refuse them. The user: it is for the
  program to choose, by a property given where the decoder is built, its name left open. I took circe's
  `strict`.
- **Derivation** (§6) is in the module, which I had left for a later release: the user expects objects
  to be decoded as circe's `semiauto` does it. What is built by hand stays, being what a derived
  decoder is made of.
- **Tags are ignored** (§4), the user's call. `Decoder.tagged`, which I had proposed for sealed traits, is
  gone, and nothing stands in for it.
- **The rest of §9**: the user took `strict` and every recommendation, the default values of a case class
  among them.

### Session 2 — 2027-01-01

- **Step 1 coded**: `Decoder`, with `decode`, `refuse` and `fail`; the errors `Missing`, `Unexpected`,
  `Failed` and `FailedOnSecret`, the last two named as Psi's are.
- **The search for a secret is bounded** (§3), which writing it showed to be needed: visiting every node
  below the one refused may never end.
- **`INone` and `INull` are no longer `NodeError`s.** The user asked whether anything used that, and nothing
  did: the decoder wraps them in `Missing` and `Unexpected`, which say what was expected. A `null` is a value to an
  `Option`, and a missing key one to a field with a default, so it is the reader that makes an error of them.
- **Step 2 coded**: scalars, `Option`, sequences and maps, found with nothing imported. Settled in coding it: the
  numbers of the limits, a fraction of a unit, `Inf`, and ranges in the messages (§4).
- **Step 3 coded**: `Decoder.of`, `Decoder.field`, `Fields`, `strict`, the combinators, `Secret`. Settled in coding it:
  a `Secret` marks the node it gives its decoder; `Secret.value` is the program's to answer for (§3); a missing
  map is an error whatever the defaults in it (§6); `orElse` says a thing once (§7).
- **Step 4 coded**: `semiauto.deriveDecoder`, a macro on each version, the one on 3 over a `Mirror`. What
  both write is a list of `Decoder.field`, and `internal.Derived`, which makes the decoder of it, is theirs alone.
- **Step 5 coded**: `java.time` (§4) and the docs. The release is a step of its own, the user having put it off.
- **`DecodingError.reason`**, and `DecodingErrors` made of the errors given, after trying the module in a program that
  shows the place of an error itself: it had only the `message`, with the path and the place in it, and had to
  match on every error to say the rest in its own words. The messages of the errors here are as they were.
- **A review** found a `ZoneId` of many segments overflowing the stack in a regular expression, `1e-2147483648` as a
  `BigDecimal` throwing, and an offset with seconds refused. And `1e5` in HOCON is `100000`, an `Int`, which these
  notes had as `100000.0`.

### Session 3 — 2027-01-02

- **The module is published** (step 6 of §10), at the user's word, after it was tried in a program that reads its
  parameters with it. It has the version of the other artifacts, so it reaches 1.0 with them, and the promise of
  `docs/compatibility.md` holds for it then.
- **A field of a literal type** asks for the decoder of that type on both versions: on 3 `version: 1` took the
  `Decoder[Int]`, one of `1` in scope passed over, and read a `2` into it. Found by an external review.
- **`Decoder` stays a plain trait**, no function `Node => Either[DecodingErrors, A]`: on 2.13 an implicit decoder would
  then be an implicit conversion from `Node`.
