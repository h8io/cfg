# cfg-decoder — design notes

Working document for a module that turns a config tree into the program's own types: a `Node` into an
`Int`, a `List[String]`, a case class.

**Status:** a draft, nothing coded. §1 lists what is decided; §§2–8 are proposals until the user
settles them; §9 lists the questions to answer before coding, each with a recommendation. As in
[`format.md`](format.md), a decision is recorded in its section and logged in §11, so that a question
already argued through is not reopened.

## 1. Decisions already taken

| Decision | Value |
|---|---|
| Artifact | `cfg-decoder` |
| Direction | Reading only, `Node` to `A`; nothing writes an `A` back as a `Node` |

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

  /** Decodes a node that is there, a null included. */
  def apply(node: Node.Some): Either[DecodingErrors, A]

  /** What a key that is missing from the map at `in` gives: an error, unless the decoder has a value for it. */
  def missing(node: Node.None, in: Location): Either[DecodingErrors, A] =
    Left(DecodingErrors(Missing(node, in)))
}
```

- **Two methods, for a node and for its absence.** `Option[Int]` has to give `None` for a key that is
  not there, so absence has to reach the decoder. One method taking any `Node` would do that too, but
  `INone` carries only its `Id`, not the container it was missing from, so the error could not say
  where: only what looked the key up knows the map. Every other decoder writes `apply` alone, as a
  lambda, and never sees an `INone`.
- **Every combinator forwards both**, `map` included: an `Option[Int]` mapped is still given for a
  missing key. A test holds each of them to it.
- **Invariant in `A`.** Were it covariant, a `Decoder[Some[Int]]` in scope would do for an
  `Option[Int]`, and implicit resolution would choose between them by rules nobody remembers.
- **Not Psi's `Decoder`.** `h8io.cfg.impl.psi.Decoder[O]` is a link of a formatter's chain: it has
  parameters, a `Type` from `h8io.reflect`, one error with no place of its own, and nothing for a key
  that is missing. The two share a name and meet only in a program that writes both, which renames one
  as it imports it: `import h8io.cfg.decoder.{Decoder as NodeDecoder}`.

`Decoder.decode[A](node)` is the way in. `Psi.parse` gives an `Either` and `cfg-yaml` and `cfg-hocon` a
tree or an exception, so:

```scala
val config: Either[CfgError, Config] = Psi(url).flatMap(Decoder.decode[Config](_))
val config: Either[CfgError, Config] = Decoder.decode[Config](YAML(url))
```

## 3. Errors

`DecodingErrors` is a non-empty list and a `CfgError`, as `PsiErrors` is; there is no Cats here either.
A `DecodingError` is a `NodeError`, with a `location` and a `message`, not sealed, and promising those
alone from 1.0 on, as `PsiError` does (`format.md` §12).

- **All of them at once.** The fields of an object and the elements of a sequence are decoded each on
  its own, and their errors joined: `{port: abc}` for a `host` and a `port` gives two.
- **One mistake, one error.** A `database` that is missing is one error, not one for each of its
  fields.
- **Each says which path and where**: `database.port` is not an `Int`, at the place of the value; for a
  key that is missing, the place of the map it is missing from.
- **A path is not written by `Id.path`** for a tree from an untrusted source, which recurses
  (`AGENTS.md`, on Psi); Psi's `Message.path` is private to it. Either `Id.path` stops recursing, which
  is better for everyone, or the module has its own.

### Secrets

A decoder reads a secret's value as any other's, and must not show it in an error: that would undo the
`!` the author wrote.

- **The JVM's exceptions quote what they were given**: `Integer.parseInt("hunter2")` says `For input
  string: "hunter2"`. No error holds such an exception or its message; a built-in decoder says what it
  expected.
- **A program's own message may quote it too**, `emap(s => Left(s + " is no URL"))`. As in Psi
  (`format.md` §11), what a function of the program says of a secret, or of a map or a sequence holding
  one, is not kept: the error says that the value at this path was refused, and no more.
- **Past the decoder it is the program's.** A `password: String` in a case class is printed by its
  `toString`. §9 item 5.

## 4. Scalars

A scalar is the text written, so what counts as an `Int` is decided here, and should not be whatever
the platform's parser accepts. What the JVM's accept, checked on JDK 25:

| Text | Gives |
|---|---|
| `1d`, `0x1p3`, `" 1 "` as a `Double` | `1.0`, `8.0`, `1.0` |
| `1e400` as a `Double`, `1e50` as a `Float` | `Infinity` |
| `٣`, an Arabic digit, as an `Int` | `3` |
| a million digits as a `BigInteger` | the number, after 9.5 s |

Proposed:

- **Integers**, `Byte` to `Long` and `BigInt`: an optional sign and ASCII digits, in range. Not `1e3`,
  not `0x10`. HOCON's `1e5` reaches us as `100000.0` (`format.md` §1) and is refused with it.
- **`Double`, `Float`, `BigDecimal`**: an optional sign, digits, a fraction, an exponent. A finite text
  that overflows to `Infinity` is an error, not a value.
- **Length is limited** for `BigInt` and `BigDecimal`, whose parsing is worse than linear, and so is the
  exponent of a `BigDecimal`: `1e1000000000` is parsed at once and fills the memory as soon as it is
  turned into an integer.
- **`Boolean`**: `true` and `false`. §9 item 2.
- **`String`**: any scalar's text. A `null` is an error.
- **`FiniteDuration`, `Duration`**: a number and a unit, `30s`, `5 minutes`, as Scala writes them.
- **`java.time`** on the JVM only, Scala.js having none without a library.

A tag on a value is ignored by all of these: `!!int 5` in YAML carries one, and refusing the tags a
decoder does not know would refuse it.

## 5. `null`, `Option` and collections

- **`Option[A]`** is `None` for a key that is missing and for a `null`, and `Some` otherwise. A value that
  is there and wrong is an error, never `None`.
- **`Vector`, `List`, `Seq`** from a sequence, **`Map[String, A]`** from a map. A `null` in one goes to
  the decoder of its elements, so it is an error unless they are `Option`s. The removed `cfg-schema`
  dropped it from a map without a word and refused it in a sequence.
- **No value is made a sequence of one**: `hosts: a` is an error for a `List[String]`.

## 6. Objects

```scala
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
  decoder knows its keys before it reads anything, which finding unknown ones needs (below). A decoder
  written as a function of the map, `map => for { host <- …; port <- … } …`, would stop at the first
  error and know nothing of its keys.
- **`Decoder.of` is overloaded** for 1 to 22 fields. More are joined by `zip`, or, better, grouped.
- **A default belongs to the field**, not to the type, and stands for a key that is missing. It is not
  used where the value is wrong. For a `null`, §9 item 1.
- **Unknown keys are ignored**, and `exact` on the decoder refuses them. Ignoring has a cost: `prot: 5433`
  leaves `port` at 5432 with no error. Refusing by default costs more: `HOCON()` loads the system
  properties into the root, `java.version` among them, and a Psi file may hold maps that are there only
  to be substituted, so the root would nearly always be refused.
- **A type that contains itself** has an `implicit lazy val`, and the decoder of a field is taken by
  name. Decoding recurses as deep as the tree goes, which Psi and `cfg-yaml` limit and `cfg-hocon`, for
  trusted input only, does not.

The sketch above was compiled and run on 2.13.18 and 3.9.0, with its errors collected and placed as §3
says; the recursive case, `exact` and the overloads past three were not.

## 7. Combinators

- `map(f)`, for an `f` that cannot fail, and `emap(f)`, `f` giving `Either[String, B]`, whose message is
  the error's.
- `attempt(f)`, for the many constructors that throw, `attempt(java.net.URI.create)`: a non-fatal
  exception is an error, its message kept unless the value is a secret. Nowhere else is an exception
  caught: one thrown in `map` is a fault of the program's, and goes on up.
- `orElse(other)`, whose error, where both fail, holds what each said.
- `Decoder.tagged("postgres" -> …, "sqlite" -> …)`, for a sealed trait: the tag written on the value
  chooses. A tag it does not know is an error at the place of the tag, which `Tag.location` is there
  for (`format.md` §5); no tag, one at the value. HOCON has no tags: §9 item 4.

There is no `flatMap`: what is decoded choosing how the rest is decoded is what `tagged` is for, and a
monad whose `zip` collects errors and whose `flatMap` does not is two behaviours under one name.

## 8. What it leaves out

- **Writing**, §1.
- **Derivation**, for now. It is two implementations, a macro on 2.13 and a `Mirror` on 3, and a `Mirror`
  does not give a case class's default values, so 3 needs a macro as well for those. It would be built
  on §6 and only add to it, so it can come in a release after, 1.x included.
- **Validation** beyond a value of its own: `emap` on an object checks its fields against one another.
- **A schema**, one document of what a config may hold. The names of fields are a start towards one,
  nothing more.

## 9. Questions before coding

1. **Does a default stand for a `null`?** `timeout: null` over a default of 30 s: "the default" or "no
   timeout"? *Recommended: an error*, as for any decoder that is no `Option`. Giving 30 s to someone who
   wrote `null` to have none goes unnoticed; an error does not. The cost is that a file cannot unset
   what an earlier one set and get the default back.
2. **Which words are a `Boolean`?** HOCON's own `getBoolean` takes `yes`, `no`, `on` and `off` too, and
   YAML 1.2 `True` and `TRUE`, `False` and `FALSE`. `cfg-schema` took HOCON's six in any case. *Recommended: `true` and
   `false` alone*, the rest a decoder of the program's own. The cost falls on those coming from HOCON.
3. **Are unknown keys ignored?** *Recommended: yes*, with `exact` to refuse them (§6).
4. **How does a program using HOCON choose among the types of a sealed trait?** By a key, `type:
   postgres`, there being no tags. *Recommended: `tagged` alone at first*, a `Decoder.by("type")(…)`
   when someone needs it.
5. **Is there a `Secret[A]`** a program can ask for, whose `toString` is `***`? It would take a plain
   scalar as well, YAML and HOCON having no way to mark one. *Recommended: yes, in the first release*:
   without it the mark `!` ends where the case class begins, and the first `log(config)` prints the
   password.
6. **Is it called from Java**, as Psi is? *Recommended: not promised in the first release*; implicits
   and `Decoder.of` say little to Java.

## 10. Steps

One PR each, green on `./test.sh` with 100% coverage, unpublished (`publish / skip := true`) until the last.

1. The module on both platforms, `Decoder`, the errors, secrets in them.
2. Scalars (§4), `Option` and collections (§5).
3. Objects (§6), combinators (§7), `Secret` if item 5 of §9 is a yes.
4. `java.time`, the docs, the release; `docs/compatibility.md` and `AGENTS.md` list the artifact.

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
  showed that an `INone` cannot say where it was missing from, hence `missing` with the map's location.
