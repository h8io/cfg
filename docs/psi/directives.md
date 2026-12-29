# Psi: directives

```scala mdoc:invisible
import h8io.cfg.impl.psi.Psi
import h8io.cfg.pages.Example
```

A directive is `#name(arguments)`, or `#name` with none: a call the loader makes where it stands, which gives a value,
or marked with a `*`, `#name(arguments)*`, the fields of a map among fields or the elements of a sequence among
elements; in quotes, `{#name(arguments)}` puts what it gives in the string ([in a string](#in-a-string)). Psi has
six [built in](#built-in-directives), and a program can [add its own](extending.md) or turn one off. An argument is
any value a field can have, a substitution included ([arguments](#arguments)). Where a directive stands decides what
it may give, as for a substitution: [injections](substitutions.md#injections) say how.

## Arguments

Positional arguments come first, then named ones, written as fields are: `name: value`, or `name { … }` for a block.
An argument is any value a field can have: a scalar, `null`, a string in quotes, `"""…"""` included, a block, a
sequence, a tag, another call, a substitution.

- A scalar reaches the handler as a string, as everywhere in Psi: `2` and `"2"` arrive the same. Unquoted, it ends at
  a `)` as at a `,`.
- A `*` at the top of an argument is an error, `#d($a*)`: the arguments have no fields or elements of their own to
  inject into. Inside a block or a sequence an argument holds, a `*` is what it is anywhere, `#d([$a*, b])`.
- A call in an argument is made first, and the outer call is given what it gave.
- A handler reads what it is given, and reports what it cannot take: `#env(name: [a])` is an error of `#env`'s.

**A call with a substitution among its arguments is late**: directives are made while the source is read, before
anything merges, and what a substitution refers to exists only once everything has merged. Such a call is made then,
as a substitution standing where it stands would be resolved:

- Its arguments are resolved first, and each is given as found, a map or a sequence as well as a scalar. An optional
  substitution that finds nothing gives no argument, so that the parameter is as if left out.
- What it gives is placed as an early call's is, at a key, injected with a `*`, or in a string; and everything said of
  a substitution there holds of it: a merge with it, and a lookup through it, wait for it, and a cycle through its
  arguments is a [cycle of substitutions](substitutions.md).
- It is made once where it stands, and a substitution of it copies what it gave.
- Its errors, and those of a source it reads, come with the substitutions', after every error of syntax.
- Among the fields of the root it is an error: it would be an injection that refers to the tree it builds.
- A call in its arguments is late too when what that call gave holds a substitution, or is late itself.

Every directive may be late, `#include` included: `#include(file: "{$env}.psi")*` reads the file the config names.

```scala mdoc:passthrough
Example.psi(
  """
db {
  name: orders
  user: #env("{$db.prefix}_USER", default: $db.name)
  password: #env("{$db.prefix}_PASSWORD", optional: true)
  prefix: ORDERS
}
""",
  Psi.builder.withEnvironment(Map("ORDERS_USER" -> "app")).build.toOption.get)
```

## In a string

Inside `"…"` and `"""…"""`, `{#name(arguments)}` puts what the call gives in the string, as `{$path}` puts what a
substitution finds: `"{#env(HOME)}/logs"` needs no key to hold the variable.

- What it gives must be a value: a block, a sequence or `null` is an error at the call, unless it is formatted. A call
  that gives nothing, `optional: true` with nothing set, reads as the empty string.
- A [formatter](substitutions.md#formatters) after it, `{#name(arguments); f(…)}`, turns whatever it gives into text,
  as after a path: `"{#yaml(file: hosts); join(",")}"` joins the hosts a YAML file lists. A call that gives nothing
  calls no formatter.
- Its arguments are read as outside quotes, so a `"` or a `}` inside a string argument closes neither the string nor
  the call: `"{#env(name: "HOME")}/logs"` is one string. A call left open at the end of the string is an error.
- It is part of a string, never an injection: `{#d*}` is an error, with a formatter or without. Outside quotes a call
  is never part of a word: `x{#d}` is an error, and `x#d` is text.
- `\{#` is the text `{#`, which a Mustache or a Jinja template in `"…"` needs, `{{#if}}` written `{\{#if}}`; a raw
  string, `'…'` or `'''…'''`, takes it as written.

```scala mdoc:passthrough
Example.psi(
  """
logs: "{#env(LOG_DIR, default: "/var/log")}/orders"
home: "{#prop("user.home", optional: true)}/.orders"
hosts: "{#prop("db.hosts", default: [db1, db2]); join(",")}"
template: '{{#if user}}hi{{/if}}'
""",
  Psi.builder.withSystemProperties(Map.empty).withEnvironment(Map("LOG_DIR" -> "/srv/log")).build.toOption.get)
```

## Built-in directives

Psi has six directives of its own, each named below:

| Directive | Gives | In JavaScript | `disableReading` |
|---|---|---|---|
| [`#include`](#including-other-sources) | another Psi source: its fields among fields, a block as a value | not there | disables it |
| [`#text`](#a-file-as-a-value) | a file's text, as it is, as one scalar | not there | disables it |
| [`#base64`](#a-file-in-base64) | a file's bytes in Base64, as one scalar | not there | disables it |
| [`#prop`](#values-set-at-launch) | a system property, or a block of those under its name | from `withSystemProperties` | leaves it |
| [`#env`](#values-set-at-launch) | an environment variable | from `withEnvironment` | leaves it |
| [`#now`](#the-current-time) | the moment of the load, in ISO 8601 | not there | leaves it |

Their names are fixed: a program cannot register a directive of its own under one, so that a source means the same
whichever loader reads it, and where one is not there, in JavaScript, a call of it is an unknown directive, its name
still reserved. A loader turns any of them off with `disableDirective(name)`, and those that read, with every read a
directive makes through its context, with `disableReading` ([Loading](api.md#building-a-loader)).

### Including other sources

`#include` reads another Psi source where it stands. Among fields, marked, `#include(file: "x")*`, it merges the
source's fields into the block, so the fields after it override them; as a value it makes the source a block.

| Argument | Reads |
|---|---|
| `file: "conf.d/db"` | a file, relative to the source that includes it |
| `resource: "defaults"` | a resource on the program's class path |
| `url: "https://…"` | a URL |
| `optional: true` | nothing when the target is not there, rather than an error |

A `file` or `resource` with no extension is looked for as `.Ψ`, `.ψ` and `.psi`, in that order. A URL that takes
more than 10 seconds to connect, or 30 to send its next bytes, is an error. Every include is read again, so the
[limits on reading](errors.md#limits) count it each time.

```scala mdoc:invisible
// Writes the two files of the example below, and loads the second
val included = {
  val dir = java.nio.file.Files.createTempDirectory("psi")
  def write(name: String, text: String) = java.nio.file.Files.write(dir.resolve(name), text.getBytes("UTF-8"))
  write("defaults.psi", "server { host: localhost, port: 8080 }\nlog.level: INFO\n")
  write("app.psi", "#include(file: \"defaults\")*\nserver.port: 9090\n#include(file: \"local\", optional: true)*\n")
  Psi(dir.resolve("app.psi").toUri.toURL).fold(_.message, _.toString)
}
```

With `defaults.psi`:

```
server { host: localhost, port: 8080 }
log.level: INFO
```

and no `local.psi` next to it,

```
#include(file: "defaults")*
server.port: 9090
#include(file: "local", optional: true)*
```

```scala mdoc:passthrough
println("loads as\n\n```\n" + included.trim + "\n```")
```

### A file as a value

`#text` reads a file where it stands and gives its whole text as one scalar: a certificate, a query, a template, or a
password a container is given as a file, `/run/secrets/…`, as Docker and Kubernetes advise rather than an environment
variable.

- The target is written as `#include`'s: `file`, `resource` or `url`, and `optional`. No extension is looked for:
  `file: motd` reads `motd`.
- The text is the file's as it is, decoded as UTF-8: a final line break stays, and so does `\r\n`. A byte order mark
  at the start is skipped, as in a Psi source. A file that is not UTF-8 is an error, optional or not.
- It gives a string with no tag, and is a secret only when marked: `!#text(…)`, as `!#env(…)`.
- It stands where any call does: as a value, in a string, `"Bearer {#text(file: token)}"`, early or late.

```scala mdoc:invisible
// Writes the files of the example below, and loads the Psi one
val texts = {
  val dir = java.nio.file.Files.createTempDirectory("psi")
  def write(name: String, text: String) = java.nio.file.Files.write(dir.resolve(name), text.getBytes("UTF-8"))
  write("query.sql", "SELECT id, name\nFROM users\n")
  write("db_password", "s3cr3t\n")
  write(
    "app.psi",
    "query: #text(file: query.sql)\npassword: !#text(file: db_password)\n" +
      "motd: #text(file: motd, optional: true)\n")
  Psi(dir.resolve("app.psi").toUri.toURL).fold(_.message, _.toString)
}
```

With `query.sql` and `db_password` next to it, each ending in a line break, and no `motd`,

```
query: #text(file: query.sql)
password: !#text(file: db_password)
motd: #text(file: motd, optional: true)
```

```scala mdoc:passthrough
println("loads as\n\n```\n" + texts.trim + "\n```")
```

A password written by `echo` keeps its line break: [caveats](caveats.md#text-keeps-the-final-line-break) say what to
do about it.

### A file in Base64

`#base64` reads a file where it stands, any file, and gives its bytes in Base64 as one scalar: a keystore, `.p12` or
`.jks`, a certificate in DER, a key, anything a program decodes back to bytes.

- The target is written as `#include`'s: `file`, `resource` or `url`, and `optional`. No extension is looked for.
- The bytes are taken as they are, a byte order mark included, and written in the standard alphabet, `+` and `/`,
  padded with `=`, on one line: what Java's `Base64.getDecoder`, JavaScript's `atob` and `base64 -d` read. An empty
  file gives the empty string.
- It gives a string with no tag, and is a secret only when marked: `!#base64(…)`, as what such a file holds usually is.
- It stands where any call does: as a value, in a string, early or late.

```scala mdoc:invisible
// Writes the file of the example below, and loads the Psi one
val encoded = {
  val dir = java.nio.file.Files.createTempDirectory("psi")
  java.nio.file.Files.write(dir.resolve("store.p12"), Array(0x30, 0x82, 0x0a, 0xff, 0x02, 0x01, 0x03).map(_.toByte))
  java.nio.file.Files.write(
    dir.resolve("app.psi"),
    "keystore: !#base64(file: store.p12)\ntrust: #base64(file: trust.p12, optional: true)\n".getBytes("UTF-8"))
  Psi(dir.resolve("app.psi").toUri.toURL).fold(_.message, _.toString)
}
```

With `store.p12` next to it, and no `trust.p12`,

```
keystore: !#base64(file: store.p12)
trust: #base64(file: trust.p12, optional: true)
```

```scala mdoc:passthrough
println("loads as\n\n```\n" + encoded.trim + "\n```")
```

the keystore written `!"***"`, being a secret; the program reads it as `MIIK/wIBAw==` and decodes it.

### Values set at launch

Nothing set at launch reaches a source on its own: no system property overrides a value, and the environment is not
read. A source takes such a value where it says so:

| Call | Gives |
|---|---|
| `#prop("db.host")` | the system property `db.host`; a name with a dot is quoted |
| `#prop(java)` | with no property `java`, a block of every property under `java.`: `version`, `vm { name, … }` |
| `#env(HOME)` | the environment variable `HOME` |
| `…, default: localhost` | the default when it is not set |
| `…, optional: true` | nothing when it is not set, so that the field is left out |

Nothing read is a secret of itself: a password read from the environment is marked where it is read,
`password: !#env(DB_PASSWORD)` ([secrets](secrets.md)).

A value not set is an error otherwise. Left out, a field written with `:` leaves an earlier definition of its key
standing, which makes a default of its own; one written with `:=` drops it all the same
([caveats](caveats.md#a--drops-what-stood-there-even-for-nothing)). With `-Ddb.host=db.prod`, and no `DB_PORT` in the environment:

```scala mdoc:passthrough
Example.psi(
  """
db {
  host: localhost
  host: #prop("db.host", optional: true)
  port: #env(DB_PORT, default: 5432)
  url: "{$db.host}:{$db.port}"
}
""",
  Psi.builder.withSystemProperties(Map("db.host" -> "db.prod")).withEnvironment(Map.empty).build.toOption.get)
```

### The current time

`#now` gives the moment of the load, one for all of it, in ISO 8601: a time to stamp a run with, `started: #now`, or to put in a
name, `"report-{#now(UTC)}.csv"`.

- It is written with its offset, always, and to the millisecond, three digits always: `2026-12-18T14:05:03.123+03:00`,
  `Z` for UTC.
- `zone`, optional, is where the moment is written: an IANA name, `Europe/Moscow`, `UTC` or `Z`, or an offset,
  `+05:30`. With none it is the local zone, the system's. An abbreviation, `MSK` or `EST`, names no zone, being
  ambiguous, and is an error, as a zone not known is.
- The clock is read once a load, after the sources the loader is given are read and before any directive runs: every
  `#now` of one load gives one moment, in every source, early or late.
- It gives a string with no tag, and stands where any call does. `withClock` on the builder gives it another clock
  than the system's, which a test fixes the moment with ([Loading](api.md#building-a-loader)).
- It is the JVM's alone: in JavaScript its name is reserved.

```scala mdoc:invisible
// Loads the example below with a clock fixed at a moment, in Moscow
val now = {
  val clock = java.time.Clock.fixed(
    java.time.Instant.parse("2026-12-18T11:05:03.123Z"), java.time.ZoneId.of("Europe/Moscow"))
  Psi.builder.withClock(clock).build.toOption.get.parse(
    "app.psi",
    "started: #now\nutc: #now(UTC)\ntokyo: #now(zone: \"Asia/Tokyo\")\nreport: \"report-{#now(\"+05:30\")}.csv\"\n"
  ).fold(_.message, _.toString)
}
```

With the clock at 14:05:03.123 in Moscow,

```
started: #now
utc: #now(UTC)
tokyo: #now(zone: "Asia/Tokyo")
report: "report-{#now("+05:30")}.csv"
```

```scala mdoc:passthrough
println("loads as\n\n```\n" + now.trim + "\n```")
```

The local zone of a container is usually UTC, and a time does not go into a file name on Windows:
[caveats](caveats.md#the-local-zone-of-a-container-is-utc).

## Importing YAML and HOCON

Two modules of their own give a loader directives that read a YAML or a HOCON file where they stand, as `#include`
reads a Psi one: `cfg-psi-yaml` and `cfg-psi-hocon`. Each is registered under the name the files call it by:

```scala
libraryDependencies += "io.h8" %% "cfg-psi-yaml" % "@VERSION@"

val loader = Psi.builder.withDirective("yaml", h8io.cfg.impl.psi.yaml.YAML).build
```

- The target is written as `#include`'s: `file`, `resource` or `url`, and `optional`. A file or a resource with no
  extension is looked for as `.yaml` and then `.yml` by `#yaml`, as `.conf`, `.json` and `.properties` by `#hocon`,
  the first found read.
- What it gives is the file's whole tree, every value a string. A YAML file may hold any node at its root, a sequence
  or a single value as well as a mapping, and keeps the tags written in it.
- A HOCON file is resolved on its own: its substitutions inside it, with no system property, no environment variable
  and no `reference.conf` reaching it. A value set at launch comes in by `#prop` and `#env` only, as everywhere in Psi.
- A YAML file's keys come in the order written in it. A HOCON file's come in no fixed order, Typesafe Config keeping
  none ([merging](merging.md)).
- Psi's substitutions refer to what an import gives as to anything else, once it is merged; they do not reach into the
  file while it is read.
- A file that cannot be read or parsed is the directive's error, with what the reader said of it.
- A YAML file is read under the [limits on reading](errors.md#limits). A HOCON file, and what it includes, Typesafe
  Config reads itself, past them, and with no limit on how deep it goes: import HOCON you trust.

```scala mdoc:invisible
// Writes the files of the example below, and loads the Psi one
val imported = {
  val dir = java.nio.file.Files.createTempDirectory("psi")
  def write(name: String, text: String) = java.nio.file.Files.write(dir.resolve(name), text.getBytes("UTF-8"))
  write("db.yaml", "host: localhost\nport: !int 5432\n")
  write("hosts.yaml", "- a.example\n- b.example\n")
  write("cache.conf", "size: 100\nttl: ${size}s\n")
  write("app.psi", "db: #yaml(file: db)\nhosts: #yaml(file: hosts)\ncache: #hocon(file: cache)\ndb.host: db.prod\n")
  Psi.builder
    .withDirective("yaml", h8io.cfg.impl.psi.yaml.YAML)
    .withDirective("hocon", h8io.cfg.impl.psi.hocon.HOCON)
    .build
    .flatMap(_(dir.resolve("app.psi").toUri.toURL))
    .fold(e => e.toString, _.toString)
}
```

With `db.yaml` holding `host: localhost` and `port: !int 5432`, `hosts.yaml` the list `- a.example` and
`- b.example`, and `cache.conf` holding `size: 100` and `ttl: ${size}s`:

```
db: #yaml(file: db)
hosts: #yaml(file: hosts)
cache: #hocon(file: cache)
db.host: db.prod
```

```scala mdoc:passthrough
println("loads as\n\n```\n" + imported.trim + "\n```")
```
