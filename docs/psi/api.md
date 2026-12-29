# Psi: loading

How a program loads [Psi](README.md), reads what it loaded or what went wrong, and builds a loader of its own. Adding
directives and transformers is [Extending](extending.md).

```scala
libraryDependencies += "io.h8" %% "cfg-psi" % "@VERSION@"
```

## Loading

`Psi(urls*)` loads the sources at URLs and merges them in order, and `Psi.parse(name, text)` loads a source held as a
string, `name` naming it in locations. Either gives the tree, an `h8io.cfg.Node.IMap`, read [as any other
loader's](../tree.md), or `PsiErrors`, every error found: nothing is thrown for anything a source holds. A URL, given
or included, that takes more than 10 seconds to connect or 30 to send its next bytes is unreadable, an error; a load
reads at most 10 000 000 bytes, every read counted, for at most 60 seconds.

```scala mdoc:silent
import h8io.cfg.Node
import h8io.cfg.impl.psi.*

val loaded = Psi.parse("app.psi", "server { host: localhost, port: 8080 }")
```

### In JavaScript

`cfg-psi` is built for Scala.js too (`"io.h8" %%% "cfg-psi"`), where no URL is read: `Psi.parse`, `Psi.check` and
`Psi.builder` are there, with directives and transformers of a program's own; `Psi(urls*)`, `Psi.standard()`,
`Psi.withReferences`, the URL methods of `DirectiveContext` and `Target` are not. Neither are `#include`, `#text`, `#base64` and `#now`, JavaScript
having no `java.time` for the last: a call to any is an unknown directive, and their names stay reserved, so that a source means the same wherever it is loaded. `#prop`
and `#env` read what `withSystemProperties` and `withEnvironment` give, JavaScript having almost no system properties
and no environment of its own. A character an error points at is written by its code alone, `U+00A0`, with no name.

A program in JavaScript itself takes the npm package `@h8io/psi`, of the same version, with its declarations for
TypeScript: `parse` gives plain JavaScript, `parseNode` nodes with their tags and locations, a load throws `PsiErrors`,
and `loader({ directives, transformers, … })` takes handlers written in JavaScript. Its README is the guide.

### In Java

There is no Java edition: a Java program calls `cfg-psi` itself, `Psi(urls*)` taking Java's varargs. How Scala's
types look from Java, and a directive and a transformer written in it, is [From Java](java.md).

### From the class path

A program that names no source loads its configuration as Typesafe Config's `ConfigFactory.load()` does, from the
class path, with Psi's extensions. `Psi.standard()` reads every `reference` on the class path, the defaults each
library ships, then over them `application`, the program's own; `Psi.withReferences(urls*)` reads the references, then
the sources at `urls` over them, for a program whose configuration is a file. `Psi()` with no URL reads nothing.

- `application` is looked for as `#include(resource: application)` does: `.Ψ`, `.ψ` and `.psi`, the first found
  read. With none, the references are loaded alone.
- `reference` is every copy on the class path, of every extension: each `reference.Ψ` over each `reference.ψ`, and
  those over each `reference.psi`, the copies of one name in the order of the class path.
- They are the sources of one load, merged in that order and resolved together: a reference refers to what the
  application sets, as the application to what a reference sets.
- No system property chooses the file, as `config.file` does in Typesafe Config: a program that takes one reads it
  itself, and passes the URL to `withReferences`.
- A reference is read by the loader that loads, with its directives and its limits.

### Locations

A node's `location` is a `PsiLocation`: a source, line and column, or for a value a substitution put somewhere, both
where it stands and where it came from.

```scala mdoc
for (root <- loaded)
  root("server") match {
    case server: Node.IMap[?] =>
      server("port") match {
        case port: Node.IScalar[?] => println(port.value + " at " + port.location.description)
        case other => println(other)
      }
    case other => println(other)
  }
```

### Secrets

A value the source marked [secret](secrets.md) is read as any scalar, `Node.IScalar(_, _, value, _)` matching it and
`value` giving its text: a program does not need to know it is one. What hides it is the tree: a secret's `toString`
shows `***` for it, the tree's writes it `!"***"`, and neither it nor a map or a sequence Psi loads is a case class, so
that nothing printing a `Product` field by field shows it either. Its class, `Node.IScalar.Secret`, is for a handler giving a secret of its own
([Extending](extending.md)).

## Errors

`PsiErrors.errors` holds the errors, each a `PsiError` with a `location`, a `message` saying what is wrong and
naming what was found, and a `hint` saying what to do, when there is one. The texts are for people and may change in any
release. `PsiErrors.message`, and its `toString`, is the report, the errors grouped by source.

From 1.0 on, those three members are what stays compatible. Each error is a case class, and a program may match on it,
but which errors there are, and the fields of each, may change in any release: `PsiError` is not sealed, so give such a
match a case for the rest, which the compiler does not ask for. The same holds of the errors a built-in directive fails
with, carried by `DirectiveFailed`, of which `message` and `hint` are kept, and of `PsiBuildError`, of which `message` is.

```scala mdoc
Psi.parse("app.psi", "a = 1").left.map(_.errors)
Psi.parse("app.psi", "a = 1").left.foreach(errors => println(errors.message))
```

### Checking a source

`Psi.check(name, text)` gives the errors in the syntax of a source held as a string, what lexing and parsing find in
it, in the order of their lines and columns, and nothing when there are none: a check of a source as it is being
written, for an editor or a linter. Nothing is read, no directive runs and no substitution is resolved, so it is cheap
and safe on any input, and the errors those would find, a missing include or a substitution that finds nothing, are
left to `parse`. A loader's own `check` knows its transformers, calls each transformer with its
arguments, the first of its two steps ([Extending](extending.md#transformers)), which reports what it refuses with the
errors of the syntax, and checks the types of each formatter's chain; `Psi`'s reports them as `UnknownTransformer`,
which a tool that does not know the loader may pass over.

```scala mdoc
Psi.check("app.psi", "a: 1\nb:c\nd: $nowhere")
```

## Building a loader

`Psi` is the loader with nothing added. A builder makes another:

| Method | What it does |
|---|---|
| `withSystemProperties(map)` | gives `#prop` the properties of `map` rather than `sys.props` |
| `withEnvironment(map)` | gives `#env` the variables of `map` rather than `sys.env` |
| `withClock(clock)` | gives `#now` a `java.time.Clock` rather than the system's, read once a load, its zone the one `#now` writes in when the call names none: a test fixes the moment through it; the JVM's alone |
| `disableReading` | turns reading off for good, as a loader for input it does not trust needs: `#include`, `#text` and `#base64` are disabled, and no directive reads through its context, `#yaml` and `#hocon` included; what the loader is given itself, `apply(urls*)` and the class path, is read as before |
| `disableDirective(name)` | turns a directive off for good, as a loader for input it does not trust turns off `env` |
| `withDepthLimit(n)` | limits depth to `n` rather than 128: lower for a thread with a smaller stack than the JVM's default, higher only on a larger one, since a load deeper than its thread's stack holds overflows it |
| `withReadLimit(bytes, time)` | limits reading the sources of a load, every read counted, rather than to 10 000 000 bytes and 60 seconds; `time` a `FiniteDuration` |
| `withSizeLimit(nodes, characters)` | limits what a load adds to its sources, the nodes grafts copy and directives' fragments bring and the characters concatenations build, rather than to 1 000 000 and 10 000 000: about 350 000 nodes fill a 64 MB heap |
| `withDirective(name, directive)` | adds a directive of its own, called `#name` ([Extending](extending.md#directives)) |
| `withTransformer(name, transformer)` | adds a transformer of its own, a link of a formatter, called `{$path; name(…)}` or `{#call(…); name(…)}` in quotes, or `"""; name(…)` on a block ([Extending](extending.md#transformers)) |
| `withDefaultDecoder(decoder)` | adds the default decoder of the type it gives, put before a formatter whose first link takes that type ([Extending](extending.md#transformers)) |
| `withDefaultEncoder(encoder)` | adds the default encoder of the type it takes, put after a formatter whose last link gives that type ([Extending](extending.md#transformers)) |

`build` gives the `PsiLoader`, with `apply(urls*)`, `parse(name, text)` and `check(name, text)` as `Psi` has, or every error of its
configuration at once: a name registered twice, the built-in directives `include`, `text`, `base64`, `prop`, `env` and `now` and the built-in
transformer `join` included,
a disabled name registered, a parameter declared twice, a second default of a type, the built-in decoder of `String`
included, a default declaring a parameter or refusing to be called with none, a depth limit
below 1, a size or read limit below 0. Each is a `PsiBuildError`, its `message` saying what is wrong.

```scala mdoc:silent
val untrusted = Psi.builder.disableReading.disableDirective("env").withSystemProperties(Map.empty).build
```

```scala mdoc
untrusted.map(_.parse("input", "#include(file: \"/etc/passwd\")*\nkey: #text(file: \"id_rsa\")").left.map(_.message))
```
