# AGENTS.md

Guidance for coding agents working in this repository. Claude Code and Gemini read it through `CLAUDE.md` and
`GEMINI.md`, which import it; anything specific to one agent goes in that agent's own file, everything shared goes here.

## Commands

```bash
# Compile
sbt compile

# Run all tests on 2.13 and 3.9
sbt +testFull

# Run tests for a single module (cfg, decoder and psi on each platform: cfgJVM, cfgJS, decoderJVM, …)
sbt cfgJVM/testFull
sbt cfgJS/testFull
sbt decoderJVM/testFull
sbt decoderJS/testFull
sbt hocon/testFull
sbt yaml/testFull
sbt psiJVM/testFull
sbt psiJS/testFull
sbt psiYaml/testFull
sbt psiHocon/testFull

# Run a single test class
sbt "yaml/testOnly h8io.cfg.impl.yaml.YAMLTest"

# Format source
sbt scalafmt

# Check formatting without modifying (used in CI)
sbt "scalafmtSbtCheck; +scalafmtCheckAll"

# Full CI check (format + cross-compile + coverage + docs + site)
./test.sh

# Compile the docs' `scala mdoc` blocks, into pages/target/mdoc
sbt pages/mdoc

# Render pages/target/mdoc with Docusaurus, into pages/target/site
(cd pages && npm ci && npm run build)

# Live preview; pair with `sbt "pages/mdoc --watch"`
(cd pages && npm start)
```

### Checking a change

Run commands from the repository root.

- Start with the affected module, then `sbt +testFull` for anything shared across Scala versions.
- Every PR changing `impl/psi` is green on `./test.sh`, which holds it to 100% statement and branch coverage.
- `impl/psi/jvm/src/test/resources/examples/` holds worked examples, each a directory of sources with what they load as,
  written back, in `expected.psi`, or their report in `expected.errors` (`ExamplesTest`). A change to `Render` or to a
  message updates them, and a new feature of the format gets one.
- `docs/psi/java.md` shows the code of `impl/psi/jvm/src/test/java/…/JavaTest.java`, Psi called from Java, and follows
  it. The test is Java's and JUnit's (`junit-interface`), so that no Scala source refers to it: Scala 2, compiling
  incrementally, cannot read a Java class that names types nested in a Scala `object`, `Node.IMap` among them.
  `cfg-yaml` and `cfg-hocon` have a `JavaTest` each too, for the varargs of their `apply`.
- The limits of a load (depth, nodes, characters, reading) are one object, `Limits`, made once a load and handed to
  every phase and call; no code takes a limit of its own or a default for one. A new place a source can put a value
  goes into `LimitsTest`'s matrix, which holds each limit to count there, past the default too, and to be shared.
- A change to agent instructions alone needs its links and diff checked, not the Scala tests.
- Report what was checked, and any check that could not be run.

## Working on Ψ (Psi)

Before changing `impl/psi`, read the relevant sections of `design/format.md`, the design notes: it defines the
semantics, lists what is open (§13), and logs how each decision was reached (§14), so a question already argued
through is not reopened. A change to the format is decided with the user before it is coded, and recorded there, in
its section and in §14. The user's guide, `docs/psi/` (one page a topic, traps in `caveats.md`), and the
programmer's, `docs/psi/api.md` and `docs/psi/extending.md`, follow every change they describe. `design/plan.md` is
how the module was built, step by step, every step done, and what stands between it and 1.0 ("Towards 1.0").

Two editor plugins, each in a repository of its own, follow Psi: `h8io/psi-idea-plugin` (IntelliJ IDEA, depending on
`cfg-psi`) and `h8io/psi-code-plugin` (VS Code, depending on `@h8io/psi`). Their syntax errors are `Psi.check`'s, and
reach them with a bump of the dependency to the release; the rest they read on their own (highlighting, structure,
folding, a substitution's keys, relative paths included): the IDEA plugin through a lexer and parser of its own, the
VS Code one through a TextMate grammar. A change to the syntax, or to what a path finds, names what in them has to
follow, in its PR. `docs/psi/editors.md` describes them, from their READMEs, and follows what they do and do not see.

## Architecture

`cfg` is the protocol: a format-agnostic ADT for config trees, which the loaders in `impl/` produce.

### Module layout

- **`cfg`** (sbt projects `cfgJVM`, `cfgJS`) — low-level protocol: core AST and error types. No external dependencies.
- **`impl/hocon`** (artifact `cfg-hocon`) — loads HOCON and YAML into the `cfg` AST using `typesafe-config` +
  `typesafe-config-yaml`.
- **`impl/yaml`** (artifact `cfg-yaml`) — loads YAML into the `cfg` AST using `snakeyaml-engine` directly, propagating
  tags.
- **`impl/psi`** (sbt projects `psiJVM`, `psiJS`, artifact `cfg-psi`, package `h8io.cfg.impl.psi`) — Ψ (Psi), the
  project's own format, with a hand-written parser and no dependencies beyond `cfg` and `io.h8 %% reflect`, whose
  `Type` gives the types of the transformers of a formatter (`scala-reflect` `Provided` on 2.13, for its macros, as
  in `pages`); files `.Ψ`, `.ψ` or `.psi`.
  Published from v0.1.0; its design notes are `design/format.md`.
- **`impl/psi-yaml`**, **`impl/psi-hocon`** (sbt projects `psiYaml`, `psiHocon`, artifacts `cfg-psi-yaml`,
  `cfg-psi-hocon`, packages `h8io.cfg.impl.psi.yaml`, `h8io.cfg.impl.psi.hocon`) — Psi's `#yaml` and `#hocon`, which
  import a file through `cfg-yaml`'s `YAML.parse` and `cfg-hocon`'s `HOCON.isolated`; apart, so that neither Psi nor
  the loaders depend on more (`format.md` §6).
- **`decoder`** (sbt projects `decoderJVM`, `decoderJS`, artifact `cfg-decoder`, package `h8io.cfg.decoder`) — reads a
  tree, whatever loaded it, as the types of a program: `Decoder`, its errors, `semiauto.deriveDecoder` (see
  [Conventions](#conventions) for its macros). Depends on `cfg` alone. Not published yet (`publish / skip`), nor in the
  API docs. Its design notes are `design/decoder.md`, read and kept as `format.md` is for Psi, and its guide
  `docs/decoder.md` follows every change it describes. No error of it may show the text of a secret (§3 of the notes).
- **Scala.js** — `cfg`, `decoder` and `psi` are cross-projects (`sbt-scalajs-crossproject`, `CrossType.Full`): the code in
  `shared/`, the platform's in `jvm/` and `js/`. In JavaScript no URL is read, so Psi there has `parse`, `check` and the
  builder, and no `#include` (its name stays reserved), and its messages name no character, `Character.getName` being
  the JVM's. What reads URLs lives in the `…Platform` traits under `jvm/`, `js/` holding their empty counterparts; tests
  that read files, resources or URLs, or start threads, are under `jvm/`. Coverage is measured on the JVM only.
  The loaders of YAML and HOCON stand on Java libraries and are the JVM's alone.
- **`impl/psi-npm`** (sbt project `psiNpm`, npm package `@h8io/psi`, package `h8io.cfg.impl.psi.npm`) — Psi for
  JavaScript itself: a facade over `psi.js` (`@JSExportTopLevel`), linked from 2.13 into one ES module, its
  declarations written by hand (`src/main/npm/index.d.ts`, which follows every change of the facade). Not on Maven
  Central. `psiNpm/npmPackage` builds the package into `target/npm`, minified by terser, pinned in
  `impl/psi-npm/package.json` (the build's tools, not the package; npm is needed); `src/test/node` tests it from
  there with `node --test`, and `src/test/ts` checks its declarations with `tsc` (`usage.ts`, each
  `@ts-expect-error` something they must refuse), as `test.sh` and `release.sh` do; the `npm` job of `release.yaml`
  publishes it.
  What comes in from JavaScript is checked (`Checks`), a full link checking no cast.
- **root** (artifact `cfg-all`) — aggregate; not published.
- **pages** — documentation site (sources in `docs/`, one page a topic); not aggregated in root. Its own sources,
  `pages/src`, hold what the docs' mdoc blocks share (`Example.psi` shows a Psi source and what it loads as), and are
  left out of the API docs. Two halves: sbt runs mdoc and unidoc, then Docusaurus (`pages/package.json`, Node ≥ 20)
  renders mdoc's output. The navigation is `pages/sidebars.js` — a new
  page must be listed there. Docs are CommonMark, not MDX (`markdown.format: 'detect'`), and broken links fail the
  build.

### Core AST (`h8io.cfg`)

`Id` models a path into the config tree:
- `Id.Root` — top of the tree
- `Id.Key(key, parent)` — a named field in a map
- `Id.Index(index, parent)` — an element in a sequence

`Node` is the tree itself:
- `INode[I]` — the base trait, parameterised by the `Id` type at this position; every node has an `id` and a `location`
- `Node.ISome` — present nodes (Null, Scalar, Map, Seq)
- `Node.INone` — a missing key or index, its `Id` always an `Id.Branch`, never the root
- `Node.INull` — an explicit null value
- `Node.IScalar` — a string value with its tag and a `Location`: `IScalar.Plain`, or `IScalar.Secret` for a value the
  source marked secret, whose `toString` hides it and which is no `Product`; matched alike by `IScalar(…)`
- `Node.IMap` / `Node.ISeq` — container nodes, looked up by a bare key or index (`map("port")`, `seq(0)`); the
  container builds the child's `Id` from its own, so a child, `INone` included, always sits directly below it. An
  `INone`'s `location` is that of the container it is missing from.

Every `ISome` carries `tag: Option[Tag]` — the tag written in the source, its `name` without the syntax (`@x` in Psi,
`!x` in YAML both give `x`) and its own `location`, where it was written, `None` when none was written; a value has one
at most. `Id.path` renders a key that is not bare in backticks, as Psi writes it.

`CfgError` / `NodeError` are traits for all error types. No node is an error itself, `INone` and `INull` included:
whether a value may be missing or null is for whoever reads the tree to say.

### HOCON loader (`h8io.cfg.impl.hocon`)

`HOCON.apply(urls: URL*)` parses and merges the given URLs (HOCON or YAML), loads the result through
`ConfigFactory.load` (for substitution resolution), and wraps it as `Node.IMap[Id.Root]`. YAML support comes from
`io.h8:typesafe-config-yaml` with `stringsOnly = true` (all scalars become strings). An explicitly passed URL that
cannot be read is an error, whatever its syntax; an `include` inside one stays optional unless written `include
required(…)`. With no URLs it loads the standard application config instead: system properties, `application.*` and
`reference.conf` from the classpath. Tags are not set by the HOCON loader (`tag` always `None`). It is for trusted input
only: Typesafe Config recurses with no limit, and deep input overflows the stack (`format.md` §13 item 10).

### YAML loader (`h8io.cfg.impl.yaml`)

`YAML.apply(urls: URL*)` reads each URL with timeouts, 10 s to connect and 30 s for each wait for bytes (none for a
`jar:` URL of a remote jar, which the JVM fetches itself), composes it with `snakeyaml-engine` (YAML 1.2 core schema, so
`~`/`Null`/`NULL` are nulls and `<<` merge keys work), overlays them in order, and wraps the result as
`Node.IMap[Id.Root]`. Mappings merge recursively, a pair of them once, its result shared, as aliases share nodes;
scalars and sequences are replaced outright. No substitution step. Each file is checked on its own before any
overlaying: a root that is not a mapping is an error, and so is a node that an alias makes contain itself (an anchor
reused elsewhere is fine); keys that are not scalars snakeyaml-engine refuses itself. Duplicate keys in a mapping
collapse onto the last one. A file nests at most 256 levels, aliases followed (`DepthLimit`): `Bounded` counts the
parser's events, so that the composer, which recurses, never goes deeper, and `validated` measures the tree as composed.

Unlike the HOCON loader this one sets `tag` — but only when the tag was *written* in the source, expanded through the
tag handles in effect and without its leading `!` (`!!int` → `tag:yaml.org,2002:int`, `!postgres` and `!<postgres>` →
`postgres`); at most one, YAML allowing one per node. A tag the resolver inferred, and the non-specific `!`, both give
`None`. `tagOf` reads this off `Node.isResolved` (public since snakeyaml-engine 3.2); `copyOf` must carry the flag over
when it rebuilds a merged mapping. `render`, the views' `toString`, makes the tag of every node not resolved explicit in
the serializer's events (`Written`), the serializer itself leaving out any tag its resolver, the core schema as the
loader's, would infer.

### Psi loader (`h8io.cfg.impl.psi`)

`Psi.apply(urls: URL*)` and `Psi.parse(name, text)` load Psi sources into `Either[PsiErrors, Node.IMap[Id.Root]]`, and
`Psi.check(name, text)` gives a source's syntax errors alone, nothing read and no directive run (each transformer given
its arguments and each formatter's chain checked, as reading a source does), for an editor; `Psi.standard()` loads every
`reference` on the class path and the first `application`, and `withReferences(urls*)` the references and the URLs given
(`format.md` §8); `Psi.builder` builds a `PsiLoader` (from a `Settings`) with directives and transformers, links
of a formatter (`{$path; t1 ~> t2(…)}` in quotes, or on a block's opening line after its markers, `"""<; t`, read by
`MarkerParser`), of its own, each registered under the name the files call it
by (`withDirective(name, handler)`), default decoders and encoders closing the ends of a chain by their type
(`withDefaultDecoder`, `withDefaultEncoder`; `Transformers`, `FormatterParser`), a built-in one disabled, the system
properties and the environment `#prop` and `#env` read from maps rather than `sys.props` and `sys.env`, or other limits,
and `build` reports every error of that configuration at once. A load runs in phases (`format.md` §8): each source is
lexed and parsed (`Lexer`, `Parser` → `AST`; a call in quotes, `{#name(…)}`, read by a `Parser` of its own over the
string) and its directives expanded (`Expand`), `#include`, `#prop` and `#env` among them (`Include`, `Launch`), then
the sources are merged (`Merge` → `Tree`; a map keeps what follows its first injection as `steps`) and their
substitutions resolved (`Resolve`, which merges each injection's map by `Merge`'s rules). A call with a substitution
among its arguments is late: `Expand` binds it (`AST.Bound`) and leaves it standing, and `Resolve` makes it as it
resolves a substitution there, through `Expand.Calls`. A reference holds a `Path`, its dots and segments: one with dots,
`$.x`, is resolved where it stands, from its container's position in the merged tree, never rewritten to a path from the
root, a parsed fragment being a value a handler may put in another place; the arguments of late calls and what a call in
a string gave, which stand in no tree, `Resolve` keeps by position, and `Expand` checks that no path goes up past the
root. Nothing set at launch overrides a value; `MapImpl` and `SeqImpl` are the `Node` views over the result, and
`Render` writes a tree back as Psi, which is their `toString`.

A value marked `!` is a secret (`format.md` §5): `wrap` makes it an `IScalar.Secret`, `Render` writes it `!"***"`, and
an error quotes none of it; what is made of one is one, and a key that held one takes `!` again (`SecretOverridden`).

Errors are collected, never thrown: every `PsiError` carries a `PsiLocation`, a `message` and a `hint`, computed from
its fields; `PsiErrors.message` is the report, grouped by source. Errors of the syntax and of directives come as one
batch, and substitutions are resolved only when it is empty; a late call's errors come with theirs. A scalar is the text
written, a tag is there only when written, and nothing is typed. Depth is limited (128 by default, `withDepthLimit`) in
the tree loaded and in resolution, so that no input overflows the stack; nothing on a path from the input recurses past
the limit: of an `Id`, `path` takes no stack, its `equals`, `hashCode` and `toString` recurse. What resolution adds is
limited too (1 000 000 nodes grafts copy, 10 000 000 characters concatenations build, `withSizeLimit`), counted before
it is built, and so is reading the sources of a load (10 000 000 bytes, every read counted, and 60 seconds,
`withReadLimit`).

## sbt 2

sbt 2 differs from sbt 1 in ways that matter here:
- `sbt` starts a thin client that keeps a server running in the background. The client takes one command line, so
  several commands as separate arguments fail to parse; scripts run `sbt --server`, which works like sbt 1.
- `test` is incremental: it skips suites that passed before and have not changed since, even after `clean`. `testFull`
  runs everything.
- Task results, compilation included, are cached on disk machine-wide (`~/.cache/sbt`). A cached compilation bypasses
  the scoverage compiler plugin, so its instrumentation data is never written; `cleanFull` empties that cache (and
  `target`) and is how `test.sh` starts. CI starts with an empty cache anyway.
- `.jvmopts` gives sbt a heap of 4 GB: `test.sh` runs every Scala version in one process, which the launcher's default of
  1 GB does not hold. Steps run apart, each in a process of its own, do not show that the whole fits.
- Bare settings in `build.sbt` apply to every project, which is what `ThisBuild` used to be for. sbt-dynver's keys are
  the exception: the plugin reads them from `ThisBuild`.
- Every project's `target` lives under the root's `target/out`. `pages` writes mdoc and unidoc output to
  `pages/target` instead, where Docusaurus and `release.sh` read it; `pages/clean` empties it, `cleanFull` does not.

## Conventions

- Scala 2.13 is the main version and the priority, being the one native to current Spark; it is cross-built to Scala 3.9
  (LTS). Use `+` prefix in sbt for cross-compilation. Cross-building goes through `crossScalaVersions` and `+`, not
  `projectMatrix`. Both share one source tree, written in Scala 2 style that Scala 3 also accepts; only the type
  aliases and the macros of `cfg-decoder` (`semiauto`, `internal/Macros`, one set of tests for both) are apart. The
  aliases are in the package objects of `scala-2.13/` and at the top level of `scala-3/`, in an `aliases.scala` which
  is never renamed nor merged into another file: the class the compiler keeps them in is named after it. No public
  type becomes an `enum`, and the internals take none while 2.13 is built, which would need a second copy of each file
  (`design/plan.md`, "Towards 1.0", item 3). What a module shares within itself goes in a `private[…]` object, not in
  a package object. Every branch on the Scala version in `build.sbt` lists the versions it knows and ends in
  `unsupportedScala`. kind-projector is a compiler plugin on 2.13 only.
- Warnings are fatal on every version (`-Xfatal-warnings` on 2.13, `-Werror` on 3), except Scala 3's notice that a
  trailing `_` for eta-expansion is unnecessary — Scala 2 needs it. Scala 3 takes `-Wall`, and Scala 2 its counterparts,
  including discarded values (`-Wvalue-discard`, `-Wnonunit-statement`). Tests and the docs' mdoc snippets silence those
  two through `-Wconf` (`lenientScalacOptions` in `build.sbt`): a ScalaMock expectation, a ScalaTest assertion or an
  expression shown with its result is a statement whose value is dropped on purpose. Tests on Scala 3 also silence the
  initialization checker, which cannot follow ScalaTest's registration of tests during construction.
- Scala 3 idioms in tests: a context bound is a `using` parameter, and 2.13 has no `using` at the call site, so tests
  put the instance in implicit scope instead of passing it positionally (named after the built-in one it replaces, so
  that it shadows it on 2.13). A type test on a node is written `case m: Node.IMap[?]`; Scala 3 cannot check
  `Node.IMap[Id.Key]` against an `INode[Id.Key]`. Interpolating a non-`String` takes an explicit `.toString`.
- The site's API docs are built for every version, `scala-3` and `scala-2.13` under `api/`, and the navbar's API menu
  lists them by hand.
- Write Scala 3 syntax. The scalafmt dialect is `scala213source3` and scalac runs with `-Xsource:3`, so use
  `import a.b.*` for wildcards and `import a.b.{C as D}` for renames — never `._` or `{C => D}`. Max line length 120.
- Scalac options include `-Xfatal-warnings`; all warnings are errors.
- An acronym in a name is written in capitals: `YAML`, `HOCON`, `URL`, `DirectiveJS`, `YAMLInvalid`. Psi is a name, not
  an acronym. Psi's directives for YAML and HOCON are `YAML` and `HOCON`, as the loaders they call are, and import
  them renamed (`import h8io.cfg.impl.yaml.YAML as YAMLLoader`).
- A constant is a `def` when calling it creates no object — an `Int`, a `Long`, a `String` literal — and a `val`
  when it would create one on every call: a collection, a `Duration`, a loader, a function.
- Explicit `None` for HOCON tags (never omit or infer).
- Tests use ScalaTest + ScalaMock + ScalaCheck.
