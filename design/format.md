# Ψ (Psi) — design notes

Working document for the new loader module under `impl/`. The format is **Ψ**, written *Psi* where
a name has to be ASCII: just the letter, no acronym — the soul of an application, its
configuration. Until session 10 it was DEF, *Declarative Extensible Format* (§14).

| Where | Name |
|---|---|
| Format | Ψ, Psi |
| Module directory | `impl/psi` |
| sbt project | `psi` |
| Artifact | `cfg-psi` |
| Package | `h8io.cfg.impl.psi` |
| Loader object | `Psi` |
| File extensions | `.Ψ`, `.ψ` and `.psi`, searched in that order — one extension where file names ignore case |

**Status:** implemented in `impl/psi` and published as `cfg-psi` from v0.1.0; the user's guide is
on the docs site, `docs/psi/`. This document stays the design notes:
§2 lists what is settled, §13 what is still open, and §14 logs how each decision was reached so a
later session does not reopen a question that was already argued through. Add to §14 rather than
silently editing §2.

The implementation is tracked step by step in [`plan.md`](plan.md).

## 1. Why a format of our own

The `cfg` protocol says an `IScalar` carries the raw string that was written in the source, that a
`tag` is present only when the author wrote one, and that every type conversion is the decoder's
business. No third-party format we wrap actually honours that:

- `impl/hocon` — typesafe-config parses values into Java types *before* we see them, and scalars are
  recovered with `unwrapped.toString`. This is already documented as a defect in `HOCON.scala`:
  `1e5` comes back as `"100000"`, so `IScalar.value` is not what the file said. Tags are always
  `None` because HOCON has no concept of them. `Location` is whatever `ConfigOrigin.description`
  returns.
- `impl/yaml` — closer: scalars as written, and explicit tags read through `Node.isResolved`, public
  since snakeyaml-engine 3.2 (when this was written, a `Composer` subclass reading
  `parser.peekEvent` recovered them). What YAML has no place for is the rest of §2: substitutions,
  directives, `:=`, and errors collected rather than thrown.

Writing the parser removes the impedance mismatch by construction: the scalar is the exact substring
of the source, the tag is present iff written, and `Location` can carry source, line and column
instead of a foreign description string. It also removes the last external dependency from the
loader path.

## 2. Decisions already taken

| Decision | Value |
|---|---|
| Syntax shape | Nested blocks with braces (HOCON/JSON-like) or significant indentation, mixed freely, as in Scala 3 (§4) |
| Explicit tags | Yes, on scalars **and** containers, each with its own location (§5) |
| Substitutions | Yes: `$path` for a value, `{$path}` inside quotes (§9) |
| Includes | Yes, but as a **directive**, not a keyword |
| Include placement | Anywhere in the tree, not just at file top level |
| Include sources | Relative paths, classpath resources; optional variant that tolerates a missing file |
| A file as a value | `#text(…)`, built in: a file's text, as it is, one scalar (§6) |
| Comments | `//` and nesting `/* */`; `/** */` reserved for doc comments (§3) |
| Multi-line strings | Triple quotes, with the escapes of `"…"`, `{$…}` and `{#…}`; always a block; indent markers, Java's rule by default (§5) |
| Raw strings | `'…'` and `'''…'''`, as Perl's single quotes: no substitutions, `\'` and `\\` the only escapes (§5) |
| Special words | Avoided — `#`-prefixed directives instead, as an open, extensible set. `null` is the one exception |
| Error model | `Either`, no Cats; as many errors per run as can be reported honestly (§11) |
| Dotted keys | Sugar for nesting; a quoted key is indivisible, dots included |
| Substitution location | Reference site, carrying the definition site with it (§10) |
| Location coordinates | Source by its full URL — as passed to the loader, or as an include argument resolves; line and column 1-based, column in code points (§10) |
| `impl/hocon` | Stays, alongside this module |
| Overriding | `:` merges maps, `:=` replaces whatever was there (§7); no append operator |
| Secrets | `!` before a value makes its scalars secret, masked wherever the tree or an error is written out; every later definition of a secret is marked too (§5, §7) |

## 3. Lexical structure

- Encoding is UTF-8. A byte order mark at the start of a source is skipped. A byte sequence that is
  not UTF-8 ends the source as unreadable, pointing at the first bad byte; nothing is replaced. A
  newline is LF or CRLF; a lone CR is an error.
- **Whitespace** is space and tab, nothing else — YAML's set, which Scala 3 and Python widen only
  with ASCII control characters such as form feed. Every other whitespace character outside quotes
  and comments is an error: NBSP and the other Unicode spaces. Each is reported where it stands and then read as whitespace, as a lone CR is. Inside quotes and
  comments such characters are content. FF and VT are control characters, errors anywhere (below).
- **NEL, U+2028 and U+2029 are errors anywhere**, quotes and comments included, as a lone CR is:
  some tools show them as a line break and others do not. In `"…"` and backticks they are written
  `\u0085`, `\u2028`, `\u2029`, and in `"""…"""` as well (§5).
- **Control characters other than tab are errors anywhere**, quotes and comments included: U+0000
  to U+001F but tab, LF and the CR of a CRLF, then DEL and U+0080 to U+009F, FF and VT among them;
  NEL and a lone CR keep the errors above. No reader sees them, so a value would differ from what
  is on the screen. Each is reported where it stands and then read as whitespace outside quotes and
  dropped inside quotes and comments, as a lone CR is. In `"…"`, backticks and `"""…"""` one is
  written as an escape, `\u0001`, or `\b` and `\f` for the two that have one; a raw string cannot
  hold one (§5). A tab is content inside quotes, whitespace between tokens, and an error in
  indentation (below).
- **Bidirectional formatting and invisible characters are errors anywhere**, as control characters
  are: the embeddings, overrides and isolates U+202A–U+202E and U+2066–U+2069, which make source
  display in another order than it parses ("Trojan Source"); the zero-width space U+200B; the word
  joiner and the invisible operators U+2060–U+2064; and U+FEFF past the start of a source. Handled
  as control characters are, and written the same way: `\u202E` in `"…"`, backticks and
  `"""…"""`, never in a raw string. Left alone, being needed in text: the joiners U+200C and
  U+200D (Persian, the Indic scripts, emoji sequences), the marks of direction U+200E and U+200F
  (right-to-left text), and the soft hyphen U+00AD.
- **A tab in indentation is an error**, already in v1, as in YAML. Indentation is the whitespace
  before the first token of a line, comments included, so `/* c */<TAB>x` has a tab in it; a blank
  or comment-only line has none. A line is what newlines delimit, and a newline inside `/* … */` is
  none (below), so in `<TAB>/* c⏎*/ x` the tab is in the indentation of `x`, while in `a /* c⏎*/<TAB>x`
  `x` is not the first token of its line and the tab is between tokens. Between tokens a tab is
  whitespace like a space. Inside `"""…"""` leading whitespace is content (§5), tabs included.
- **Comments** are `//` to the end of the line and `/* … */`, which nest, as in Scala: commenting out
  a block that already holds a comment is safe. An unterminated `/*` is reported at its opening, a
  stray `*/` is an error, and `/**/` is an empty ordinary comment. Inside an unquoted scalar `//`
  and `/*` are ordinary characters; anywhere else they open a comment. So `url: http://host` is one
  scalar — and so is `a: 1//x`, the price of the rule — while `pattern: /*.log` opens a comment, and
  a value starting with `//` or `/*` is written in quotes. `#` has no meaning of its own here.
  A comment counts as whitespace, so it never separates: a newline inside `/* … */` is not a
  newline, and `a: 1 /*⏎*/ b: 2` needs a `,`. A `//` comment ends before its newline, which stays.
- **Doc comments** — `/** … */` is reserved for documentation that DSLs built on Psi may one day
  want in the source. v1 ignores it, but accepts it only before a field, a sequence element or a
  directive, on its line or a line above it; anywhere else (between a tag and its value, after a
  value on the same line, before another doc comment, at the end of a block) it is an error, so of
  two doc comments in a row the first is the error. Doc comments carry no meaning for values, so
  giving them one later breaks no v1 file. That
  will take a field such as `doc: Option[String]` on `ISome` — a change to `cfg`, for a higher level
  to read (generated reference docs, error messages) — so the lexer emits a doc comment as a token
  and the AST keeps it on the node it precedes from the start.
- **Bare keys** match the key pattern, `^[\p{L}_][\p{L}\p{N}_-]*$`, exactly (`Id.isSafeKey`).
  Anything else is written as a quoted key. A key that would pass bare may be quoted too:
  `` `port` `` and `port` are the same key.
- **Names in backticks, values in double quotes.** A quoted key — in a field, a dotted key or a path
  after `$` — is written `` `…` ``; `"…"` and `'…'` are only ever scalars. The role of a token
  is therefore visible to the lexer without context, and `"port": 1` is an error with a hint, not a
  second spelling. Both forms share one escape set, and so does `"""…"""` (§5): `\"`, ``\` ``,
  `\\`, `\b`, `\f`, `\n`, `\r`, `\t` and `\uXXXX` — the set `Id.quote` produces today, plus ``\` ``
  and `\{`. Both quotes are
  escapable in both forms, so there is one escape grammar rather than one per delimiter; `Id.quote`
  itself only needs ``\` `` and `\\`. Any other `\` is an error. Neither form may hold a raw
  newline — that is what `\n` and `"""…"""` are for — so an unterminated quote is reported on its own
  line rather than at the end of the file.
- **Dotted keys** — `a.b.c: v` is sugar for `a { b { c: v } }`. The split happens only on dots
  *between* key tokens: a quoted key is indivisible, so `` `io.h8`: v `` is one key named `io.h8`,
  and ``x.`a.b`.c`` is three levels. This is also what `Id.path` produces — a key containing a dot
  fails the key pattern and is rendered quoted — so the round-trip property holds.

  The two rules together buy a property worth keeping: the output of `Id.path` is itself valid
  source. ``server.`odd key`[0]`` renders from a node and parses back to the same address. This
  takes `Id.quote` in `cfg` from `"…"` to backticks, which changes every path the HOCON and YAML
  loaders print as well. Any later change to `Id.quote` has to be mirrored here, and vice versa.
- **Unquoted scalars** contain no whitespace. One runs to the first whitespace, `,`, `}` or `]`;
  after it only a separator, a comment or the end of the block may follow, so `a: foo bar` is an
  error that says to quote the value. A `"` or `` ` `` inside one is an error with the same hint:
  `abc"def"` would otherwise silently keep its quotes, as YAML's `'x'` would. What was read becomes `IScalar.value` verbatim — `1e5` stays
  `"1e5"`, `true` stays `"true"`, `007` stays `"007"`. There is no type inference anywhere in the
  parser. A value with spaces is written quoted: `greeting: "Hello, world"`.

  A value starting with `'` is a raw string (§5), so YAML's `a: 'x'` means what it means in YAML,
  the quotes gone. Inside an unquoted scalar `'` is an ordinary character: `it's`. `~` gets no
  rule — it is the string `~`, and `null` is written out.

  **Outside quotes a `$` always opens a substitution**, `$path`, with no braces (§9; sessions 25
  and 48): `a: $b`, `jdbc:$host/db`. One that opens none — no path after it, as in `5$` or `$ x` —
  is an error with a hint to quote the value, and is read as text. A `.` right after the `$` opens
  a relative path, `$.x`, `$..x` (§9, session 53). `${` outside quotes is an error
  too, with a hint to drop the braces, or to quote the value when they ended the path,
  `"{$name}.txt"` (session 48); it is read as text.

  **Inside `"…"` and `"""…"""`, `{$` opens a substitution and `{#` a call** (§6, §9; session 48):
  `"jdbc:{$host}/db"`, `"{#env(name: "HOME")}/logs"`. Everything else is text there: `$` and `#`
  alone, and `${`, so `"$5"`, `"${HOME}"` and `"#fff"` are what they say, Spring's, logback's and
  the shell's `${…}` included. A literal `{$` or `{#` is written `\{$` and `\{#`, which is what the
  `\{` escape is for; `\{` before any other character is a `{` as well, the escape set being one.
  Inside backticks there are no substitutions — a name is never computed — but `\{` is accepted
  there too. Raw strings, `'…'` and `'''…'''`, substitute nothing (§5).

  **In an unquoted scalar `{$` and `{#` are errors**, with a hint to quote the value: a `{` at the
  start of a value opens a block, `a: {$b*}` being a block of an injection, so braces around a
  substitution or a call could not be told from one there, and are allowed nowhere outside quotes,
  `x{$y}` included. A `{` before anything else is ordinary inside an unquoted scalar, and `#` is
  too (§6): outside quotes a call never concatenates.
- **`:` after a key** must be followed by whitespace or the end of the line, so `a:b` in a block is an
  error with a hint rather than a field. Inside a value `:` is ordinary: `url: http://host:8080`.
  `:=` is the replacing form of `:` (§7) and follows the same rule: `a:=b` is an error.
- **Separators** are `,` and newline, nothing else — whitespace never separates, so `[foo bar]` and
  `a: 1 b: 2` are errors, not two elements or two fields: in a block the second word of
  `a: foo bar` is a value to quote unless a field starts there, as `b:` does, which needs a
  separator; in a sequence a second word needs a separator, `[foo bar]` most likely being two
  elements. After any value, scalar or container,
  only a separator, a comment or the closing bracket may follow: `a { x: 1 } b: 2` needs a `,`.
  A run of newlines with at most one `,` among them is one separator, wherever the `,` stands:
  `a: 1,⏎b: 2` and `a: 1⏎, b: 2` alike, blank lines separating nothing extra. An empty element
  (`[a,,b]`, `[, a]`) is two `,` with no value between them, and an error — there is no empty
  value, `null` is written out. Newlines after an opening bracket or before a closing one are no
  element either: `[⏎a⏎]` is `[a]`, as `{⏎a: 1⏎}` is `{a: 1}`. A trailing separator is allowed in
  sequences and blocks alike.

  The rule also frees `- ` (dash, space) at the start of an indented line for the sequence element
  marker (§4): `- 5` can never be a scalar, `-5` and `"- 5"` always are.
- **`null`** — the one reserved word. An unquoted scalar whose trimmed text is exactly `null`
  becomes `Node.INull`; `"null"` in quotes stays a scalar. Tags are kept: `@secret null` is an
  `INull` tagged `secret`. `true`, `false` and every other word remain plain scalars.
  `null` is reserved only in value position — as a key it is an ordinary bare key.

## 4. Grammar sketch

```
document   = block-body
block      = "{" block-body "}"
block-body = { field | injection }
field      = key { "." key } ( ( ":" | ":=" ) value | block )
value      = [ tag ] ( scalar | block | seq | directive | substitution-expr ) | injection
seq        = "[" [ element { sep element } [ sep ] ] "]"
element    = value
injection  = ( substitution | directive ) "*"
sep        = "," | newline
tag        = "@" name
directive  = "#" name [ "(" [ arg { sep arg } [ sep ] ] ")" ]
arg        = [ name ":" ] value | name block
scalar     = null | bare-scalar | quoted-scalar | triple-quoted
```

Fields are separated by a newline or a `,` (§3). `key { … }` needs no `:`, and the `{` must be on the
same line as the key: `key` followed by `{` on the next line is an error. That keeps a key at the end
of a line free for the indentation syntax (below). A value after a `:`, `:=` or tag that ends its
line stands in a block indented deeper below it (Indentation); `a:⏎5`, with nothing deeper, is an
error. Inside `[…]`, where indentation means nothing, the value a tag precedes goes on the line of
the tag.

A dotted key (`server.tls.enabled: true`) is sugar for nested blocks. Its keys and dots touch, with
no whitespace or comment between them, as `Id.path` writes them: `a . b` and `a. b` are errors. The
block form `key { … }` means `key: { … }`, so it merges; replacing a block is written
`key := { … }`. It has no place for a tag: a tagged block is written `key: @t { … }`, and
`key @t { … }` is an error that says so.

Every syntax error names the fix where there is one, as these do: the error for `key @t { … }`
shows `key: @t { … }`, the one for `a:⏎5` says to indent the value or move it up.

### Indentation

Decided in session 28, implemented in session 32.

A source can be written in two ways, with braces or with significant indentation, as in Scala 3, and
the two mix freely, in one file and in one block. Indentation is always significant: there is no
switch to turn it off, as there is no warning for a switch to fall back to.

```
server:
  host: example.com
  ports:
    - 80
    - 443
  tls { enabled: true, protocols: [TLSv1.3] }
```

- **Where it counts:** at the top level of a source and inside `{…}`, as Scala 3 has it in braces.
  Inside a `{…}` the first field that starts a line sets the block's width, and no line of the block
  starts left of it. Inside `[…]` and a directive's `(…)` it means nothing, as in Scala 3's
  parentheses, until a `{` opens a block there. A `}` closes every indented block opened inside its
  own, and a line it starts may stand in any column, as in Scala 3: its indentation is not checked
  against the widths of the blocks it closes (session 31).
- **What opens a block:** `key:` or `key :=` at the end of a line, tags allowed after it
  (`routes: @ordered`), followed by a line indented deeper. The block is a map, a sequence, or one
  value. A field or an injection, `$b*` or `#d(…)*`, alone on its line makes it a map
  (`block-body`, §4, §9); `- ` elements make it a sequence (below), every line of it starting with
  one, `- $b*` an injection of a sequence's elements; and one value alone, a directive or a
  substitution included, is the value of the key, as YAML and Scala 3 both allow — `a:⏎  x`,
  `a:⏎  """…"""`, `a:⏎  [x, y]`, `a:⏎  $b`, `a:⏎  #env(name: X)`. A value means on the next line
  what it means on the line of its `:`, so `a:⏎  $b` is `a: $b`, a graft, and `a:⏎  $b*` is
  `a: $b*`. Two or more injections alone are a map, each finding or giving one (§9, session 42).
  Mixing fields and `- ` elements in one block is an error, and so is a second value, a value among
  fields or elements, or a substitution or a call with no `*` alone among fields or alone on its
  line among elements.
- **The tag after `key:` is the block's value's**: of the map, of the sequence, as here, or of
  the one value, which may not have a tag of its own written before it: `a: @s⏎  @t x` is
  `a: @s @t x`, two tags on one value, an error (§5).

  ```
  key: @tag
    - x
    - y
    - z
  ```

  It merges or replaces as `{…}` after the same `:` or `:=` would (§7). A line indented deeper than
  the one before it, where nothing opens a block, is an error: Psi has no continuation lines. A bare
  key alone on a line stays one.
- **Any deeper indent opens a block**, no step fixed per file, as in Scala 3. A line indented less
  must land exactly on the width of a block still open; one that does not is an error, and every
  following line is reported until one lands on such a width again (§11).
- **A sequence element is `- ` at the start of a line.** Unquoted scalars hold no whitespace (§3),
  so `- 5` is always an element holding `5`, while `-5` and `"- 5"` are scalars, and bare keys
  cannot start with `-`, so the marker is never a key. The elements sit deeper than their key, as a
  block does in Scala 3: YAML's `a:⏎- x`, with the marker in the key's column, is an error. A map
  element is written as in YAML, its first field on the marker's line and the rest aligned under that
  field's key; the column after `- ` is the element's width.

  After `- ` stands any value: a scalar, `[…]`, `{…}`, a substitution, a map written as above, or
  another element, `- - x` a sequence in a sequence, as in YAML. A value means after `- ` what it
  means after a key, one node: `- $a` grafts one element, and `- $a*` puts the elements of a
  sequence (session 42); a substitution alone on its line among the elements, with no `- `, is an
  error. An element is a map only when a field follows on the lines aligned under it, or written in
  braces, `- { $a* }`. A `-` with
  nothing after it on its line
  takes the value in a block below, deeper than the marker, as `- @t` does. A tag goes before the value, and a
  map element has no place for one before its first key: `- @t host: a` is an error, its hint
  showing `- @t { host: a }` or `- @t` with the map in a block below, deeper than the marker.

  ```
  servers:
    - host: a
      port: 1
    - host: b
      port: 2
  ```
- **Blank lines and comment-only lines** take no part in indentation. A tab in indentation is an
  error (§3). Inside `"""…"""` leading whitespace is content (§5).
- **No `end` markers** for now. A line shifted by exactly one level is still valid and changes
  parent, a mistake braces make loud and the width rule above catches only when the line is
  misaligned; Scala 3 answers it with optional `end` markers, which may come later.
- **`key:` at the end of a line with nothing deeper after it** is an error, as a missing value is:
  an empty map or sequence is written `{}` or `[]`.
- **The top level starts at column 1.** A source whose first line is indented is an error, the shift
  most likely an accident; Scala 3 takes the first line's width instead, which would hide it.
- **Separators** stay `,` and newline (§3): `a: 1, b: 2` on one line of an indented block is two
  fields, and `- ` elements are separated by their newlines.
- **`Render`, and so `toString`, writes indentation**: a map as fields in a block, a sequence as
  `- ` elements, braces left for the empty `{}` and `[]`, so that what a tree prints looks as a
  source is usually written.

Breaks a braced source whose lines do not keep to its blocks' widths: before 1.0, compatibility is
not kept.

A value on the line of its `:`, the rule of the braced syntax above, stays allowed: the next line is
only one more place for it.

## 5. Values

**Sequences** — `[a, b, c]`; a newline also separates, and a trailing separator is allowed.

**Triple-quoted scalars** — `"""…"""`, with the escape set of `"…"` (§3) and its `{$…}` and
`{#…}`, substituted here as in `"…"` (§3, §6, §9). As in Java's text blocks, a triple-quoted string is not
raw: what it saves over `"…"` is escaping quotes and writing newlines, not escaping backslashes. A
backslash is `\\`; any other `\` outside the set is an error,
as in `"…"`, so a forgotten one is reported rather than kept. `\"""` still writes a literal `"""`
— `\"` and then two quotes, which do not close — and `\{$` a literal `{$`. A lone CR, NEL, U+2028
and U+2029 (§3) are written `\r`, `\u0085`, `\u2028`, `\u2029`, and a control character (§3) as
`\uXXXX`, `\b` or `\f`.

Escapes are interpreted **after the layout rules** below — the indent, trailing whitespace, folding
— again as in Java: what an escape produces is kept as written. So `\t` or `\u0020` at the end of a
line survives the stripping of trailing whitespace, and `\n` survives folding.

**Raw strings** — `'…'` and `'''…'''`, as Perl's single quotes: no substitutions, `{$` and `{#` being text,
and two escapes, `\'` for a quote and `\\` for a backslash. Any other `\` is an ordinary character,
so `'^\d+"$'` is a regex as written, and `'''…'''` holds a Mustache or a Jinja template, `{{#`
and `{#` and all, untouched. `'it\'s'` is `it's`, and a value ending in `\` ends in `\\`: `'C:\dir\\'`.
As in Perl, a doubled backslash collapses — `'\\host\share'` is `\host\share` — so a UNC path is
written `'\\\\host\share'`.

`'…'` is one line, like `"…"`. `'''…'''` is a block and takes the layout rules below exactly as
`"""…"""` does, a literal `'''` being `\'''`; everything said below of `"""` holds of `'''` alike.
A lone CR, NEL, U+2028, U+2029, the control characters other than tab and the invisible characters
(§3) cannot be written in a raw string, being errors anywhere (§3); a value holding one is written in `"…"` or `"""…"""`.

**A triple-quoted string is always a block**: its content starts on the line after the opening
delimiter, and what stands between the delimiter and the end of its line are its markers (below),
or nothing. There is no one-line form — a short value with quotes in it is written in `"…"` with
`\"`, or in `'…'`: `pattern: '^\d+"$'`. Text after the delimiter that is not markers, `"""abc"""`
included, is an error, and so is whitespace there; neither is fatal, the block being read on
(§11).

A run of more than three quotes closes the string at its last three, so a value may end in `"`:
a last line `say "hi""""` gives `say "hi"`. After the closing delimiter comes what follows any
value — a separator, a comment, the end of the block; a substitution belongs inside the quotes (§9).

The newline immediately after the opening delimiter is dropped, and so is the one
immediately before the closing delimiter, together with the whitespace between it and the
delimiter. These newline rules hold whatever the indent rule is.

A final newline is therefore written as one, by an empty line before the closing delimiter:

```
key: """
  abc
  def

  """
// value: "abc\ndef\n"
```

The layout of a block is picked by **markers** between the opening delimiter and the end of its
line, and its value can then go through a **formatter**, after a `;`, as a substitution's does
(§9, below): `"""<+; trim ~> upper`. A marker is one of the symbols `<`, `>` and `+`, or a width,
an integer: `"""2+`. Whitespace between markers is optional, as each is one character or a run of
digits, read greedily: `"""<+` and `"""< +` are one, `"""2+` and `"""+2` two markers each. None may
stand before the first marker, whitespace after the delimiter being an error, nor after the last
unless a `;` follows.

| Marker | Effect |
|---|---|
| none | the common indent is stripped, Java's rule (below) |
| `<` | all of the indent is stripped |
| `>` | the indent is kept as written |
| `N` | the opening line's indent and N more are stripped (below); `0`, that indent only |
| `+` | lines are folded (below) |

**Markers are applied left to right**, each to the lines the one before it left, once trailing
whitespace is stripped and the closing delimiter's line set aside: `"""<+` strips the indent and
then folds, while `"""+<` folds lines that still carry their indent — which leaves them as they
are — and then strips it. `<`, `>` and a width set the indent, and a block takes at most one of
them; with none, Java's rule comes first, so `"""+` folds what that rule left. A block takes each
marker once, so a block holds two markers at most, one setting the indent and `+`.

**The set of markers is closed** (session 59): the four above are the format's, every loader has
them, and none can add, replace or remove one, so `"""<` means the same whatever loader reads the
file, and the layout rules — one marker that sets the indent, Java's rule first when none does —
know every marker that sets it. What a loader adds to a block is a formatter's transformers (below).
Reported, none of them fatal, the block then read as with no marker: a run of the symbols
`! # $ % & * + - . : < = > ? @ ^ | ~` that are no marker, an unknown marker, `"""|` or the `|` of
`"""<|`; a width with a leading zero, `"""02`; a second marker that sets the indent, `"""<>` or
`"""<2`; and a marker given twice, `"""++` or `"""+ +`, which would fold twice. A `~>` among the
markers is one error, with a hint that a transformer goes after a `;`. Anything else — a letter,
`"""<x`, `"""abc"""` — is markers that cannot be read, one error where they stop fitting, the rest
of the line not looked at; a name, `"""upper`, gets the hint `~>` gets. `/` is not a symbol, being
kept for a comment after the markers, which v1 does not allow; `;` is not one either, starting the
formatter. Whitespace after the last marker, where no `;` follows, is an error as well, but the
markers are applied.

`<` and `>` are a pair: the text pushed to the left edge, or left where it stands.

**Folding** under `+`, as YAML does under `>`: a newline between two lines with no indent becomes a
space, an empty line becomes a newline,
and a line indented deeper is not folded — neither it nor the newlines around it — so a list or a
code sample inside prose survives.

**An explicit width** is `N`, an integer written in digits, no leading zero (session 59). As in
YAML it counts from the indent of the line holding the opening delimiter: that indent and then N
whitespace characters are stripped from every non-blank line, and a line that does not start with
them is an error; `0` strips that indent and no more, the lines keeping whatever they have past it.
The closing delimiter's column does not count then. Counting from that line keeps the value when a
formatter shifts the whole block:

```
server {
  banner: """2
      abc
    """
}
// value: "  abc" — 2 + 2 stripped; nested one level deeper, 4 + 2, the same value
```

**A block's formatter** (session 59) is a substitution's (§9), written after the markers: a `;`,
whitespace if any between the last marker and it and after it, then one or more transformers linked
by `~>`, each written as in a substitution, `name` or `name(arguments)`, literals only: `"""; base64`
with no marker, `'''< ; trim ~> upper` after one. One line, as the markers are; whitespace before
the end of the line is an error, as after the last marker, the formatter read all the same.

- **It takes the node the block stands for**, a scalar: its layout applied, its escapes read, its
  substitutions resolved, at the block's location, with the tag written before it, if any. As in a
  substitution, the loader's default decoder of the first transformer's input comes before it when
  a node does not conform to that input, the built-in one of `String` for a transformer of text, and
  the default encoder of the last one's output after it when that is not `String`. So
  `"""; instant ~> iso` takes the transformers and the defaults `"{$at; instant ~> iso}"` takes.
- **What it gives is the block's value**, a string, at the block's location and with its tag. Its
  transformers are given their arguments, and its types are checked, in phase 1, with the errors of
  the syntax and in `Psi.check` (§8, §9); it runs in phase 4, with the substitutions, so that a block
  refers to a value of the tree and still goes through it, and whatever grafts the block gets what
  it gave.
- **The first failure stops it and fails the block**, reported at the transformer's name as in a
  substitution (§9, §11), so that nothing depending on the block gets a value the formatter did not
  give. `join` takes a sequence, and on a block, a scalar, fails as on a scalar a path found.
- **The markers come first**, the order of the syntax: they shape the lines of the source, before
  any escape is read or any substitution resolved, and the formatter takes the value all of that
  made. A `'''…'''` block takes a formatter as a `"""…"""` one does, with no substitutions to
  resolve before it.

**Every newline in a block is LF** in the value, whether the file has LF or CRLF, so the value does
not depend on the editor or on git's `core.autocrlf`. A substituted value keeps its own newlines.

**Trailing whitespace** is stripped from every line of a block, under any marker and before folding,
so a line holding only whitespace becomes empty. It is stripped from the source text, before
substitution: a substituted value keeps its own. A line that has to end in whitespace ends in an
escape: `\t`, `\u0020`.

Indents are compared character by character, so a tab never matches a space. Under no marker, two
indents of which neither is a prefix of the other (a tab where the other has a space) are an error,
rather than a common indent silently shorter than intended.

With no marker, the common indent is the longest leading whitespace shared by the non-blank lines
and by the line of the closing delimiter, when that delimiter stands on a line of its own:

```
server {
  banner: """
    Welcome.
      Indented line.
    """
}
// value: "Welcome.\n  Indented line."
```

Moving the closing delimiter left keeps an indent in the value:

```
key: """
    abc
    def
  """
// value: "  abc\n  def"
```

**Tags** — `@name` before any value, including containers. They are to a value what annotations
are to a Scala or Java class: metadata the parser carries and something else — a decoder, a later
schema — reads.

```
timeout: @duration 5s
routes: @ordered { a: 1, b: 2 }
```

A tag is a name, not a call: `@name(` is an error, which keeps arguments to tags available for later
without breaking a v1 file. A value starting with `@` is written in quotes (`user: "@john"`); inside
an unquoted scalar `@` is ordinary (`admin@host`).

A tag name follows the key rule: bare if it matches the key pattern, in backticks otherwise.
`Tag.name` holds a name only — the prefix and the quotes are syntax of the format, not part of
the tag: `@duration` gives `duration`, ``@`tag:yaml.org,2002:int` `` gives `tag:yaml.org,2002:int`,
so there is no need for `!!`. A tag may precede any value, a multi-line string included:
`query: @sql """…"""`.

`impl/yaml` follows the same rule and drops the leading `!` of a tag (`!postgres` gives `postgres`, `!!int` still `tag:yaml.org,2002:int`) — a breaking change to
`cfg-yaml`, made in step 2a of the plan. It merges YAML's `!foo` and `!<foo>`, two different tags in
YAML, into one name; the protocol accepts that.

Only tags written in the source reach `ISome.tag`; nothing is ever inferred, and there is no
non-specific tag that resolves to nothing. This matches the rule already settled for `impl/yaml`.

**A value has at most one tag** (session 37): `ISome.tag: Option[Tag]`, `None` when nothing was
written. Two tags written on one value are an error, `@a @b x`, and so is one written twice,
`@a @a x`: there is nothing to choose between, only a mistake. `impl/hocon` always gives `None`, and
`impl/yaml` the one tag YAML allows a node.

**Tags mean nothing at this level**: what a tag means is for the level above — whatever consumes
the tree, and the planned Psi schema. But where values meet, in a merge, a graft or a directive's
result, this level says which tag the result keeps, and it is **the one written last, the one
before it when none was written** — as values themselves go, the later over the earlier. A tag is
never inherited by a value that replaces another, only by a map merged into one (§7). So the
author of the config, not the application, settles which tag a node ends with: with several tags
united, a conflict made by merging two sources could only be refused by the application, and
fixed in the config by nothing short of `:=`.

**`@-name` is reserved** for removing an inherited tag (§7) and is an error in v1; with one tag to a
value, its name may turn out to be unneeded, which is left for when it is designed. It costs nothing:
a bare tag name follows the key pattern, which cannot start with `-`, so `@-` never begins a
legal tag. A tag whose name starts with `-` is written in backticks, ``@`-name` ``, and is an
ordinary tag.

**A tag is an object, with a location of its own** (session 58): `cfg`'s
`final case class Tag(name: String, location: Location)`. A tag and the value it is on are often
written apart — in a block, `key: @t⏎  value`; in a merge, which may keep an earlier tag (§7); in a
graft or a directive's result, which keep the node's own (§6, §9) — and the level above, a decoder
refusing a tag it does not know, points at the tag, not at the value. Where a tag goes, its location
goes with it, the rules of which tag a node keeps untouched:

- In Psi, a tag written is located at its `@`, a `SourceLocation`. One a whole-value `$path` grafts
  with its node stays where it was written, not wrapped in a `ReferenceLocation` as the node is:
  the node's location says how it came, the tag's where to change it.
- A tag on a node a directive's handler gave is wrapped in a `DirectiveLocation`, as that node's
  location is (§10), so that a tag read from another file names the call that brought it.
- A tag on a value given in JavaScript (`@h8io/psi`, `tagged(…)`) is located nowhere,
  `NoSourceLocation`, as the value is.
- In `impl/yaml` a tag's location is its node's, snakeyaml-engine marking no position of its own for
  it. `impl/hocon` has no tags.

Equality is a case class's, the location included, as a node's is; comparing by name is
`tag.map(_.name)`. `Tag` is also the place for a tag's arguments, should `@name(` ever be given them.

**Secrets** (session 60) — `!` right before a value makes it secret: a password, a token, a key,
anything that must not reach a log, which is where a configuration lands when a program writes out
the tree or an error about it. Secrecy is a property of the value, as a tag is, and rides with it.

```
db.password: !"p@ssW0rd"
api.token: !#env(API_TOKEN)
password: !#env(DB_PASSWORD, optional: true)
signing: !#yaml(file: keys)
key: !'C:\keys\k1'
```

- **Where it is written.** `!` touches what it marks, and marks a value that is not a bare scalar:
  one in quotes of any kind, `"…"`, `'…'`, `"""…"""`, `'''…'''`; a substitution, `$path` and
  `$?path`; a directive call; a block, `{…}`; a sequence, `[…]`. After `key:` at the end of a line,
  as a tag may stand there, `key: !` marks the block indented below it, and so does `- !` an
  element's block. A tag goes before it, `@t !"x"`. A bare scalar takes none: `!hunter2` is the
  text `!hunter2`, as it was, so a secret literal is written in quotes. `!` twice, `!` before a tag,
  and `!` with nothing it can mark after it are errors. A `!` before an injection, `!$a*`, marks
  what it puts; an argument is no place for one, marked or not (§6). In quotes nothing is marked part by part: the string is marked whole,
  `!"jdbc:{$host}"`.
- **What it reaches.** Every scalar of the value, at any depth: a map keeps its keys and a sequence
  its length, visible, and only the scalars are hidden. `null` is no secret, having no text to hide,
  and a tag is not hidden.
- **It spreads**, so that no way through the tree sheds it: a graft or an injection copies it with
  the scalars; a string with a secret part is secret whole; a formatter's result is secret when
  what it was given held a secret, a block's value or a node found; and every scalar a directive
  gives is secret when any of its arguments held one, the handler being free to give an argument
  back. `#env` and `#prop` mark nothing by themselves: most variables and properties are not
  secret, and the file says which are.
- **What it hides.** The value is the program's to read, `value` as for any scalar; only what writes
  the tree out hides it. `Render`, and the views' `toString` with it, write a secret scalar
  `!"***"`, which no longer reads back as the value, by design, and a scalar's own `toString` shows
  `***` for its text. There is no way to write the tree out with its secrets: one would end up in a
  log. Equality is untouched.
- **In `cfg`.** A secret is a kind of scalar: `IScalar` becomes a sealed trait, its `id`, `tag`,
  `value` and `location` `def`s, with two implementations, `IScalar.Plain`, a case class, and
  `IScalar.Secret`, so that the property and its masking are one for every loader. A program's `case
  s: Node.IScalar[?]` goes on reading a value a file has since marked: a program does not need to
  know a scalar is a secret, the tree hiding it, and the type is for the loaders, `Render`, and a
  handler building one. The companions `IScalar` and `Scalar` keep an extractor of four, `IScalar(_,
  _, value, _)` matching either kind as it matches a scalar now, and give no `apply`: a node is
  built as the one or the other class, the loader choosing. The extractor's result is a `Some`, so
  that a match on it stays exhaustive; `None`'s and `Null`'s become so too. `IScalar.Secret` is a
  final class, not a case class: a case class is a `Product`, whose `productIterator` and
  `productElement` hand the value to whatever prints through them — pprint, mdoc, structured
  loggers, derived encoders — past any `toString`. Its `equals` and `hashCode` are its own, a secret
  and the same text in the clear being two values, and its `toString` shows `***` for the text. Only
  `impl/psi` builds secrets for now; `impl/yaml` and `impl/hocon` have no spelling for one (§13 item
  17). A handler gives a secret by building an `IScalar.Secret`, as it gives a tag; in JavaScript,
  by a helper as `tagged(…)` is. The two classes nest in the companion `IScalar`, and their aliases
  with no path type, `Scalar.Plain` and `Scalar.Secret`, in `Scalar`: Java cannot name a class
  nested in a Scala object, which costs a program in Java nothing, none needing to tell a secret.
- **A map and a sequence** Psi loads are no `Product` either: the tree they view holds the text of
  the secrets in it (session 70).
- **An argument of a call inside a marked value** is a secret to what is given it, a formatter in it
  and its handler (session 70).
- **Errors** do not quote a secret, nor what follows one on its line (§11).

## 6. Directives

The extension point, and the reason `include` is not a keyword. A directive is

```
#name(arg: value, arg: value)
```

The `#` is the C preprocessor's, and for the same reason: directives are expanded while parsing,
before merging and substitution (§8). A value starting with `#` is written in quotes
(`color: "#fff"` — unquoted it is a call of an unknown directive `fff`); inside an unquoted scalar
`#` is ordinary. A pasted YAML or HOCON comment fails loudly: `# text` is a directive with no name.

**A directive and a substitution follow one rule of where they stand** (session 35): a call does
wherever it stands what a substitution standing there does, what the call gives in place of what
the substitution finds, and the other way round. What sets them apart is when: a call is expanded
before merging, a substitution resolved after it (§8), and only what follows from that differs —
a call may stand at the root, where an injection would refer to the tree it builds (§9). A late
call, one whose arguments hold a substitution (below), is resolved with the substitutions, and
nothing sets it apart from one. What is
merged with either at its key merges once it is known, as `:` merges (§7, session 36). In quotes
the rule holds as well (session 48): `{#…}` concatenates as `{$…}` does. The one exception left is
an unquoted scalar: a substitution concatenates there, `jdbc:$host/db`, and a call does not, `#`
inside an unquoted scalar being ordinary.

A directive may appear in three positions:

- **statement position**, inside any block or at the top of a file, marked with a `*` as an
  injection is (session 42): `#include(file: "x")*` must produce a map, which is merged into the
  enclosing block at the point where it appears, so fields below it override it. Unmarked there it
  is an error, as `$a` is;
- **value position**, on the right of `:` or as a sequence element — it produces a single node,
  after a key, after a `- ` and as an element of `[…]`, whatever it gives. Marked, `- #d(…)*` and
  `[…, #d(…)*, …]` put the elements of a sequence it gives, and `a: #d(…)*` a node of what it gives,
  as a substitution with a `*` does (§9);
- **in a string**, `"…"` or `"""…"""`, written `{#name(…)}` (session 48): what it gives is part of
  the scalar, as what `{$path}` finds is in a concatenation (§9). Its arguments are read as they
  are outside quotes (session 50): a `"` or a `}` in an argument closes neither the string nor the
  call, so `"{#env(name: "HOME")}/logs"` is one string, and a call left open at the end of the
  string is an error. Early, it is expanded in phase 1, and what it gives is checked there too
  (session 49): it must be a scalar, an error at the call otherwise, `null` included, as for a
  substitution in a concatenation, and reported with the errors of the syntax and the directives
  (§11); late, it is made in phase 4 and checked then, its error in the second batch. Its text
  joins the concatenation in phase 4 (§8). *Nothing* reads as the empty string, as `{$?path}`
  finding nothing does. A `*` there, `{#d(…)*}`, is an error, a string being neither fields nor
  elements.
- **in a string with a formatter**, `{#name(…); f(…)}` (session 51): what the call gives, any
  node, a scalar, `null`, a map or a sequence, is formatted as what a substitution finds is (§9),
  and the text the formatter gives is part of the scalar. So `"{#yaml(file: hosts); join(",")}"`
  joins the hosts a file lists. The formatter is written as after a path, a chain of transformers,
  and read and checked with its arguments and types in phase 1 as there; its chain is applied in
  phase 4, with the concatenation, whether the call is early or late, since a source a handler
  parses holds substitutions that only phase 4 resolves. A call that gives nothing calls no
  transformer and reads as the empty string, as `{$?path; f}`. `{#d*; f}` is an error, as
  `{#d*}` is.

A directive name follows the key rule, as a tag name does (§5): bare if it matches
the key pattern, in backticks otherwise — ``#`my.directive`(…)``. One rule covers every name
in the language: keys, path segments, tags and directives.

**`#name` alone is a call with no arguments**, the same as `#name()`, as a transformer with none is
written without parentheses (§9). When there are parentheses, the `(` touches the name: `#name (…)`
and `#name` with `(` on the next line are errors that say to move it.

Arguments are separated like everything else, by `,` or a newline, so a long directive can be split
across lines. The rules are a block's (§3): a run of newlines with at most one `,` is one
separator, a trailing one is allowed, an empty argument is an error, and newlines after `(` or
before `)` are no argument.

**A named argument is written as a field is, `name: value`**, and follows the rules of `:` (§3):
whitespace or the end of the line after it, so `#x(a:1)` is an error with a hint, as `a:1` is in a
block. The handler gets its arguments as a map (below), and they are written as one: Psi has one
way to pair a name with a value. `=` is no part of the syntax; `#x(a = 1)` is an error that says
to write `:`. An argument may also be positional — a value alone, going to the handler's
parameters in order — and positional arguments come before the named ones, as in Scala; transformers
take arguments the same way (§9), literals only.

A parameter name follows the rule of every other name: bare if it matches the key pattern, in
backticks otherwise, ``#x(`odd name`: 1)``. An argument given twice by name, or a positional one
after a named one, is an error the parser reports; one given by position and again by name is
reported where the handler's parameters are known (plan step 10), as for transformers (§9).

**An argument is any value a field can have** (session 50), the user's call, so that what may
stand after `name:` in a call is what may stand after `key:` in a block, and nothing is to be
looked up: a scalar of any kind, `"""…"""` and `'''…'''` included, `null`, a tag, a block
`{…}`, a sequence `[…]`, a substitution and a call, with everything each of them may hold, `*`
inside a block or a sequence among it. A named block is written as a field's is, `opts { … }` as
`opts: { … }`.

- **Braces only.** Indentation means nothing inside a directive's `(…)`, as in Scala 3's
  parentheses (§4), so a block or a sequence in an argument is written in `{…}` or `[…]`, and a
  `- ` element or a value on the line below its `:` is an error there; inside a `{` it opens, a
  block is laid out as anywhere, indentation included.
- **`)` ends an unquoted scalar inside a call's parentheses**, as `}` and `]` do everywhere:
  `#d(x: a)b)` is `a` and then a stray `b`, and a value holding `)` is written in quotes.
  Outside a call `)` stays ordinary, `a: f(x)` the scalar `f(x)`.
- **No `*` at the top of an argument**, `#d($a*)` or `#d(#e*)`, an error: the arguments are a map
  of values, with no fields or elements of their own to inject into. In a block or a sequence an
  argument holds, a `*` is what it is anywhere.
- **A call in an argument is expanded first**, `#d(x: #e(…))` or `#d(x: [#e(…)*])`, its result in
  the argument as it would be at a key, the outer call made with what it gave.
- **A scalar reaches the handler as a string** (below), as everywhere in `cfg`: `true` and
  `"true"`, `2` and `"2"`, `1.5` and `"1.5"` arrive the same; a tag as the node's.

Formatters (§5, §9) keep literals alone: one is read inside `{$…}` or on a block's opening line,
where it has no place for a value of its own.

**An argument may hold a substitution** (session 48), the user's idea:
`basic-auth: #md5($secret.login, $secret.password)`. It is written as a value is: `$path` or
`$?path`, or a string in `"…"` holding `{$…}`, `#d(url: "https://{$host}/x")`, a formatter
included, at the top of the argument or at any depth in a block or a sequence it holds,
`#d(hosts: [$a*, b])` (session 50). A call with one is **late**: directives are expanded before
merging and a substitution is resolved after it (§8), so the call cannot be expanded until what
its arguments refer to exists, and is resolved in phase 4 instead, as a substitution standing
where it stands would be. A call whose arguments hold no substitution is expanded early, as before.
Which of the two a call is is read off its text and the calls in its arguments, expanded first
(session 50): one whose result holds a substitution, or is late itself, makes the call around it
late, so `#d(x: #include(file: y))` is late when `y` holds a substitution.

- **What an argument finds is passed as found**, whatever it is, the user's call: a scalar, `null`,
  a map or a sequence, resolved, as a graft would take it and a formatter is given it (§9), keyed by
  its parameter, its location a `ReferenceLocation`. A string with `{$…}` in it gives the string.
  What the handler can take is its own business, and an error of its own reports the rest, as for
  a formatter.
- **An optional substitution finding nothing gives no argument**: the parameter is then as if not
  given, its handler's default applying, and a required one missing an error at the call. In a
  string, `{$?…}` reads as the empty string, as anywhere.
- **The arguments are checked against the parameters in phase 1**, as an early call's are: one to
  no parameter, given twice, or positional after a named one. A required one missing is known there
  unless an optional substitution could give it, and is then reported in phase 4.
- **A late call is resolved as a substitution standing there would be**: its arguments first, then
  the handler, and what it gives placed as an early call's fragment is, at a key, after a `- `, in
  `[…]`, injected with a `*`, or in a string as `{#…}`. A fragment parsed from a source has its
  directives expanded and its substitutions resolved then, in the same phase. Merged over what is at
  its key, its fields merge as written, a `:=` among them replacing what stands there (§7).
  So everything said of a substitution there holds of it: a merge with it waits for it (§7, session 36); a lookup through
  it waits too; one among the fields of the root, `#d($a)*`, is an error, an injection there
  referring to the tree it builds (§9); and a cycle through its arguments, `a: #md5($b)` with
  `b: "{$a}x"`, is a cycle of substitutions, named as one (§11). It counts against the depth, size
  and read limits as an early call and a substitution do (§11).
- **Its errors come in the second batch** (§11), its handler's failure, a required argument an
  optional one left out, and the errors of a source it parsed, which wait for phase 4 as the call
  does.
- **A late call is made once where it stands**, and a graft of it copies what it gave: a handler is
  expected to give the same for the same arguments. Two calls with the same arguments in two places
  are two calls.
- **Every directive may be called late** (session 50), the user's call: a rule with exceptions
  would have to be looked up to be known, where one for all is known once read. No handler
  declares that it takes late calls, and a loader has no switch to refuse them: one for input it
  does not trust turns reading off (below), which covers the late call with the early. So
  `#include(url: $endpoint)` reads a URL the config computes, which no line of the text shows; a
  handler written with literals in mind gets a map or a sequence from a late call, and reports
  what it cannot take as an error of its own.
- **A late `#include` brings its keys in phase 4**, as an injection does: a lookup through the block
  it stands in waits for it, and one that only what it brings could answer, the target computed
  from a key the included source sets, is a cycle of substitutions (§11).
- **A late call parses its source on the stack of the one it stands in** (cycles, below): the chain
  of sources that led to a call is kept with it until phase 4, so that a late `#include` of a source
  already on it is a `DirectiveCycle` naming the chain, as an early one is, and the stack's 64 levels
  are counted across both phases.

`{$` and `{#` in the arguments of a block's formatter stay errors, and `$path` there too, each
read as the text written: its opening line has no place for a substitution (§5).

Directives are an open set. The loader is built with a set of handlers; the format itself only fixes
the call syntax. An unknown directive is an error, never a silently ignored field — otherwise a typo
in a directive name becomes a config silently missing half its content.

**A name means one thing, or nothing** (session 13). A loader's directives are added to the built-in
`#include`, and registering a name twice is an error when the loader is built, `include` included:
no handler can silently shadow another, and `#include` means what this section says under every
loader that has it, a library's `reference`, read by the program's loader (§8), included. A loader
can instead *disable* a name, whether a handler for it exists or not: a call of it is then a
`DisabledDirective`, not an `UnknownDirective`, so a reader learns that the directive was turned off
rather than misspelled. Disabling is final. Registering a disabled name, before or after disabling
it, is an error when the loader is built, so a handler cannot bring a directive back; disabling a
name twice counts once. A loader for input it does not trust turns reading off as a whole instead,
`disableReading` (below), which disables `#include`, `#text` and `#base64` and every read through the
context.
Both restrictions can be lifted later without breaking a v1 file.

**The loader is built by a builder** (session 19): `Psi.builder.withDirective(name, handler)
.disableDirective(…).disableReading.withSystemProperties(…).build`, the formatters joining in session 38 (§9), and
the markers in plan step 10b until session 59. **The name a handler is called by is given where it is registered**
(session 38), `withDirective("yaml", YAML)`, `withTransformer(name, handler)` (`withFormatter`
until session 56), not held by the handler: the
name is the syntax of the files, and the files are the loader's, so the author of a handler does
not dictate it, and one handler may be registered under two names. A handler's own message
therefore does not name it; the report puts the name it was called by in front (§11). The
built-in names stay fixed. The default decoders and encoders of a formatter's chain (§9) are
registered by the type they take or give, not by a name, `withDefaultDecoder(decoder)` and
`withDefaultEncoder(encoder)`, a file never naming them. `build`
gives every error of the configuration at once — a name registered twice, a disabled name
registered, a handler declaring a parameter twice — or the loader, with `apply(urls*)` and
`parse(name, text)` as `Psi` has; `Psi` itself is the loader with nothing added. The overrides of
§9 come from `sys.props`, read at every load, unless the builder is given a map, an empty one
turning them off, as a loader for input it does not trust would.

**A handler's contract** (sessions 11, 19). A handler declares its parameters, each by name and
whether it is required, and gets the arguments as a `Node.IMap` keyed by them, positional
arguments already laid out over the parameters in order, as a transformer's are (§9); so the map
never mixes the two. An argument to no parameter, given twice, or a required one missing, is
reported as for a transformer, and the handler is not called. A scalar arrives as a string, as everywhere in
`cfg`: `true` and `"true"`, `2` and `"2"` arrive the same; a block or a sequence as the node it is,
resolved; a substitution as the node it finds (above); and reading one, and reporting an argument
it cannot read, is the handler's job. It gets as well a *context*: the call's location,
the name and URL of the source the call stands in (a source given as text has no URL), and a way to
parse another source; and, from session 39, `#include`'s search for a target — the parameters
`file`, `resource`, `url` and `optional`, and from the arguments given for them each candidate in
turn, a file or a resource with no extension with each of the extensions the handler names, opened
by a function the handler gives, the first it opens the result; a candidate known not to be there,
a file, not opened, and one not known to be, a URL from elsewhere, not there when opening it fails
as not found, the next then opened, so that a file its permissions deny, which Java reports as not
found too, is told from one that is not there; nothing for an optional target with no candidate
there, `#include`'s error otherwise — and a way to read a URL's bytes through the load's read limit
(§11).

What a handler gives back is an error of its own, reported as the directive's failure at the call, or
*nothing*, `Fragment.None` (session 34), or a *fragment*: Psi's own unexpanded tree, opaque to the handler, which it gets in one of
two ways:

- from its context, by parsing another source — what `#include` does. A substitution in that source stays
  unresolved until phase 4, so an included file may still refer to the file that included it (§8).
  A source that cannot be read is handed back to the handler to decide on, so that an optional
  include can give nothing; every other error in it, and a cycle, goes with the fragment, which
  comes with what was read, and is reported, with the errors of every source, where the fragment is
  used. A fragment is a value: a handler may keep one and give it back again, in the load it was
  made in or a later one, and its errors come back with it; one parsed and not given back reports
  nothing. An error found twice in one load, as through a source included twice, is reported once;
- from a `Node` it built — such a fragment holds no substitution. Its ids are dropped: where the
  fragment lands is the directive's position. Its locations are kept as origins behind the call,
  as a reference keeps them behind its site (§10): `app.psi:1:4 (#yaml from db.yaml:3:8)`.

In statement position, `#d(…)*`, the fragment must be a map, merged into the block where the call
stands as the fields it holds would be if written there; in value position any node, standing as one,
and a sequence putting its elements among the elements of a sequence when the call is marked,
`- #d(…)*` (§9). *Nothing* adds no field
in statement position and, in value position, drops the field or the element, as `$?…` with
nothing to graft does (§9), early as late: a `:=` before it drops what stands at its key, and a
dotted key makes the maps before its last (session 71). In a string it reads as the empty string.

**Cycles, for every directive** (session 19). Every cycle runs through the context's way to parse
another source, which the framework keeps a stack of. Two sources are the same when their keys are:
a URL's is its URI, normalized, and for a `file:` one the file's real path, so `..` and symbolic
links do not hide a cycle; a source given as text is keyed by its name. Parsing a source already on
the stack is a `DirectiveCycle` at the call that closes it, naming the chain; and a stack 64 deep is
an error, as a backstop for a key that changes on every step (`?n=1`, `?n=2`, …), fixed in v1. A
source parsed twice not through itself, a diamond, is no cycle: it is parsed again each time.

**A tag before a directive in value position** replaces the tag of the node it produces, which keeps
its own when none is written, as a tag before a whole-value `$path` does with the grafted node's (§9):
`a: @t #include(…)`. Before an injection among fields or elements, `#d(…)*`, a tag is an error, the
fields and elements keeping their own, and after a key, `a: @t #d(…)*`, it goes to the node made (§9).

`#include` is built in, reserved and possibly disabled (above), as `#text`, `#base64`, `#prop`,
`#env` and `#now` are (below):

```
#include(file: "conf.d/extra")*             // relative to the including file's URL
#include(file: "local", optional: true)*    // missing file is not an error
#include(resource: "reference")*            // classpath, JVM only
#include(url: "https://…")*
```

Exactly one of `file` / `resource` / `url` is required, and `optional` is `true` or `false`, `false`
when not given (session 20):

- **`file`** is a path. A relative one resolves against the URL of the including source, whatever
  that URL is — a file, an entry of a jar, a web page — and never against the working directory,
  with one exception: a source given as text has no URL, and a relative path in it resolves against
  the directory the application runs in. A source it includes has a URL, so the paths in that one
  resolve against it again. An absolute path is a file of the file system. A path is read as the
  system the program runs on reads one, its last segment included (session 30); resolved against a
  URL, it is a URL's path, separated by `/`.
- **`resource`** is a name on the class path, read through the thread's context class loader, or
  the one that loaded Psi when the thread has none.
- **`url`** is an absolute URL, read as it is written.
- **Reading a URL times out** (session 24), whether `#include` reads it or the loader is given it:
  10 seconds to connect, 30 for each wait for the next bytes. A target that goes past either is
  unreadable, an error, optional or not; with no timeout, a server that never answers held the load
  forever. The read timeout bounds a wait, not the whole read; what bounds the whole read is the
  read limit (§11).
- **A `file` or a `resource` with no extension** — no `.` in its last segment — is looked for as
  `.Ψ`, `.ψ` and `.psi` in that order, and the first found is read; they are one format under
  three names, so nothing is merged. A `url` is never extended.
- **`optional: true` tolerates only a target that is not there**: no file, no resource, a page not
  found. A target that is there and cannot be read, or is not UTF-8, or does not parse, is an
  error, optional or not.
- **Its failures are errors of its own**, carried by the `DirectiveFailed` at the call: the target
  not found, unreadable, or not a path or URL at all, and the arguments not giving exactly one
  target or an `optional` that is neither `true` nor `false`.
- The source it reads is named in locations by the URL it resolves to, extension included (§10).

Include cycles are reported as an error rather than looping, as every directive's are (above).

**`#text`** (session 61), the user's idea, is built in too: a file read where the call stands, its
whole text one scalar — a certificate, a query, a template, or a password a container is given as a
file, `/run/secrets/…`, which is how Docker and Kubernetes advise passing one rather than in the
environment.

```
cert: #text(file: "tls/ca.pem")                         // relative to the calling source's URL
password: !#text(file: "/run/secrets/db_password")      // a secret, as `!#env(…)` is
motd: #text(resource: "motd.txt", optional: true)       // not there: the field is left out
```

- **The target is written as `#include`'s is** (above): exactly one of `file`, `resource` and
  `url`, and `optional: true` for one that is not there; resolved, read with the timeouts and
  through the read limit (§11), and failing with the same errors. **No extension is looked for**:
  `file: motd` reads `motd`, text having no extension of its own to try.
- **The text is the file's as it is**, the user's call: its bytes decoded as UTF-8 and nothing
  changed but a byte order mark at its start, skipped as at the start of a source (§3), being how
  the file is encoded and not what it says — a final line break, `\r\n`, U+FEFF past the start and
  any other character stay in the value, as they stay in what `#env` gives. So `echo pw > pw`
  gives `pw` and a line break, and dropping it takes a transformer of the program's (§9);
  `caveats.md` says so. A file that is not UTF-8 is an
  error, optional or not. Binary content is `#base64`'s (below), session 63 taking it out of `#text`.
- **A scalar with no tag**, located at the call with the file behind it (§10): `app.psi:1:7
  (#text from motd:1:1)`. It marks nothing of its own: a secret is written `!#text(…)`, as a secret
  from the environment is `!#env(…)`, and standing in a value marked `!` the call names no origin,
  `(#text from ***)`, as any call there (§11).
- **Where it stands it does what any call does** (above): a value at a key or in a sequence, a part
  of a string, `"Bearer {#text(file: token)}"`, what a formatter is given, early or late. A scalar
  among fields, `#text(…)*`, or among elements, `- #text(…)*`, is an error, as for any call giving
  one.
- **In JavaScript** no file is read: `#text`, as `#include`, is not there, its name reserved.

**`#base64`** (session 63), the user's idea, is built in too: any file read where the call stands,
its bytes in Base64 as one scalar — a keystore, `.p12` or `.jks`, a certificate in DER, a key,
what a program decodes back to bytes, and how Kubernetes writes a secret's data.

```
keystore: !#base64(file: "tls/store.p12")               // a secret, as `!#text(…)` is
trust: #base64(resource: "trust.jks", optional: true)   // not there: the field is left out
```

- **The target is written as `#text`'s is** (above): as `#include`'s, with no extension looked for.
- **The bytes as they are**: nothing skipped, a byte order mark included, nothing checked; an empty
  file gives the empty string.
- **The standard Base64 of RFC 4648**, mine: the alphabet with `+` and `/`, padded with `=`, on one
  line — what Java's `Base64.getDecoder`, JavaScript's `atob` and `base64 -d` read. The URL-safe
  alphabet and MIME's lines of 76 characters wait for a case: a parameter for either, added later,
  breaks no file, though not one named `url`, a target's.
- **A scalar with no tag**, located at the call with the file behind it (§10), `app.psi:1:11
  (#base64 from store.p12:1:1)`, marking nothing of its own: a secret is written `!#base64(…)`,
  as what such a file holds usually is. Where it stands it does what any call does, as `#text`.
- **Its size** is a third more than the file's, and nothing bounds it but the read limit (§11),
  which counts the file's bytes.
- **In JavaScript** no file is read: `#base64`, as `#text`, is not there, its name reserved.

**Reading turned off** (session 61), the user's call: `disableReading` on the builder is the one
switch a loader for input it does not trust needs, where disabling `include` by name would let in
every directive that reads and is added later, `#text` the first.

- It disables `#include`, `#text` and `#base64` (session 63), a call of any a
  `DisabledDirective`, as `disableDirective` of each would, and as final: no such name can be
  registered anyway.
- It turns off the context's reading (above), the search for a target and the reading of a URL's
  bytes, for every handler, mine: a loader's `#yaml`, `#hocon` or one of the program's own reads
  nothing either, the context failing it as a target that cannot be read, with a message saying
  that reading is turned off, which the handler reports as its failure at the call. A handler that
  opens a URL past the context is the program's own code, which no switch reaches.
- What the program gives the loader itself is read as before — `apply(urls*)`, `standard()`'s
  references, `withReferences(…)`: the switch is about what a source makes the loader read.
- `#prop` and `#env` read no file, and are turned off apart, by the maps the builder is given
  (below).

**`#prop` and `#env`** (session 25) are built in too: a value set at launch, read where the call
stands, which is the only way one reaches a source (§9).

- **`#prop(name)`** gives the system property `name`; **`#env(name)`** the environment variable
  `name`. A name with a dot is quoted, `#prop("app.port")`, as any argument that is not a bare
  name. The value is a scalar, a string with no tags of its own, located at the call with the
  property or the variable behind it (§10).
- **`#prop` gives a map when no property has the name**: every property whose name starts with
  `name.`, the rest of its name split at its dots into keys, in order of their names —
  `#prop("java")` gives `java.version` as `version` and `java.vm.name` as `name` in a block `vm`.
  A property that is the name exactly wins over those under it; under it, one that has a value
  and properties under it too, so that it would be a scalar and a map at once, is an error. In
  statement position, `#prop("java")*`, the map's keys stand in the block, as a fragment's do. `#env` gives only a
  scalar: an environment variable's name has no structure.
- **A value not set is an error**, unless the call says otherwise: `optional: true` gives nothing,
  which drops the field — so that an earlier definition of the key stands, and `port: 80`
  followed by `port: #prop(port, optional: true)` is a default — and `default: …` gives the
  default, located where it is written. Both at once are an error, as is an `optional` that is
  neither `true` nor `false`.
- The values come from `sys.props`, read at every load, and `sys.env`, or from the maps the builder
  is given, `withSystemProperties(map)` and `withEnvironment(map)`. A loader for input it does not
  trust turns `#env` off, or gives it an empty map: the environment often holds secrets, and a
  value read is one a program may show.

**`#now`** (session 62), the user's idea, is built in too: the moment of the load, one for all of it, written in
ISO 8601 — a time a program stamps a run with, `started: #now`, or puts in a name,
`"report-{#now("UTC")}.csv"`.

```
started: #now                         // 2026-12-18T14:05:03.123+03:00, the local zone's offset
utc: #now("UTC")                      // 2026-12-18T11:05:03.123Z
there: #now(zone: "Asia/Tokyo")       // 2026-12-18T20:05:03.123+09:00
fixed: #now("+05:30")                 // 2026-12-18T16:35:03.123+05:30
```

- **One moment a load**: the clock and its zone are read once, as the load's directives are made,
  after the sources the loader is given are read and before the first directive runs, and every call of the load gives that moment — in every source, in a source read twice, early and late. Two calls reading
  the clock apart would give one run two times, `a: #now` and `b: #now` differing by microseconds.
- **Written with its offset, always**, the user's call: `2026-12-18T14:05:03.123+03:00`, `Z` for
  UTC, never a local time with no offset, which names two moments in the hour a clock is turned
  back and loses its meaning once it leaves the machine. **Cut to the millisecond, three digits
  always**, as JavaScript's `toISOString` writes, so that values of one length compare as strings
  and parse by one pattern — where Java's `toString` writes as many digits as the clock gives, and
  none when they are zeros. No zone name in brackets, `[Europe/Moscow]`, which Java's
  `ZonedDateTime` writes and ISO 8601 does not have.
- **`zone`**, optional, positional or named, is where the moment is written: an IANA name,
  `Europe/Moscow`, `UTC` or `Z`, or an offset, `+03:00`. Not given, the zone is the clock's, which
  is the system's default unless the builder is given another (below); in a container that is
  usually UTC, and `caveats.md` says so. An abbreviation, `MSK` or `EST`, is no zone, being
  ambiguous, and a zone not known is an error at the call, `UnknownZone`.
- **The clock** is the system's, or the one the builder is given, `withClock(clock)`, a
  `java.time.Clock`: a test fixes the moment through it, as a run that has to repeat an earlier one
  does; its zone is the default one.
- **A scalar with no tag**, located at the call with the clock behind it, `app.psi:1:10 (#now from
  the clock)`, and marking nothing; where it stands it does what
  any call does (above), late too, `#now($zone)`. It reads nothing, so `disableReading` leaves it
  alone; `disableDirective("now")` turns it off, as any built-in.
- **In JavaScript** there is no `java.time`, and taking it in, with its zones, is a dependency
  and the weight of a database of zones in the package: `#now`, as `#include`, is not there, its
  name reserved, the user's call; one on `Date` and `Intl` can come when it is asked for.
- **Not a file name on Windows**: `"app-{#now}.log"` holds colons, which Windows takes in no file
  name; `caveats.md` says so. A pattern to write it by, a parameter added later, breaks no file.

**Importing YAML and HOCON** (session 39): a YAML or a HOCON file read where the call stands, its
tree what the call gives, by directives from two modules of their own, `cfg-psi-yaml` and
`cfg-psi-hocon`, each built on its format's loader and on `cfg-psi`. Psi itself depends on nothing
but `cfg`, and a program that reads YAML or HOCON alone takes no Psi with it.

- **One directive a format**, `#yaml(…)` and `#hocon(…)`, registered under a name of the loader's
  choosing (`withDirective("yaml", …)`), not `#include` choosing a reader by the extension.
- **The target is written as `#include`'s is** (above): exactly one of `file`, `resource` and `url`,
  a file relative to the source the call stands in, and `optional: true` for a target that is not
  there, with the same errors. The context gives every handler that resolution (below), so that no
  handler writes it again. A `file` or a `resource` with no extension is looked for as `.yaml` and
  then `.yml` by `#yaml`, as `.conf`, `.json` and `.properties` by `#hocon`, the syntaxes HOCON
  takes; the first found is read, where Typesafe Config's own search merges every one it finds.
- **What it gives is the file's whole tree**, a fragment made from a `Node`: no Psi substitution
  in it, its own resolved inside it; its locations behind the call's (§10), `app.psi:1:4 (#yaml from
  db.yaml:3:8)`; every value a string. Where it stands it does what any call does (above): its map's
  fields in statement position, `#yaml(file: "db")*`, any node in value position.
- **A YAML file may hold any node at its root** in an import, a sequence or a scalar as well as a
  mapping, where `cfg-yaml`'s own loader takes a mapping alone; the rest is that loader's: the core
  schema, merge keys, an alias that makes a node contain itself an error, 256 levels at most, and
  the tags written, which become Psi's. Its bytes are read through the load's read limit (§11), in
  any encoding YAML allows.
- **A HOCON file is resolved on its own**: its substitutions inside it, with no system property, no
  environment variable and no `reference.conf` — not `ConfigFactory.load`, which lays the system
  properties over a file and would set values at launch past `#prop` (§9, session 25). Typesafe
  Config reads it, and the files its `include`s name, itself, past the load's read limit; and it
  recurses with no limit (§13 item 10), so an import of HOCON is for trusted input only, the one
  exception to Psi's rule that no input overflows the stack. HOCON has no tags.
- **Its errors are one**: a file that cannot be read or parsed is the directive's failure at the
  call, its message what the reader said of it, line included.

## 7. Merging

Deep merge, last one wins — maps merge recursively, scalars and sequences are replaced wholesale.
The same rule applies in all three places it is needed, so there is one behaviour to learn:

- duplicate keys within one file,
- a directive's result against the block it lands in,
- the N URLs passed to the loader.

This follows the call already made for `impl/yaml`. `null` is a value like any that is not a map:
`a: null` replaces a map with `:`, and a map after it replaces the `null`.

**The three are one fold.** Every field is merged in turn into the map built so far, a block into
the map already at its key, and a later source goes on where the one before it ended. A dotted key
is a nest of blocks — `a.b.c: v` is `a { b { c: v } }`, each block standing where its key segment
is written — so `a.b.c: 1` and `a.b.d: 2` define `a` and `b` twice each, and merge them.

**Key order** is the order of first appearance, as in `impl/yaml`, within a mapping and over sources
(session 72). A key keeps its place when a
later value replaces its own, `:=` included, and holds one even when a substitution or a call at it gives nothing:
a later value takes it (session 72). What an import adds comes in the order its format
gives: a YAML file's as written, `#prop`'s block sorted by name, a HOCON file's in none, Typesafe
Config keeping its objects in hash maps.

**Location of a merged map.** A map defined in one place carries that place: the `{` of its block,
or its key segment in a dotted key. A map defined in several, merged, carries every one of them,
the latest first (§10): an error about the map as a whole points first where it was defined last,
usually the file closest to the application, and lists the rest. `:=` starts the list anew. The root
of a load lists the start of each source.

**Tags in a merge** (session 37). When two maps merge, the result carries the tag of the later if
one is written there, and the earlier's otherwise. Being untagged is not a reason to drop a tag:

```
routes: @ordered { a: 1 }
routes { b: 2 }            // @ordered { a: 1, b: 2 }
routes: @sorted { c: 3 }   // @sorted { a: 1, b: 2, c: 3 }
```

A replaced value carries only its own tag; with `:=` that holds for maps too. So
`timeout: @duration 5s` followed by `timeout: 10s` leaves `timeout` untagged: a scalar is replaced,
not merged. `:=` is also the only way to drop an inherited tag in v1 — it drops the fields with it.
A finer tool is reserved, not designed: `@-name` (§5).

**A secret stays one** (session 60). A key whose value is secret keeps the property: every later
definition that replaces the secret is written with `!`, or it is an error, `SecretOverridden`, at
the later value, naming where the secret was. So a `reference` that marks a password cannot have an
`application` set the real one in the clear, the case the mark is for above all:

```
password: !"changeme"
password: "real"          // an error: write it !"real"
password: !"real"         // secret
password: null            // allowed: null hides nothing
```

- What is checked is what is written: the later value carries its own `!`, whatever it would find,
  so `password: $x` over a secret is an error even when `x` is secret, and `password: !$x` is not.
  A reader sees the `!` at every definition of a secret.
- A map merged into a map is checked key by key: a key new to the earlier map is free, one whose
  value held a secret is checked in turn. A value that replaces one holding a secret outright, a
  sequence, a scalar over a map, anything after `:=`, is marked as a whole, even when it drops the
  secret rather than replaces it: the property belongs to the key until a marked value takes it on.
- `null` is allowed unmarked, the one exception, and `$?x` finding nothing replaces nothing.
- What is checked of the earlier value is what is written too: a `!` in it, at any depth, or what a
  `!` marked once resolved. A value secret only by what a substitution or a call found, `a: $pw`
  with `pw` secret, is no secret to this rule when a value replaces it outright: that value is
  dropped as the sources merge, before anything is resolved, and resolving it only to look would
  report its errors, count against the limits and make its calls (session 60). What an early call
  gave is written by then, and is looked into whether injected after the key, `a: #include(…)*`, or
  not (session 70), or within a string: a string a call in it gave a secret is one marked, earlier or later
  (session 72). Where a substitution,
  an injection or a call replaces a secret, the check waits for what it finds, as a merge with one
  waits (below), and what it finds is checked by its own `!`, as written; inside a map merged key by
  key a value found secret keeps a secret one, there being no `!` to write at its key. The rule is
  one wherever the merge happens, in phase 3 or in phase 4.

**Explicit replacement — `:=`.** A field written with `:=` discards whatever the key held before and
takes the new value as is, with its own tag:

```
// reference.conf
pool { min: 1, max: 10, idle: 30s }

// app.conf
pool := { max: 4 }    // pool is { max: 4 }; min and idle are gone
```

With `:` the result would have been `{ min: 1, max: 4, idle: 30s }`, and there is no other way to drop
a key that an earlier source defined. For scalars and sequences `:=` gives the same result as `:`, so
in practice it matters for maps, and anywhere the author wants the intent to be visible.

- With a dotted key the operator applies to the last key only: `a.b.c := { … }` replaces `c` and
  merges `a` and `b` as usual.
- The operator is kept in the syntax tree until merging, and works in all three places listed above:
  `:=` in an included file resets what the including block held before the `#include`, and `:=` in
  the second URL resets what the first defined.
- With no earlier value `:=` behaves like `:`.
- `a := $b` is always allowed: whatever `$b` resolves to, nothing before it survives.

**A merge with a substitution waits for it** (session 36; sessions 3 to 35 rejected it). Merging runs
in phase 3 and substitutions resolve in phase 4 (§8), so when one side of a `:` merge is a whole-value
substitution, phase 3 cannot know whether it is merging two maps or replacing one value with another. It
keeps both as they are, layers at the key, and merges them once resolved, as `:` merges anything:
maps merge, the later tag if written, and anything else replaces what was before it. A call merges so
already, expanded before merging (§6); a substitution now does the same, only later.

```
a: $server
a { port: 1 }      // the fields of server, port 1 over its port; port 1 alone when server is no map

b { port: 1 }
b: $server         // server's fields over port 1 when it is a map; server alone when it is not

c: $x
c: 5               // 5, whatever $x turns out to be, as before
```

The same holds for `$?x`, which finding nothing puts nothing, so that `a: $?x` and `a.port: 1`
give `a { port: 1 }`, and `a: 1` then `a: $?x` gives `a: 1`, whatever stood before it (session 44), and for a block of injections alone (§9), calls in it included, and `a: $b*`:
what each injection finds or gives is known only once it is resolved. It holds at every depth of a recursive merge, and
`a.port: 1` is `a { port: 1 }` (§4). What a value that is no map replaces, layers before it
included, is not resolved, as what a value written over it is not; a lookup through the key, `$a.port`,
merges its layers first. `:=` replaces whatever stood there, as it always did. A block written over
such a layer is kept as written and merged once the layer is resolved, field by field, as it would be
where the substitution stands: a `:=` in it replaces at any depth, and a value in it replaces what is
before it in turn.

There is deliberately no append operator. Appending to a sequence or concatenating values is a job for
an expression in value position — `a: $b + $c` — which can be added later (§13); replacement
cannot be expressed any other way.

## 8. Phase order

1. Parse each source URL into a syntax tree, directives unexpanded.
2. Expand directives depth-first. `#include` parses the referenced source recursively and merges it
   positionally. Cycle detection lives here. A late call, one with a substitution among its
   arguments (§6), is left standing, as a substitution is.
3. Merge the input sources, last wins.
4. Resolve substitutions over the merged tree, and late calls with them, format what a formatter is given, merge what each
   injection finds into the block it stands in, and run each block's formatter over the value it
   stands for (§5, §9). A formatter's arguments are taken, and its chain's types checked, in
   phase 1 (§9).
5. Wrap the result as `Node.IMap[Id.Root]`.

Nothing overrides the merged tree from outside (session 25): a value set at launch comes in where
a `#prop` or `#env` stands, in phase 2.

The consequence worth stating out loud: because 2 runs before 4, an included file may reference
values from the file that included it and vice versa. An include target computed from a
substitution makes the call late (session 48): it is resolved in 4, and what it brings is not in
the tree until then, as what an injection brings is not.

**A program that names no source** (session 40) loads the class path's, as Typesafe Config's
`ConfigFactory.load()` does. `standard()` reads every `reference` on the class path, a library's
defaults, then over them the first `application` found, the program's own; `withReferences(urls*)`
reads the references, then the URLs it is given over them, for a program whose configuration is a
file — Psi reads no `config.file`, nothing set at launch reaching a load on its own (session 25).
`apply()` with no URL stays an empty tree, so that an empty list of files never reads the class path.

- `application` is looked for as `#include(resource: application)` looks: `.Ψ`, `.ψ` and `.psi`,
  the first found read, one file; with none, the references alone, and no error.
- `reference` is every copy of every extension on the class path: each library ships its own.
  The lowest go first, `.psi`, then `.ψ`, then `.Ψ`, so that `.Ψ` wins as it does in a search, and
  each in the order of the class path, which nothing fixes: two libraries setting one key are
  settled by the order of their jars, silently, as in Typesafe Config. It cannot be an error,
  libraries overriding each other's defaults on purpose.
- They are all sources of one load, merged in order and resolved once (phases 3 and 4): a
  reference refers to what the application sets, and the application to what a reference sets.
  A reference need not resolve on its own, as Typesafe Config requires of `reference.conf`; one
  that refers to a key only the application gives fails, without it, at the reference.
- A reference is read by the program's loader, its directives, its disabled ones and its limits:
  a library's own directive in its `reference` is unknown unless the program registers it.
  Resources are looked for with the thread's context class loader, as `#include`'s.

## 9. Substitutions

A substitution is written two ways, by where it stands (session 48): **`$path` outside quotes**, a
value or part of an unquoted scalar, and **`{$path}` inside `"…"` and `"""…"""`**, always part of
a string. There is no third spelling: `${path}` outside quotes is an error (§3), and inside quotes
it is text.

- `$path` in place of a whole value grafts the referenced node, whatever it is — scalar, block or
  sequence — after a key, after a `- ` and as an element of `[…]`. Marked with a `*`, `$path*`, it
  is an injection (below); alone among fields or alone on its line among `- ` elements, unmarked, it
  is an error.
- **A path is written as `Id.path` renders one** (§3), right after `$` or `$?`, with no
  whitespace: keys joined by dots, quoted in backticks when not bare, and indices into sequences in
  brackets — `$x.y[7].z`, `$a[0][1]`, ``$server.`odd key`[0]``. An index is a decimal with no
  leading zeros, as `Id.path` prints it, so `[07]` is an error. An index past the end of a sequence
  resolves to nothing, as a missing key does: an error for `$path`, an omitted field for `$?path`.
- **An index after a `-` counts from the end** (session 41): `$hosts[-1]` is the last element,
  `[-2]` the one before it. The one thing a path takes that `Id.path` never renders: the path is
  kept as written, and errors name it so, `hosts[-1]`, never the position it resolved to. `[-0]`
  and `[-01]` are errors, and `[-n]` before the first element is nothing, as past the last. Counting
  from the end needs every element: an injection or an optional substitution anywhere in the
  sequence is resolved, and the lookup counts as deep as that walk (§11). So an injection that needs
  the reference to know where the end is — the reference itself, `a: [x, $a[-1]*]`, or one it is
  found through, `a: [x, $b*]` with `b: $a[-1]` — is a cycle, reported as one of counting from the
  end. An element that is no injection is one element whatever it finds (session 42), so
  `a: [x, $a[-1]]` refers to itself, a cycle like any other. An index from 0 needs only the elements
  before it, and `a: [x, $a[0]]` stays `[x, x]`. No slices: a part of a sequence is a new value,
  which is value expressions (§13 item 1).
- **Outside quotes the path takes all it can** (session 25), with no `}` to end it: a key, then
  `.key` and `[index]` as long as they follow, and stops before anything else, which is text again:
  `$host/db` is the path `host` and the text `/db`, but `$host-name` is the path `host-name`, a `-`
  being part of a key, and `$name.txt` the path `name.txt`. A `.` not followed by a key, and a `[`
  not followed by an index, end the path and are text. A path that has to end where it would go on
  is written in quotes, where the braces end it: `"{$name}.txt"`, `"{$host}-name"`.
- **A path that starts with a `.` is relative** (session 53): it starts at the container the value
  stands in, and each further `.` goes up one level. Every other path starts at the root, and none
  is looked for anywhere else: there is no search up the tree, so no key added above a reference
  ever takes it over.

  ```
  a:
    x: 9
    b:
      y: 1
      z: $.y                  // a.b.y
      w: $..x                 // a.x
    s: [1, $.[0], { v: $..[0] }]  // a.s[0], twice
  ```

  - **The container** of a field is the block it stands in, a dotted key's included, being sugar
    for nested blocks: `a.b.c: $.x` is `a.b.x`. Of an element, it is the sequence, so `$.[0]` is a
    sibling element. A call's arguments count from where the call stands: one among fields from the
    block, whose fields a lookup through it waits for, so that `$.x` there is the cycle `$a.x` is,
    and `$..x` reaches past it. A source read by
    `#include` counts from where it is included: `$.host` in a file included under `replica` is
    `replica.host`, what HOCON reaches by looking first below the include and then from the root,
    and what an absolute path cannot say.
  - **It is written as any path after its dots**: `$.x`, `$..[0]`, `$?.x`, `$.x*`, `{$.x}`,
    `{$..hosts; join(",")}`, and outside quotes it takes all it can, as above. Dots with no key or
    index after them, `$.` or `$../`, are an error, as `$` with no path is (§3): a reference to the
    container itself, or to one around it, would be a cycle anyway. A `$.` was an error before, so
    no source changes meaning.
  - **It is bound where it is written**, and names the absolute path it leads to from there;
    everything said here of a path holds of it, the final state merged from every source, cycles
    and limits included. A copy points where the original did: with `a { x: 1, y: $.x }`, `b: $a`
    gives `b.y` the `x` of `a`, as `$a.x` written there would. Binding where a node ends up, which
    templates would want, stays with meta-fields (§13 item 6).
  - **Below an element of a sequence it finds that element** wherever it ends up: an injection, an
    optional substitution or a late call before it decides its index only in phase 4, and
    `a: [$b*, { x: 1, y: $.x }]` reads the `x` beside it, whatever `b` holds. It is resolved where
    it stands, in phase 4, from the position of the container in the tree as merged (session 54),
    not rewritten when expanded: a source a handler parses is a fragment it may give again
    elsewhere, so where its references stand is known only where it is put.
  - **Going up past the root is an error**, found when the directives are expanded and reported
    with their errors, an included source's depth counted from where it is included. `Psi.check`
    does not report it: a source on its own does not know where it will stand.
  - **Errors name it as written and where it led**, `.x (a.b.x)`, as `[-1]` is kept as written.
    Where it led takes an index on the way as the position written, and so does the node a
    formatter is given (session 55): the loaded index would wait for the injections before it.

  Many dots are legal and a sign that the config is built wrong; nothing is long enough to ban.
- **Inside quotes the path runs from `{$` or `{$?` right up to the `}`**, or to the `;` of a
  formatter (below): `"jdbc:{$host}/db"`, `"{$?suffix}"`. Anything else before the `}` is an error,
  whitespace included, as in a path outside quotes.
- A tag written before a whole-value `$path` replaces the grafted node's own, which it keeps when
  none is written: with `b: @x { … }`, `a: @y $b` gives `a` the tag `y`, and `a: $b` the tag `x`.
  The rule is the one of a merge (§7), so a graft and a merge never disagree about tags.
- A concatenation builds a new scalar, which carries only the tag written before it: in
  `@t "jdbc:{$host}/db"` the result is tagged `t` alone, whatever `host` carries.
- **A concatenation is one scalar with substitutions or calls inside it**: unquoted,
  `jdbc:$host/db`, or quoted, `"jdbc:{$host}/db"` and `"""…{$x}…"""`, a call `{#d(…)}` among them in
  quotes (§6). A `{$…}` concatenates even alone: `"{$a}"` is a concatenation, not a graft. The
  referenced node must then be a scalar, and the result is a scalar. Values never join:
  `"jdbc:"$host"/db"`, HOCON's spelling, is an error with a hint to move the substitution inside the
  quotes — it follows from the rule that after a value comes only a separator, a comment or a
  closing bracket (§3), and so does `"a" $b`, whitespace never joining values.
- `$?path` and `{$?path}` are optional: when it does not resolve, the field is omitted entirely, so
  a later lookup yields `Node.INone` rather than an error. As an element of a sequence, it drops the
  element, the ones after it moving up. As a part of a concatenation, it reads as the empty string;
  so a value written in quotes is never left out, `a: "{$?b}"` being `""` when `b` is missing.
- **Nothing set at launch reaches the sources on its own** (session 25): no system property
  overrides a value, and the environment is not read, but where a `#prop` or an `#env` stands
  (§6). The config names what it takes from the launch, and nothing it holds is replaced behind
  its back.
- **A path is looked up in the merged tree only.** A path the sources do not define does not
  resolve, whatever the system properties or the environment hold; a value from either has to be
  given a key in the sources first, by `#prop` or `#env`, or read where it is used, in quotes by
  `{#prop(…)}` or `{#env(…)}` (§6).
- **A grafted node takes its new position**, the id of the field it is grafted at, not that of the
  node it came from; its location keeps the origin (§10). The graft is made in the merged tree,
  before the nodes are wrapped, so `Node` never hands a container a foreign id.
- The graft keeps `null`: `b: $a` with `a: null` gives an `INull` at `b`, which is not the same
  as `$?a` over a missing `a`.
- Cycles are an error naming the path. Self-reference (`a: "{$a} x"` reading the pre-merge value) is
  **not** supported in v1; it is reported as a cycle.

**Injections** (sessions 25, 26, 31, 34 and 42) put what a node holds where a node would stand: the
fields of a map among the fields of a block, the elements of a sequence among the elements of a
sequence. **An injection is marked with a `*`** right after the substitution (session 42): `$a*`,
`$?a*`. Unmarked, a substitution is always one node, so that what a block or a
sequence holds can be read off the text, whatever the substitutions find: `[$b, $c]` has two
elements, and `[$b*, $c]` the elements of `b` and then `c`.

| Written | What it is |
|---|---|
| `a: $b` | a graft: `b`'s node whole, its tags included |
| `a: $b*` | a node of `b`'s contents: a map of its fields or a sequence of its elements |
| `$c*` alone among fields | `c`'s fields, `c` a map |
| `- $c*`, `[…, $c*, …]` | `c`'s elements, `c` a sequence |
| `- $c`, `[…, $c, …]` | one element |
| `$c` alone among fields | an error |
| `$c` or `$c*` alone on its line among `- ` elements | an error |

- **Among the fields of a block, as if the map's fields were written there**: `$a*`, alone among the
  fields, in braces or on a line of a block opened by indentation. What stands after the injection
  overrides it, what stands before it is overridden, and they merge as `:` merges (§7), maps deep
  and anything else replaced; a `:=` after it replaces. With `a { x: 1, y: 2 }`,
  `b { $a*, x: 3, z: 4 }` is `{ x: 3, y: 2, z: 4 }`. A map over a substitution is the error `:`
  gives there (§7), the substitution maybe no map.
- **What it finds is the map as it ends up**, merged from every source and resolved, as every
  substitution finds; what is merged into the block after it, from a later block or a later
  source, comes after it. Its fields keep where they came from behind the injection (§10), and
  their own tags; the map's tags are not brought along.
- **Among elements, after a `- ` or in `[…]`, the elements of the sequence it finds in its place**:
  with `a: [x, y]`, `b:⏎  - p⏎  - $a*⏎  - z` and `[p, $a*, z]` are `[p, x, y, z]`, and `- $a` and
  `[p, $a, z]` `[p, [x, y], z]`. Every line of a sequence written with `- ` starts with one: a
  substitution alone on its line there, marked or not, is an error.
- **After a key, a node of what it finds** (session 42): `a: $b*` is a map holding `b`'s fields when
  `b` is a map, a sequence holding its elements when it is a sequence, and an error when it is
  neither. It differs from the graft `a: $b` in two things: `b`'s tags are not brought along, a tag
  written before it, `a: @t $b*`, tagging the new node; and what it finds must be a map or a
  sequence. What is written elsewhere at `a` merges with either once it is resolved (§7, session 36).
  On the next line it means the same, `a:⏎  $b*` being `a: $b*` (§4).
- **Two or more alone in a block opened by indentation**, `a:⏎  $b*⏎  $c*`, stand among fields, a
  line with no `- ` being a field's place: the block is a map, and each must find one. A sequence of
  several is written with dashes, `a:⏎  - $b*⏎  - $c*`. With none finding anything the map is empty,
  as `a { $?b*, $?c* }` is; only one alone, `a: $?b*`, leaves its key out.
- **What it finds must be a map among fields and a sequence among elements**, an error naming where
  it is defined otherwise: the place says what the author meant, so a mismatch is the author's
  mistake.
- **No tag before it among fields or elements**: it would have no node to go to, the fields and
  elements keeping their own, so `@t $a*` alone among fields, `- @t $a*` and `[@t $a*]` are errors.
  After a key, `a: @t $b*`, the tag goes to the node it makes.
- **An optional injection finding nothing puts nothing**, among fields and among elements alike;
  after a key, `a: $?b*`, the key is left out, as an optional graft's is.
- **The `*` marks a substitution that is the whole item**, a value, an element or a line among
  fields. In a concatenation it is an error, `x$b*` and `$dir*.log`, with a hint to write `"{$dir}*.log"`
  for the text: a glob written `$prefix*` must not turn into an injection unnoticed. In quotes a
  substitution is always part of a string, so `{$b*}` is an error with a hint to write `$b*` outside
  quotes, and `"{$b}*"` is the substitution and the text `*`.
- **An index into a sequence counts the elements its injections put**, and resolves only those
  before the element it names: in `a: [x, $b*, $a[0]]`, `$a[0]` is `x`, and `$b` is not resolved to
  find it. An element that is no injection is one element, and is never resolved to count.
- **A directive injects as a substitution does, with the same `*`** (§6, session 42): `#include(…)*`
  among fields puts a map's fields, `- #d(…)*` and `[…, #d(…)*, …]` a sequence's elements, and
  `a: #d(…)*` a node of what it gives, merged over what is at `a` as written, a `:=` in it replacing
  what stands there (§7). Unmarked, a call is one node, and alone among fields or alone
  on its line among `- ` elements it is an error.
- **Not at the root, nor into the block it stands in**: every path goes through the root, a
  relative one being an absolute one written from where it stands, so an
  injection among its fields would refer to the tree it builds, an error of its own; one that refers
  to the block it stands in, or one around it, is a cycle. A source included in a block puts its
  injections in that block. A field of the block may refer to another of it, the injections merged
  before either is resolved.
- It copies what it puts, and counts against the size limit as a graft does, and against the depth
  limit where its contents stand (§11).

**Formatters** (session 38, a chain since session 56) turn what a substitution finds into a string:
`{$path; name(arguments)}`, as ST4's `<hosts; separator=",">`. With `hosts: [a, b]`,
`url: "jdbc:{$hosts; join(",")}/db"` is `jdbc:a,b/db`. The formatter is what follows the path's `;`:
a chain of one or more **transformers** linked by `~>`, `{$at; instant ~> plus("1h") ~> iso}`, each
given what the one before gave. A transformer is a function of its arguments giving a function from a
value of its input type to a value of its output type, and the set of them is open, as directives
are (§6). A block takes a formatter too, after its markers (§5).

- **Written in quotes only** (session 48; in braces only from session 38): `{$path; t}` or
  `{$path; t(…)}`, `{$?path; …}` optional, the string being what it gives. After the path come
  `;`, whitespace if any, and the links, each a call: a name by the key rule, bare or in backticks,
  then, if it takes any, its arguments in parentheses touching it, as a directive's are (§6),
  literals only — `name: literal` or a literal alone, the name bare or in backticks, separated by
  `,` with a trailing one allowed and an empty one an error, a literal being a string in `"…"`
  (with its escapes, `{$` and `{#` errors) or `'…'`, an integer, or a bare name; as in Scala,
  positional arguments go to the parameters in order and come before the named ones; each next link after a
  `~>`, whitespace if any on either side of it. No whitespace before the `;`, as none is allowed in
  a path, nor before the `}`; one line, as `{$…}` always is. `{$at;iso~>x}` and
  `{$at; iso ~> x}` are the same; neither `~` nor `>` can stand in a bare key. `$path`, outside
  quotes, takes no formatter, its `;` being a separator or text.
- **A `;` where the chain starts, a `~>` between its links** (session 57), the user's call: a `~>`
  joins two transformers whose types meet, by `<:<`, nothing between them, where the `;` and the
  `}` are the chain's ends, at which the loader may put a default decoder and a default encoder
  (below). A `~>` right after the path, where the `;` belongs, is an error with a hint, and so is a
  `;` between two links. Since session 38 the one formatter a substitution took followed a `;`, so
  a source with one still reads.
- **Each transformer has a type in and a type out**, `Transformer[I, O]`, each known at run time
  as an `h8io.reflect.Type`, which tells `List[Int]` from `List[String]` and answers `<:<` and `=:=`
  as the compiler does, on the JVM and in JavaScript alike. Two kinds have names of their own, as
  type aliases: a **decoder**, `Decoder[O] = Transformer[Node.Some, O]`, takes a node, and an
  **encoder**, `Encoder[I] = Transformer[I, String]`, gives text.
- **Where the chain's types meet, the output of one conforms to the input of the next**, `<:<`: an
  `Instant` goes on to a transformer of `Temporal`. A chain whose types do not meet is an error
  of the formatter, reported in phase 1 with the errors of the syntax, `Psi.check` included,
  naming the two transformers and their types.
- **Both ends are closed by defaults**, registered with the loader by type, not by name
  (`withDefaultDecoder(decoder)`, `withDefaultEncoder(encoder)`), at most one of each for a type,
  types compared by `=:=`, a second one an error when the loader is built:
  - when the first transformer's input is not one a node conforms to (`Node.Some <:<` it), the
    node is first given to the default decoder of exactly that type; there being none is an error
    of the formatter, in phase 1;
  - when the last transformer's output is not `String`, what it gives is given to the default
    encoder of exactly that type; there being none is an error of the formatter, in phase 1. Never
    a `toString` in its place (session 56): it gives `1.0` on the JVM and `1` in JavaScript for one
    `Double`, and for an array, a collection or a case class text that means nothing, with no
    error to show for it.

  `=:=` and not `<:<` at the ends, so that the default for a type is one and is the one written
  for it: with `<:<` a transformer of `Any` would take any decoder, and one of `Temporal` both
  those of `Instant` and `LocalDate`. A default is "default" in that a chain can say otherwise: a
  decoder registered by name as well, `{$at; epoch ~> iso}`, starts the chain itself, the default
  decoder of `Instant` then not called. A default takes no arguments, a file having no place to
  write them: one declaring a parameter is an error when the loader is built.
- **`String` is decoded by a built-in default**, a scalar giving its text, `null`, a map or a
  sequence its error, so that `{$name; upper}` needs nothing registered. It is the default for
  `String` in every loader, and none can register another. No other type has a built-in default,
  `Node.Some` needing none: one for `Int` would raise `Long`, `Duration` and the rest, and a
  number's spelling is the loader's to choose.
- **A transformer is monomorphic**: its types are concrete, so `head` of any `Seq[T]` cannot be
  written, only `head` of a `Seq[String]` or of a `Seq[Instant]`, and a decoder of `Seq[Instant]`
  is a decoder of its own, not one built from that of `Instant`. Generic transformers would have the
  loader infer a type (§13 item 15).
- **The API has the types of `Node.Some` and `String` as values**, for a transformer written where
  no macro summons a `Type`: in Java and in `@h8io/psi`, which can register only transformers
  between those two.
- **In quotes the call is read by its own rules**, the user's call, as Scala reads `s"${f("x")}"`:
  a `"` or a `}` inside an argument's literal closes neither the string around it nor the
  substitution. `"hosts: {$h; join(", ")}"` is one string, `"{$a; wrap("{", "}")}"` one
  substitution.
  In `"""…"""` likewise; `'…'` and `'''…'''` substitute nothing (§5). An argument in `"…"` has its
  escapes, `{$` and `{#` errors, as a directive's (§6).
- **What it gives is text in the string it stands in**, which carries only the tag written before
  it, as a concatenation does: `a: @t "{$hosts; join(",")}"` is tagged `t`,
  `a: "{$hosts; join(",")}"` has none. **It never injects**: `{$hosts*; join(",")}` is an
  error, a string being neither fields nor elements. A chain ending in a node rather than a string
  is encoded as any other type is, by a default the loader registered or not at all: a string is the
  boundary, a node given back being value expressions (§13 item 1).
- **A call takes a formatter as a path does** (session 51): `{#name(…); t(…)}` formats what
  the call gives, any node, its chain applied in phase 4 whether the call is early or late (§6).
- **What it formats is anything the path finds**, scalar, `null`, map or sequence, resolved, as a
  graft would take it; the first transformer, or the default decoder before it, decides what it
  can take, and an error of its own reports the rest. An optional substitution that finds nothing
  calls no transformer: the concatenation reads it as the empty string, as without one. A field
  left out when the substitution finds nothing has no spelling with a formatter (session 48).
- **A transformer is called in two steps**: with its arguments, when the source is read (phase 1,
  §8), so that a call the loader does not know, an argument to no parameter, given twice, or a
  required one missing, and the handler's refusal of its arguments, are reported with the errors of
  the syntax and the directives (§11), along with the chain's types; then the function it gave with
  the value, when the substitution is resolved (phase 4), each link with what the one before gave.
  The first failure stops the chain. A failure of a transformer is the handler's error, shown under
  the formatter (§11) at the transformer's name; one of a default decoder, which has none, at the
  reference, naming the type it decodes and where the node is defined, as `join` names it; one of a
  default encoder at the last transformer's name, naming the type it encodes.
- **`join` is the one built-in transformer**, the user's choice to start with, a
  `Transformer[Node.Some, String]`: `join(separator)`, the separator required, puts the elements of
  a sequence one after another with the separator between them, `""` for an empty sequence. An
  element that is no scalar, `null` included, and anything but a sequence, are its errors. The name
  is reserved, as the markers are (§5): every loader has it, and none can register,
  replace or disable it. It stays on nodes rather than `Seq[String]`, which would need a built-in
  decoder of `Seq[String]`.

## 10. Locations

Every node carries its own `Location`, with `description` rendered as `<source>:<line>:<column>`.
This is the visible win over `impl/hocon`, where the description is whatever typesafe-config
composed.

**`<source>` is the full URL of the source**, so no two sources share a name and the reader can
open the file by it (session 21):

- a source passed to `Psi(urls*)` — its URL, as the caller gave it (`file:/etc/app/app.psi`);
- a source pulled in by `#include` — the URL its argument resolves to, extension included
  (`file:/etc/app/conf.d/extra.psi`, `jar:file:/…/lib.jar!/reference.psi`, `https://…`), not the
  argument as written. Two `common.psi` included from different directories are two names, and a
  resource found in a jar names the jar. It is the URL as resolved, not the real path a cycle is
  keyed by (§6): a path through a symbolic link is shown as the reader wrote it. The argument as
  written is still visible where it was written, at the `#include` call, whose own errors are
  located in the including source.

A source given as text has no URL and is named by the name its caller gave it. A `file` it includes
resolves against the working directory (§6), and is shown by the absolute URL it resolves to.

A source included twice not through itself, a diamond, is parsed twice (§6) and has one name; its
errors, alike in both parses, are reported once, as every error found twice in one load is (§6).

**Line and column are 1-based**, as in the YAML backend. **The column counts code points**, not
UTF-16 units: `é`, `ж` and `😀` are one column each, so the number matches what an editor shows
rather than `String.length`. A tab is one column. A line ends at LF or CRLF (§3); the CR of a CRLF is
not part of the line.

A node produced by a substitution carries **both** sites: the reference site as its primary
coordinates, and the location of the node it was taken from. `Location` is an open trait in `cfg`, so
this needs no protocol change — the module defines its own hierarchy:

```scala
sealed trait PsiLocation extends Location

// written here
final case class SourceLocation(source: String, line: Int, column: Int) extends PsiLocation
// grafted here by `$path`; `origin` is where the value came from
final case class ReferenceLocation(at: SourceLocation, path: String, origin: Location) extends PsiLocation
// a scalar built by concatenation; one entry per substitution or call, each with its own column
final case class ConcatenationLocation(at: SourceLocation, parts: ::[PsiLocation]) extends PsiLocation
// a map defined in several places, merged (§7); `at` the last, `earlier` the rest, the latest first
final case class MergedLocation(at: PsiLocation, earlier: ::[PsiLocation]) extends PsiLocation
// the root of a load given no source, an empty map written nowhere
case object NoSourceLocation extends PsiLocation
// a node a directive built from a `Node` and placed at `at`; `origin` is the node's own location
final case class DirectiveLocation(at: SourceLocation, directive: String, origin: Location) extends PsiLocation
// a value `#prop` read from a system property, not from a file
final case class SystemPropertyLocation(name: String) extends PsiLocation
// a value `#env` read from an environment variable
final case class EnvironmentLocation(name: String) extends PsiLocation
```

`origin` is a `Location`, not a `SourceLocation`, so chains fall out on their own: with
`a: $b`, `b: $c`, `c: 1`, the node at `a` is `ReferenceLocation(a-site, "b",
ReferenceLocation(b-site, "c", SourceLocation(c-site)))`. A system property and an environment
variable get a location of their own instead of a fake file position, behind the `#prop` or the
`#env` that read it: `app.psi:3:7 (#prop from system property db.port)`.

`description` puts the reference site first, because that is where the reader has to go:
`file:/etc/app/app.psi:12:9 ($db.url from base.psi:3:7)`. The other cases follow the same shape:

| Location | `description` |
|---|---|
| `SourceLocation` | `app.psi:12:9` |
| `ReferenceLocation` | `app.psi:12:9 ($db.url from base.psi:3:7)` |
| — in a chain | `app.psi:1:4 ($b from app.psi:2:4 ($c from app.psi:3:4))` |
| `ConcatenationLocation` | `app.psi:12:9 ($host from base.psi:3:7, #env from environment variable PORT)` |
| `MergedLocation` | `app.psi:12:1 (also app.psi:7:1, base.psi:3:1)` |
| `NoSourceLocation` | `no source` |
| `DirectiveLocation` | `app.psi:1:4 (#yaml from db.yaml:3:8)` |
| `SystemPropertyLocation` | `system property db.url` |
| `EnvironmentLocation` | `environment variable HOME` |

A part of a concatenation is rendered without its own site, which shares the concatenation's line;
the part's `ReferenceLocation` or `DirectiveLocation` still holds it. A substitution is named
`$path` wherever it was written, `{$path}` in quotes included, and a call `#name` (session 48).

**A description is cut off at 10 000 characters**, an ellipsis after it (session 27). A location
shares the locations it refers to, so its size is linear in the source; but a concatenation that
refers twice to one built the same way, and so on, describes in a length exponential in the chain's
— 297 bytes of source, 2.4 million characters — and the size limit (§11) counts what values hold,
not what locations describe. The beginning, the site the reader goes to first, is always there.
`toString` is cut off at the same length, and written the way a case class writes itself (session
29): the one a case class generates writes a location shared once for every path to it, 10.6
million characters for the same 297 bytes. The hash of a location is computed once, for the same
reason, and two locations are compared each pair of the locations under them once (session 30).

**Grafted containers.** With `a: $server`, *every* node in the grafted subtree gets a
`ReferenceLocation` — the reference site of `a`, the path it was taken by (`server.port`), and that
node's own origin. Marking only the root would leave an error at `a.port` pointing at `server`'s
line with no hint of how it ended up under `a`.

**Tags.** A tag carries a location of its own, the `@` it was written at (§5): with
`a: @y $b`, the node's is a `ReferenceLocation` and its tag's the `SourceLocation` of `@y`; with
`a: $b` the tag is `b`'s, still where it was written in `b`. One on a node a directive's handler
gave is wrapped as that node's location is, `DirectiveLocation`.

**Concatenation.** `url: "jdbc:{$host}/db"` is a new scalar written at the reference site, so its
primary coordinates are that site, and it carries one `ReferenceLocation` per substitution and one
`DirectiveLocation` per call (§6), in the order written — every source the value was assembled from.

## 11. Errors

The loader returns `Either[PsiErrors, Node.IMap[Id.Root]]`, where `PsiErrors` is a non-empty list of
module-local errors and itself a `CfgError` — `Either` is covariant, so it reads as
`Either[CfgError, …]` to anyone who does not care. The list is the module's own type (head + `List`),
because `cfg` has no type that accumulates errors and Cats is not a dependency here. Every
error carries a `Location`.

The goal is **as many errors per run as can be reported without inventing any**: a user fixing a
config should not have to rerun the loader once per mistake, but a cascade of consequences of one
mistake is worse than stopping.

- **Parsing recovers at synchronisation points.** A broken item is skipped to the next separator
  (newline or `,`) at the same bracket depth, or to the bracket closing its container; the parser
  tracks bracket depth to find them, and skips a container or a directive's arguments inside the
  broken item whole. The item is a field in a block, an element in `[…]` and an argument in
  `#x(…)` alike. The braced syntax is what makes this cheap. Each source is parsed independently,
  so an error in one file never hides errors in another.
- **What recovery skips leaves a hole.** The broken item is left out of the syntax tree, with no
  node of its own standing for it; phases 3–6 never see the tree (below), and a call with any
  error in its arguments is left out whole (below), so no hole can make an error
  of its own. What the lexer finds in skipped
  text is not reported, a fatal error excepted: the parser cannot tell what the text was meant to be.
  Nor is a quote inside a word the parser reports as joined to a value, HOCON's `"a"${b}"c"`: the
  quote is where the author meant a value to start or end, which the join already says, and it goes
  once the parts are one string. Every other error the lexer finds in that word stays, as in any
  word the parser rejects (session 47).
- **A directive call with any error in it is left out whole**, with the field or element it is the
  value of. Every error in its arguments is reported, a duplicate name and a positional argument
  after a named one included, but its handler never runs on arguments that are not what was meant.
- **Some errors end the source.** An unterminated `"…"` or `"""…"""`, or an unbalanced bracket,
  leaves nothing trustworthy to resynchronise on; the parser reports it and stops *that source*,
  keeping the fields read before it. A bracket is unbalanced at the end of input, and where it
  closes another one than the innermost open — `x { a: [1 }`, reported as the `[` unclosed when the
  bracket closes one further out, as a bracket closing nothing otherwise: where the inner one was
  meant to close is a guess, and a wrong guess makes errors of its own. A closing bracket with
  nothing open at all, at the top level, is reported and skipped.
- **Directive failures are local.** A missing include, a cycle, an unknown or disabled
  directive or a bad argument is reported, the directive contributes nothing, and expansion
  continues.
- **Both batches go in the order of the sources**, each source's errors by line and column,
  and the sources directives parsed right after the one that parsed them, in the order they were
  parsed (session 20; the first batch since session 47, in the order found before).
- **Phases are gated.** If phases 1–2 (§8) produced any error, phases 3–6 do not run: substitutions
  over a tree with holes cut by recovery would report references to fields that exist but were lost
  in the skip. Syntax and directive errors come as one batch; substitution errors, if the first
  batch was empty, as the next, with those of late calls (§6), which are resolved with the
  substitutions, and of the sources they parse.
- **Substitution errors report root causes only.** Every unresolved reference, cycle and
  concatenation of a non-scalar is reported, but a node that depends on an already failed node is
  dropped silently: with `a: $missing` and `b: $a`, only `missing` is named. An injection
  that fails fails its block, and nothing more is merged into it, but what follows it in the block
  still reports its own errors: the injections after it, each on its own, and the fields, merged
  apart from the block and, between two injections, from each other, what an injection would have
  brought being unknown; `b { $missing*, x := $other }` names both. A field that refers into the
  failed block fails with it, silently. An error found twice is reported once, as in every phase
  (§6): a source included in two blocks resolves twice.
- **Depth is limited, to 128 unless the loader is built with another**, `withDepthLimit(n)`, `n` at
  least 1 (session 22; 256 until session 45), so that no input overflows the stack: a
  `StackOverflowError` thrown while a class is being initialised leaves that class broken for the
  rest of the JVM, and every later load, of any config, fails. The limit is on:
  - **the depth of the tree as loaded**, not only as written: each `{`, `[` and `(` and each key
    after a dot of a dotted key is a level, and so is every level of what a directive places or a
    substitution grafts, counted from where it lands. It is reported, as `DepthExceeded`, where it
    is crossed:
    - in a source's text, which ends the source, as an unbalanced bracket does: what follows
      cannot be read without the levels it stands in. A source a directive parses is read a level
      below the call, so expanding includes inside blocks stays within the limit too; among fields
      as well, where its fields open no level in the tree (session 40): its parse takes a level's
      stack, and a chain of 63 includes among fields over 255 levels overflowed a stack of 1 MB;
    - where a directive places a fragment that does not fit there, a failure of the call, which
      contributes nothing: a fragment is a value, and a handler may give one back elsewhere, and
      one built from a `Node` has no depth but the handler's;
    - where a substitution grafts a value that does not fit there, a failure of the reference,
      whose node is dropped;
  - **the depth of resolution** (§9): the steps from the root to the node being resolved, each a
    level descended or a substitution followed. A substitution resolves what it finds whole, and
    the next may stand deep inside it, so a limit on the links of a chain alone bounds nothing:
    each link may descend up to the limit before the next. Going past it is reported at the
    innermost substitution being resolved, which there always is, the tree's own levels being
    within the limit; once, however many branches below it go past, and its node is dropped. A
    path, which may have any number of segments, is looked up and written step by step, not by
    recursion. **A substitution already resolved counts as deep as resolving it went** (session
    25): a node is resolved once and its value used again, and taking it as free let a chain
    written in order, each link finding the one before resolved, go past the limit unbounded,
    where the same chain in reverse failed at it. Whether a load goes past the limit does not
    depend on the order its keys are written in; where it is reported does, at the reference that
    reaches it first in the order resolved — or, reached where it stands in the tree with no
    substitution followed, at the node's own first reference.

  128 is far past any configuration written by hand, which seldom goes a dozen levels deep, and
  holds on a thread with the JVM's default stack, 1 MB on HotSpot, which virtual threads share as
  their limit, with a third of it to spare: measured in session 45 on each phase, a few loads
  after the JVM started, where C1's frames make it worst, a chain of 128 substitutions each
  referring to a key written after it takes about 420 KB, and a map of maps 128 levels deep about
  370 KB. Every phase that walks the tree — parsing, merging, resolving, rendering — recurses by
  level, and each takes 250 to 420 KB at the limit; a dotted key and a chain of substitutions,
  flat as written, take next to nothing to parse. Since late calls (session 50) the costliest load
  is a chain of them, each call's argument a substitution of the next, as `a: #env(name: $b)`:
  measured again in session 52, on C1 a few loads in, a stack of 1 MB holds 198 of its links and
  375 of a chain of substitutions, so about 660 KB at the limit where that chain takes 350 KB in
  the same measure; each link resolves the call's arguments and makes the call on top of the
  substitution. What a thread's
  stack holds only the application knows, hence the builder's setting: lower for a small stack,
  higher for a large one. The limit of 64 sources deep (§6) stays fixed.
- **What resolution adds to the tree is limited, to 1 000 000 nodes and 10 000 000 characters
  unless the loader is built with others**, `withSizeLimit(nodes, characters)`, each at least 0
  (session 25), so that a source of a few hundred bytes cannot take the heap: a graft copies the
  value it takes, and a concatenation builds a new scalar, so ten grafts of a sequence of ten
  grafts, six times over, make 10⁷ nodes, and a scalar concatenated with itself, 25 times over,
  makes 3·10⁸ characters. The depth limit bounds neither, the tree growing wide. Counted are the
  nodes grafts copy and the characters of the scalars concatenations build, each before it is
  built; the sources' own nodes and text are not, being the input, nor what a
  loader's transformer builds, being a handler's, what passes between the links of a chain
  included; the built-in `join` is no handler's, and the text it builds is counted wherever it
  stands in a chain, before the end of one too (session 57). The nodes of a fragment a handler built from a
  `Node` are, before the substitutions, each counted as it is built and every use of the fragment
  counted again, a YAML alias as many times as it is used (session 39), and so are the nodes of a
  source a handler parsed, but on its first use in the load that parsed it: a fragment kept and
  given again, in that load or a later one, copies what was read once, what its late calls are
  given and what its formatters are counted with them (session 73). The first call to go past
  the limit gives nothing, and its error, `FragmentTooLarge`, is the load's, as the read limit's
  is, so that a handler that drops the fragment it was found in does not drop it; grafts count on
  from there. The built-in `join` (§9) is
  counted as a concatenation, before it is built, and so is a concatenation holding what a
  formatter gave, once the formatter has given it. The first graft or concatenation to go past either
  limit is reported, as `ResolutionTooLarge` or `ConcatenationTooLong`, at its reference or its
  concatenation; nothing is built after it, and the load fails.
- **Reading the sources of a load is limited, to 10 000 000 bytes and 60 seconds unless the
  loader is built with others**, `withReadLimit(bytes, time)`, the bytes at least 0 and the time
  not negative (session 25). The limit is the load's, not a source's: every read is counted, a
  source read twice twice, since an include is read and parsed again wherever it is called, and
  seven files of 300 bytes, each including the one before ten times, made 10⁶ reads and ran out
  of a 1 GB heap; a limit on each source bounds none of them. Counted are the bytes read: of a
  file, of the entry of a local jar, of the whole of a jar fetched from elsewhere; a source given
  as text is not read, and not counted. The time runs from the start of the load and is looked at
  before each connection and each wait, which it cuts to what is left; a connection takes its
  timeouts once, when it is made (measured: a read timeout set later is not applied), so a wait
  already begun runs its course and the time may be outrun by one wait, the read timeout at most;
  the read then fails all the same, the time looked at once more after the wait that found the end.
  An HTTP connection is cut when the time is gone (session 59): it waits for its headers inside
  one call, each byte within the read timeout, so a server sending them a byte at a time held the
  load as long as it liked.
  A source that blocks without a timeout, a named pipe, the time does not stop. The first read to
  go past either is reported, as `ReadLimitExceeded` or `ReadTimeExceeded`, at the source being
  read; every read after it gives nothing and is not reported, and the load fails. The error is
  the load's, not the fragment's, so that a directive of the program's own that drops the fragment
  does not drop it: to such a directive, the read gives an empty fragment.
- **What a handler reads by itself is not counted** (session 39): the limit counts what goes
  through the context, every Psi source and what a handler reads by its context's way to read a URL,
  as `#yaml` does. `#hocon` leaves the reading to Typesafe Config, its file and the files it
  includes past the limit, as any handler reading by itself does.

**Messages and the report** (session 21):

- **Every `PsiError` has a `message`**, a `def` each error computes from its fields, never a stored
  text: errors stay compared, as for being reported once (§6), by their type and fields.
  `PsiErrors.message` is the report, and so is its `toString`. `cfg`'s `CfgError` stays a marker,
  with no message: the other loaders report by exceptions and have no error types of their own yet.
- **A hint is a field of its own**, `hint: Option[String]`, a `def` as `message` is: what to do,
  apart from what is wrong, so that a tool can show it on its own. The report puts it on the next
  line, under the message, as `hint: …`. `DirectiveError` and `TransformerError` get one too,
  `None` unless a handler gives one; a handler's hint is shown under its directive's or
  transformer's.
- **A message names what was found.** An error that does not carry the text it is about gets it as
  a field. Text longer than about 20 characters is cut with `…`; an invisible or control character
  is shown by its code point and name, `U+00A0 NO-BREAK SPACE`. Found text, and a source's name,
  are made visible first, as `Id.path` writes a key: a control, format or line-breaking character
  and any space but U+0020 as an escape, so an error stays on its lines. A key a hint offers is
  written as `Id.path` writes it, bare or in backticks with its escapes.
- **The report groups errors by source**, in the order above: a line with the source's name, then
  one line per error, `<line>:<column>: <message>`. It opens with a count, `5 errors in 2 sources`.
  Every error stands at a position in a source (session 36): the one at a composite location (§10),
  a merge with a substitution, is gone.
- **No source excerpt in v1**, no line of the source with a caret under the column: the report
  would need the text of every source kept until it is built, and an error that came with a fragment
  from an earlier load has none. Line and column are exact; an excerpt can be added later without
  changing anything else.
- **An error that ends its source says so**, as `the rest of this source is not read`; otherwise a
  reader takes the errors listed as all there are.
- **A handler's error is shown under its directive or transformer**,
  `#include: file:/…/x.psi is not found`: the name it was called by, then the handler's message.
- **An error does not quote a secret** (session 60). An error read inside a value marked `!`, from
  the `!` to the end of the value, shows `***` for any text of it that it would name, a key or a
  marker of a block included, the `!` being read before what it marks; so does one read after the
  value, up to the end of its line, where a quote not escaped leaves the rest of a secret (session
  67); a character the lexer refuses there, a control, invisible or foreign
  one, is reported by its kind alone, `CharacterInSecret`, with no code point. An error a handler or
  a default decoder or encoder gives, called with a secret, is reported as the failure of its name
  at its place, `FailedOnSecret`, with neither its message nor its hint, which may quote what it was
  given; the error itself is not kept, nothing being able to stop its `toString` from writing the
  secret. So are the errors of a source a directive parses when given a secret, all of them one
  `FailedOnSecret`: what it parses may be what it was given, and its name, a URL with its
  credentials, may be too. A source a directive reads where a secret names it, `#include(url:
  !"https://u:token@host/x.psi")`, is named `***`, in the location of every node it gives and every
  error later found in it, and so is any source it reads in turn; its line and column stay. A call
  standing inside a value marked `!` is as one given a secret, whatever its arguments, and so is
  one standing in a source a secret named, early or late, the name of what it read there being
  free to be what named the source, and a
  directive given a secret, or standing there, names no origin for what it built: its location says
  `(#name from ***)`, the file or the variable it read being free to be what it was given. A
  formatter's chain becomes a secret where a link gives a node holding one, and what fails after it
  fails by its name alone; a formatter standing inside a value marked `!` is secret from its start,
  its arguments being secret too, and every link of it, its decoder and its encoder fail so. Nothing else is needed of `PsiError`: what it holds is masked as it is
  built.
- **Messages are not a contract.** Tests assert their exact texts, but a text may change in any
  release; nor are the errors there are and their fields one (§12).

## 12. Implementation notes

- No external dependencies, like `cfg` and `impl/hocon`, but `h8io.reflect` (session 56), the
  user's own library, for the types of a formatter's transformers (§9): built for the JVM and
  Scala.js, as this module is, with no dependencies of its own. No parser, so §1's point stands.
- Unlike the hocon and yaml backends, which wrap a foreign structure lazily, this module owns its
  data: phase 6 builds immutable `Map`/`Vector` structures once, and `MapImpl`/`SeqImpl` are thin
  views over them.
- Cross-built for 2.13 and 3.9, from one source tree in Scala 2 style that Scala 3 accepts, but
  for the aliases `Decoder` and `Encoder`: in the package object on 2.13, top-level definitions on
  Scala 3, each in sources of its own (session 66).
- Warnings are fatal on every version (`-Xfatal-warnings` on 2.x, `-Werror` on 3), so exhaustiveness
  in the parser's pattern matches is enforced rather than merely intended.
- **Compatibility, while the version is 0.x** (session 22). The errors are case classes, for
  pattern matching: a field added to one breaks its `apply`, `unapply` and `copy`, which is accepted.
  **From 1.0 on** (session 66) `PsiError` promises its members alone, `location`, `message` and
  `hint`: which errors there are and the fields of each are no contract, so the trait is not
  sealed, and a new member comes to it only with an implementation; so with `IncludeError`,
  `TextError`, `LaunchError`, `NowError` and `PsiBuildError`, for the members each has. The texts
  are no contract at any version (§11). The traits a user implements, `Directive`,
  `Transformer`, `DirectiveContext` and the handlers' errors, get new members only with an implementation, which
  breaks no one. MiMa comes right after 1.0.0, not before (sessions 23, 66): while 0.x promises no compatibility,
  a check that has to fail on every break the policy allows only gets in the way. Plan step 13
  made private what was public by accident.
- **What 1.0 promises besides the API** (session 66), for the user in `docs/compatibility.md`: the
  root written by `Render` reads back as the same tree, its locations and secrets aside, under a
  depth limit no lower, its text being no contract; the default limits, and `cfg-yaml`'s 256
  levels, are raised or left, never lowered; what `Psi.check` reports is no contract. It holds for
  every artifact on Maven Central, for `cfg-hocon` and `cfg-psi-hocon` on trusted input only, and
  for `@h8io/psi` by its declarations, which nothing checks.
- **Files stay compatible from 1.0 on** (session 66): one that loads goes on loading as the same
  tree, locations aside, so a change of the format only lifts a restriction. A directive, a
  transformer or a default decoder or encoder built in after 1.0 therefore gives way to one the
  program registers under its name or for its type, where those built in at 1.0 refuse it
  (`DuplicateDirective` and its like); one that reads is disabled by `disableReading`, as the
  others are.

## 13. Open questions

1. **Value expressions**, e.g. `$b + $c` for sequence concatenation — the replacement for an
   append operator (§7). Not in v1. Whitespace never joins values (§3), so `$b + $c` is an error
   today and the syntax stays free. **Parked** by the user as hard from every angle — do not reopen
   it until it is raised again. Injections (§9, sessions 25, 26, 31, 34 and 42) do the jobs that came
   first: `[$b*, $c*]` concatenates sequences, and `b { $a*, x: 3 }` extends a map.
2. ~~**Indentation as an alternative to braces**~~ — settled in session 28 as in Scala 3 (§4,
   Indentation), implemented in session 32.
3. ~~**Multi-line strings**~~ — closed in session 7: reopened by the user and settled point by
   point (§5, §14).
4. ~~**Templates in the direction of StringTemplate 4.**~~ — closed in session 45, each of its points
   settled or declined. Raised by the user in session 7: substitutions stay as they are in v1, but
   the way forward was to look at ST4's ideas:
   - ~~**Delimiters chosen per template.**~~ — declined by the user in session 45: a syntax of
     substitution for each block would make every reader learn which one is in force where. ST4
     lets a template use `<…>` or `$…$`, whichever does not clash with its content. The case for
     it: a shell script, a Helm template or a Spring config in a `"""` block is full of `${`, each
     of which needed `\${` in v1 — the common case is settled by `'''…'''`, which substitutes
     nothing (§5), and since session 48 by `${` being text in quotes, `{$` opening a substitution
     there. A marker on the opening quotes could turn substitution off or change its syntax;
     markers do not combine in v1 (§5), and this one would have to combine with the indent markers.
     Turning substitution off is what `'''…'''` does; changing its syntax stays out.
   - ~~**A template applied to a collection with a separator**~~, `<hosts; separator=",">` — as a
     string, settled in session 38 by the formatter `join` (§9). Joining values into a node, a
     sequence out of two, stays with value expressions (item 1), parked.
   - ~~**Options inside `${…}`**~~ — settled in session 38 as formatters (§9),
     `{$hosts; join(",")}` since session 48: a call of a handler registered with the loader, not a fixed set of
     options.

5. ~~**Cycles, for every directive.**~~ — closed in session 19, settled in §6.

6. **Meta-fields.** Raised by the user in session 15, **after v1**: a meta-field `id`, the key or
   index of an object, to start with. **Parked** by the user in session 45, for no set time: the
   need that raised it is no longer remembered — do not reopen it until it is raised again, with a
   case it serves. What follows is kept for that day.

   The protocol already gives every node its `Id`; what a meta-field adds is the value inside the
   config text, where it makes templates of substitutions:

   ```
   defaults { name: $@id, host: "{$@id}.internal" }   // `$@id` a placeholder syntax
   servers {
     alpha: $defaults     // name: alpha, host: alpha.internal
     beta:  $defaults
   }
   ```

   Nothing is decided. Open: whose `id` — the object the field stands in, or the field's own, and a
   way up to a parent's; when it binds — where the node ends up after merging and grafting, which the
   template needs and which puts it in phase 4 (§8, §9), or where it is written; the syntax, which no
   key, tag, directive or `Id.path` may clash with; what it gives at the root, and in a directive's
   arguments, where substitutions are not allowed (§6); which other meta-fields (`path`, `parent`,
   the source, the tags) and whether their set is fixed or open, with handlers like directives.

   **Session 16, the user's addition: meta-fields of any node.** A meta-field is read off whatever
   node a path leads to, `$path^meta`; with no path, `$^meta`, off the object the reference
   stands in. `^` is the user's placeholder, open to change. Proposed alongside, not decided:
   `$^^meta` for the parent's, one `^` per level up, as git's `HEAD^^`. Noted so far:
   - The syntax is free: `^` is outside the key pattern, so `$a.b^id` splits into a path and a
     meta-field with no ambiguity, a key with `^` in it is written in backticks as any other, and
     `{$a^…}` is an error today, so adding it later breaks no v1 file. Outside quotes it is not
     (session 48): `$a^id` is the path `a` and the text `^id`, a concatenation, so meta-fields there
     would break such a value, or `^` after a path outside quotes has to become an error first.
   - With a path, `id` says little — it is the path's last segment — but other meta-fields do:
     `$workers^size`, `$db^tag`, `$db.url^source`. The user had no use for `$field^id` yet.
   - With the options of item 4, presumably node, meta-field, then options: `{$a^size; …}`.
   - Session 53 took the way up for paths: `$..x`, one `.` per level (§9), bound where the
     reference is written. `$^^meta`'s one `^` per level up now says what the dots say, and the
     two are to be brought together when meta-fields are decided; so is when a meta-field binds,
     which relative paths settled for themselves only.
7. ~~**`#define`: a key with no value, expected at launch.**~~ — closed in session 25: `#prop` and
   `#env` stand where a value set at launch is expected, which is what `#define` was to name, and
   their `optional` and `default` say what happens when it is not set (§6).
8. ~~**Importing YAML and HOCON.**~~ — settled in session 39 (§6): directives `#yaml` and `#hocon`
   from modules of their own, `cfg-psi-yaml` and `cfg-psi-hocon`. Raised by the user in session 18.
9. ~~**Two included sources named alike.**~~ — closed in session 21: an included source is named by
   the URL it resolves to (§10). Raised by Codex's review of plan step 11: named as its argument
   was written, two files that two sources each include as `common.psi` gave errors located alike,
   and the second batch (§11), ordered by the name, put both after the first includer.

10. ~~**`impl/hocon` and `impl/yaml` have no depth limit.**~~ — closed in session 25: `impl/yaml`
    limits a file to 256 levels, aliases followed, and `impl/hocon` is documented for trusted input
    only. Found in session 22, on the default 1 MB stack: typesafe-config parses and resolves by
    recursion with no limit of its own, and overflows past about 6 000 levels of `{ … }`, 1 000 of
    `[ … ]`, 3 000 keys of a dotted key or 6 700 links of a chain; snakeyaml-engine 3.2 has no
    nesting limit either, unlike SnakeYAML's `nestingDepthLimit`, and overflows somewhere past
    3 000 levels of `[ … ]` and before 1 000 of block mappings.

11. ~~**Merging over a substitution or a block of injections alone**~~ — settled in session 36: a
    merge with either waits until it is resolved, and merges as `:` does (§7).

12. ~~**Stack headroom.**~~ — closed in session 45 by a lower default limit, 128 (§11). Raised by
    the user in session 40: the depth limit kept no input from overflowing a stack of 1 MB, but
    only from a stack nearly empty when the load starts. Measured in session 43 on a map of maps
    256 levels deep, a few loads after the JVM started, where C1's frames make it worst: 880 KB,
    about 620 KB once the parser's frames were slimmed. Measured in session 45 on each phase, the
    parser was not alone: merging, resolving and rendering each took 450 to 550 KB at 256, and a
    chain of substitutions written in reverse 710 KB, all of it resolving. At 128 the costliest
    load takes about 420 KB. The ways considered:
    - **Fewer and smaller frames** on the path a nested value recurses through (done in session 43):
      `statement`, `indented` off it, the state of `items` and of a block opened by indentation in
      fields rather than locals.
    - **A lower default limit** (done in session 45): one line, every phase relieved at once, a
      source deeper than it needing `withDepthLimit`.
    - **An explicit stack** in place of recursion: depth would cost no stack at all, but only in
      the phases rewritten, and every phase that walks the tree takes as much as the parser; the
      recursive descent, its recovery from errors and indentation, `Merge`, `Resolve` and `Render`
      all rewritten, for a depth no configuration reaches. Not needed, by the user's call.
    - **`scala.util.control.TailCalls`**, the user's suggestion, as that explicit stack without one
      of our own: depth goes to the heap. The catch: a `try`/`finally` or `catch` around a recursive
      call no longer wraps it, the deferred call running after the `finally` — the parser's `dots`,
      `levels`, `open` and `layouts` are restored that way, and `Broken` and `Halt` caught — so those
      go into continuations; and an allocation every step.
    - **A thread of its own** for the load, its stack sized by the limit, opt-in on the builder: the
      only way the promise holds whatever the caller has used, but a handler then runs in another
      thread, `ThreadLocal`s other than inheritable ones not seen, and an interrupt of the caller
      not reaching it.

13. ~~**Which directives may be called late**~~ — settled in session 50: all of them (§6).
14. ~~**Blocks and sequences written as arguments**~~ — settled in session 50: an argument is any
    value a field can have, braces only (§6); planned for the next step of the implementation,
    with late calls.
15. **Generic transformers** (session 56): `head` of any `Seq[T]`, `sort` of any `Seq[T]` with an
    ordering, a decoder of `Seq[T]` built from that of `T`. A transformer is monomorphic in v1
    (§9); these would have the loader infer `T` along the chain, `h8io.reflect`'s `Kind1` taking
    a type apart and building one. Not before a case needs it; adding them breaks no file.
16. **Chains in code** (session 56): `t1 ~> t2` composing transformers in Scala, as a file writes
    them, the types checked by the compiler, to register under one name. Parameters belong to a
    link, never to a chain (session 60): each link's arguments are given where the chain is
    composed, and the chain takes none, so a file calls it by its name alone. No case needs it, a
    `Transformer` of the program's own calling the links being the same in a few lines more. Not
    before a case needs it; adding it breaks no file.
17. **Secrets outside Psi** (session 60): `impl/yaml` and `impl/hocon` set no secret (§5). YAML has
    one tag to a node, so a `!secret` tag would take the place of any other; HOCON has nothing to
    write it with. A loader's rule by key, `password`, `*secret*`, `token`, as Spring Boot masks by,
    would serve all three, and misses a key named otherwise. Not before a case needs it; adding
    either breaks no file.
18. **Assigning by index** (session 65), the user's interest: a field whose key addresses an
    element, `servers[0].port: 8080`, as `Id.path` writes the address, so that a later source
    changes one element without restating the sequence. Nothing is decided. A `[` after a key is
    `ExpectedColon` today, so adding it breaks no file. Open:
    - **An index past the end**: `a[2]` of two elements, appending or an error, and `a[5]`, which
      would leave holes. My proposal, not taken: an error both, an index only an address,
      appending left to injections.
    - **When the length is known**: an injection or a late call in the sequence moves the
      indices only once resolved, so the assignment would wait for `Resolve`, as a merge with a
      substitution waits (§7); otherwise `a[1]` names one element before it and another after.
    - **Merging**: `a[0]: { … }` merging into the element and `a[0] := …` replacing it, the rules
      of `:` and `:=` with an address for a key; an element, or a sequence, not there yet —
      presumably an error, not made.
    - **Order**: a later `a: [ … ]` replaces the whole sequence, and an earlier `a[0]: …` with it,
      as anything before `:=` goes; consistent, and may surprise.
    - **Which keys**: an index anywhere in a dotted key (`a[0].b[1]: x`, `a[0][1]: x`), and the
      block form after one, `a[0] { … }`.
    - **The editor plugins**: neither reads an index in a field's key, the IDEA plugin's parser
      nor the VS Code plugin's TextMate grammar.

## 14. Decision log

Each entry records what was chosen, and — where it matters — what was rejected and why. A rejected
alternative listed here should not be re-proposed without new information.

### Session 1 — 2026-08-31

- **A format of our own, rather than another wrapper.** Considered and set aside in the same
  discussion: a `Node` implementation over plain Scala collections, a loader for env vars and system
  properties, and a Scala Native cross-build. Those are separate modules if they are ever wanted;
  none of them is this one.
- **Nested blocks with braces.** Rejected: flat `a.b.c = v` paths (smallest parser, but the file
  stops showing the shape of the tree), indentation (hardest lexer, and it would look like YAML
  while behaving differently), INI-style sections.
- **Everything in v1** — tags, substitutions, includes, multi-line strings. The scope is knowingly
  large; the format is meant to replace HOCON for our own use, and a subset that cannot express an
  existing config would not do that.
- **Directives instead of keywords.** The user's call, and the one structural idea in the format:
  `include` in HOCON is a magic word that cannot be used as a key and cannot be extended.
  `@name(arg = …)` gives an open set with room for whatever comes after `@include`.
  Consequence discovered while writing this up: directive arguments cannot contain substitutions
  (§6, §8) — the phase order forbids it.
- **Tags on containers, not only scalars.** `ISome.tag` exists on every present node, so restricting
  tags to leaves would throw away a field the protocol already has.
- **HOCON-style substitution lookup** (tree, then system properties, then environment). Rejected: an
  explicit `${env:…}` form, which shows the value's origin in the file but breaks the habits of
  everyone migrating from HOCON.
- **Triple quotes with the common indent stripped.** Rejected: raw triple quotes with no stripping
  (config indented inside a block would carry the block's indentation into the value), heredocs.
- **Name deferred.** Candidates raised and not chosen: `native` (collides with Scala Native, and is
  a Scala 2 keyword — the package would need backticks), `SCON`, `H8CON`, `H8`, and role-based names
  like `cfg-text`. To be settled before any code is written, since it appears in the directory,
  artifact id, package, file extension and loader object name.

### Session 2 — 2026-09-25

- **Error model: `Either`.** The reason given was dependency minimisation, held to as long as
  possible. Rejected: exceptions (what `HOCON` and `YAML` do today) and `Validated` (pulls in Cats).
- **Report as many errors as possible, not the first one.** The user's requirement, added after the
  first draft of this entry said "first error only" because `AndError` lives in `schema`. Resolved
  without Cats: the left side is a module-local non-empty error list that is itself a `CfgError`,
  and the parser recovers at synchronisation points (§11).
- **Phases are gated, and substitution errors name root causes only** (§11). Both proposed in
  session 2 and accepted as written: running substitutions over a tree with holes cut by recovery
  would report fields that exist but were skipped, and reporting every dependant of a failed
  reference buries the one line that needs fixing.
- **`null` is a reserved word — probably the only one.** Rejected: a `!null` tag (tags are for the
  decoder, and `INull` already has a `tag` field of its own), an `@null` directive (directives
  expand to maps or nodes during parsing; spending one on a constant is ceremony), an empty value
  (invisible, and easy to produce by accident). This amends the "no special words" row in §2 rather
  than overturning it: the directive system still covers everything extensible.
- **A quoted key is indivisible.** Dots split only between key tokens, so `"a.b"` is one key. This
  matches what `Id.path` already renders.
- **Substitution location: reference site, with the definition site carried along.** The user's
  proposal of two location types. Rejected: definition site only (the proposal in session 1) — it
  points away from the line that actually put the value there.
- **Every node of a grafted subtree gets a `ReferenceLocation`**, not only its root.
- **A concatenated scalar carries the list of its sources**, one `ReferenceLocation` per `${…}`.
  Rejected: a plain `SourceLocation` at the reference site, which forgets where the parts came from.
- **`impl/hocon` stays**, alongside this module, rather than being retired by it.
- **Indentation deferred, braces only in v1.** Raised by the user as Scala 3-style dual syntax, which
  is new information against session 1's rejection (that rejected indentation *instead of* braces).
  Kept as an open question (§13) with the mechanics recorded there; the user's rules so far: tabs in
  indentation are an error, and a misaligned dedent is reported on every line until indentation
  matches the stack again.

- **Unquoted scalars contain no whitespace; a value with spaces is quoted.** The user's rule, and it
  applies to v1, not only to indentation: it replaces "unquoted scalars run to the end of the line".
  Since every value is a string anyway, nothing is lost but the quotes. It is what makes the
  indentation sequence marker unambiguous — `- 5` is an element, `-5` and `"- 5"` are scalars —
  and it turns a stray second word on a line into an error instead of part of the value.
- **`{` must be on the key's line.** Forbidden in v1 so that a key at the end of a line stays free to
  open an indentation block later (§13). Rejected: allowing it, which would make that position
  ambiguous the moment indentation is added.
- **A map inside an indentation sequence is written as in YAML**: first field on the `- ` line, the
  rest aligned under it. Rejected: `-` alone on a line with the map below it, and allowing both.
- **`:` between key and value, not `=`.** The user's preference, and close to Scala 3. `=` is as
  common inside values as `:` (SQL, expressions), so neither frees values from quoting. The known
  cost: a file with `:`, indentation and `- ` looks like YAML, and pasted YAML mostly fails loudly —
  multi-word values, block scalars, anchors — but `a: 'x'` and `a: ~` would parse silently to
  something else (§13). The gain: `key:` at the end of a line becomes a natural indentation opener,
  as in Scala 3, and the proposal in §13 now uses it. Rejected: allowing both `:` and `=` as HOCON
  does — two spellings for one thing.
- **Details of `:`.** Whitespace or end of line is required after it. An unquoted value may not
  start with `'`, which closes the silent YAML difference for `a: 'x'`; `~` gets no rule, being one
  character with `null` spelled out. Directive arguments keep `name = literal`: a call with named
  arguments, as in Scala, distinct from fields.
- **Separators: `,` and newline only.** Whitespace never separates — `[foo bar]` with forgotten
  quotes would otherwise silently become two elements, the same failure `a: foo bar` was made an
  error to prevent; for the same reason concatenation parts must touch. After any value comes a
  separator, a comment or a closing bracket. Empty elements are errors; a trailing separator is
  allowed in sequences and blocks. Directive arguments follow the same rule. Newline is LF or CRLF.

### Session 3 — 2026-10-05

- **`:=` for explicit replacement.** The user's proposal. Deep merge left no way to drop a key that an
  earlier source or an include defined; `:=` discards the earlier value whatever it was. `:` keeps its
  meaning, and so does the block form `key { … }`. The spelling matches sbt.
- **No append operator.** Proposed together with `:=` as `:+` (append to a sequence, merge into a
  map), then dropped by the user: appending can later be expressed as a value expression such as
  `a: ${b} + ${c}` (§13), while replacement has no other spelling. Also discussed and left with it:
  whether `:+` takes an element (as in Scala and HOCON's `+=`) or a sequence.
- **Merging over an unresolved substitution is unspecified** — found while discussing `:+`, but it
  applies to plain `:` already. Recorded as open (§13).
- **Value expressions parked.** Sequence concatenation through expressions is left for later, by the
  user's call: it is not simple from any angle. §13 keeps it as a parked item.
- **No merging over a substitution in v1** (§7). The user's call, the first of two readings offered:
  deep merge stays, but a `:` merge where one side is a whole-value `${…}` and the other a map or a
  substitution is an error pointing at `:=`. Rejected for now: a deferred merge resolved in phase 4
  (HOCON's `ConfigDelayedMerge`), which is what lifting the restriction later would take. Also
  offered and not meant: dropping deep merge from v1 entirely.
- **A merged map takes the later tag if written, the earlier one otherwise** (§7). The user's call.
- **Name: DEF, Declarative Extensible Format.** The user's proposal; "extensible" stands for the
  directive system (§6). `def` is a keyword in Scala 2 and 3, so the package cannot carry the name.
  The user rejected backticks (``h8io.cfg.impl.`def` ``) — every user importing the public location
  and error types would have to write them. Read as an acronym, the name fits the `HOCON`/`YAML`
  convention for the loader object. The package and the sbt project are `defg` — *def* + *cfg*,
  offered by the user half as a joke: no keyword, no association with anything else, searchable.
  Rejected: `df`, briefly adopted, because it reads as a Spark DataFrame and the format is expected
  to be used with Spark, where a local `df` would also shadow the package; an upper-case package
  `DEF` (clashes with the object of the same name and goes against JVM convention); `defs`, which
  the user did not like. The extension `.def` was checked: GitHub Linguist
  maps it to no language, and its other uses (Windows linker module-definition files, Apptainer
  container definitions, Modula-2) barely overlap with a Scala project's resources.

  **Superseded in session 10:** the format is Ψ (Psi), and the entries of this log call it so.
- **Correction to session 1:** `native` is not a Scala 2 keyword (Scala has the `@native` annotation,
  not a reserved word). The collision with Scala Native alone is enough to keep it rejected.

### Session 4 — 2026-10-15

- **`<source>` in a location is the source as it was named** (§10): the full URL for a source given
  to the loader, the argument as written for an include. The user's call — "the full URL or a
  relative path" — refined into this rule. Rejected: the full resolved URL everywhere (long, and an
  include shows up under a name its author never wrote); the file name alone (ambiguous across
  directories and meaningless for a URL or a resource); a path relative to the working directory
  (includes resolve against the including file, never the working directory, §6).
- **Line and column 1-based, column in code points, tab = 1** (§10). The user's call, on the
  recommendation. Rejected: UTF-16 units — what `String.length` gives, but an astral character such
  as an emoji counts twice and the column drifts from what the editor shows. Not discussed: grapheme
  clusters (`e` + combining accent as one column) — they need `BreakIterator`, and editors disagree
  about them anyway.

### Session 5 — 2026-10-24

- **Backticks for names, double quotes for values** (§3). The user's proposal, after weighing SQL's
  separate identifier quotes. A key — in a field, a dotted key, a `${…}` path or a tag — is bare when
  it matches `Id.SafeKeyPattern` and in `` `…` `` otherwise; `"…"` is only a scalar, and `"port": 1`
  is an error. Gained: the role of a token is lexical, a name in value position stays free for
  later syntax, and paths, tags and directive arguments read by one rule. Paid: `Id.quote` in `cfg`
  moves to backticks, changing the paths every loader prints (accepted by the user); JSON and HOCON
  habits break (intended — strictness is preferred over compatibility with HOCON and YAML); inline
  code in the Markdown docs needs double backticks. Rejected: `"…"` for keys, as before — position
  already tells a key from a value, but it closes value position to names for good. Supersedes
  session 2's `"a.b"` example; the indivisibility it records stands.
- **A quoted safe key is allowed**: `` `port` `` is `port`. The user's call — it does not weaken
  strictness, and a generator of configs need not reproduce `SafeKeyPattern`.
- **No raw newline inside `` `…` `` or `"…"`.** Agreed on the recommendation.
- **Tag names follow the key rule; a quoted tag is taken verbatim**, like YAML's `!<…>`. Agreed; the
  prefix and the string in `ISome.tag` were settled later the same session (below).
- **Backslash escapes inside backticks**, the same set as in `"…"` (§3). The user's call, on the
  recommendation: one escape grammar for the whole language, and every string representable, which
  the round-trip property of `Id.path` needs. Rejected: doubling as in SQL (``` `my ``key`` ``` for
  ``my `key` ``) — a second mechanism beside the backslashes of `"…"`, and with raw newlines
  forbidden a key holding a control character could not be written at all; both forms at once —
  two spellings of one thing. Both quotes being escapable in both forms follows from the one set.
- **Comments are `//` and nesting `/* */`; `/** */` is reserved for doc comments** (§3). The user's
  call. Reasons: C-style comments suit the user's taste better than `#`, which reads as a scripting
  language, and Psi is meant as a base for DSLs, which may want documented configuration — `/** */`
  is the familiar form, `#` has none (`##` would be weak). Comments open only outside an unquoted
  scalar, so URLs need no quotes, at the price of `a: 1//x` being one scalar; values starting with
  `//` or `/*` (globs) need quotes. Block comments nest, as in Scala. Doc comments are positioned
  and kept as tokens from v1, so that giving them meaning later breaks nothing. Rejected: `#`, the
  session 1 choice, and with it the "deliberately one comment form" rule.
- **`ISome.tag` holds the tag's name only**, without the prefix or the quotes (§5). The user's call:
  both are syntax of the format and meaningless in the value. `impl/yaml` drops the leading `!` to
  match, a breaking change to `cfg-yaml`. Rejected: keeping YAML's `!` (the string would depend on
  the syntax that wrote it); letting Psi and YAML differ.
- **Tags need a prefix.** Rejected: `key: tag value`, unambiguous since an unquoted scalar holds no
  whitespace, because it takes over the position the "stray word is an error" rule guards:
  `greeting: Hello world` with forgotten quotes would become tag `Hello`, `[a b]` with a forgotten
  comma one tagged element, and in `level: debug info` a reader cannot tell which word is the tag.
  **Reopened** by the user later the same session, then closed again: the prefix stays. Tags may
  become several per node, as CSS classes are, and `a b value` cannot be read with more than one.
- **Tags take `@`, directives take `#`** (§5, §6). The user's proposal, swapping the session 1
  directive prefix. Tags are metadata on a value, as annotations are on a class (`@a @b value` reads
  as stacked annotations); directives are expanded during parsing, as by the C preprocessor
  (`#include`). Values starting with `@` or `#` are quoted, which the user accepted. `@name(` is an
  error for now, so arguments to tags stay available. Rejected: `!` (YAML's, no merit left once the
  tag string dropped it), `#` for tags with `@` directives, and no prefix (above). Pasted YAML
  comments fail loudly either way.

### Session 6 — 2026-10-26

- **The reason behind all of the below** (§5): the low-level protocol gives tags no meaning; the
  meaning of tags and how different tags merge are left to the higher level, so the rules here are
  the neutral, lossless ones. The user's statement, recorded so it is not forgotten.
- **Several tags per node, as a set** (§5). The user's call. Order carries no meaning, as with CSS
  classes; `ISome.tag: Option[String]` becomes `ISome.tags: Set[String]` in step 2 of the plan,
  together with the `!` change, so the API breaks once. Rejected: the user's own candidate from
  session 5, a tag that is one collection-valued annotation (`@[a, b]`) merging as a sequence does
  — it keeps "later wins" and order, and the user preferred classes that accumulate.
- **A merge takes the union of tags** (§7), replacing session 3's "the later tag if written, the
  earlier one otherwise", which existed only because a node had one slot.
- **A graft adds the written tags to the grafted node's** (§9). The user's call: the same union as
  in a merge.
- **`:=` is the only way to drop an inherited tag in v1; `@-name` is reserved** for a finer way
  (§5). The user's call. Free because a bare tag name cannot start with `-`; a backticked one can
  and stays an ordinary tag.
- **A tag written twice on one value collapses into one** (§5). The user's call; a set has no
  duplicates to report.
- **A concatenation carries only the tags written before it** (§9). The user's call: it is a new
  value, not a graft, so the tags of the referenced scalars do not reach it.

### Session 7 — 2026-10-30

- **A directive name follows the key rule** (§6): bare when it matches `Id.SafeKeyPattern`, in
  backticks otherwise. The user's call — the same rule as for every other name.
- **`${` is a substitution in every kind of scalar, quoted ones included; a literal one is `\${`**
  (§3). The user's call, after a misunderstanding earlier in the session recorded the opposite.
  Rejected: HOCON's rule, under which `${` inside quotes is literal and a substitution has to stand
  outside them (`"jdbc:"${host}`). `\$` joins the shared escape set; backticks hold no
  substitutions. `"""…"""` substitutes too; its literal `${` is left to the revision of multi-line
  strings.
- **Substitutions stay as they are in v1; templating to be looked at in the direction of
  StringTemplate 4** (§13). The user's call.
- **A byte order mark at the start of a source is skipped** (§3). The user's call. Rejected: an
  error — editors on Windows still write one, and it carries no meaning in UTF-8.
- **A tag may precede a multi-line string** (§5). The user's call; the grammar in §4 allowed it
  already, the plan asked to confirm it.
- **Multi-line strings reopened** by the user, to be thought through again before step 2 lexes
  them (§13).
- **The final newline of a multi-line string is explicit** (§5): the newline before the closing
  `"""` is dropped, symmetrically with the one after the opening, and a value that ends in `\n`
  has an empty line before the delimiter. The user's idea. Rejected: YAML's `|` / `|-` / `|+`
  markers, and Java's rule that the closing `"""` on its own line keeps the newline — both make an
  invisible detail decide the value.
- **Multi-line strings keep `"""`** (§5). Considered at the user's suggestion: a single `"` followed
  by the end of the line opening a multi-line string, since that newline is dropped anyway.
  Rejected, with the user's agreement: a `"` in the value would then close it, so the string either
  needs `\"` and loses being raw (a regex's `\d` becomes an error, §3) or cannot hold a `"` at all;
  a stray `key: "` would swallow the file up to the next quote instead of failing on its own line
  (§3, §11); and a space after the `"` would decide the mode invisibly.
- **Two forms of `"""`, block and one line** (§5). A block needs the end of the line right after the
  opening delimiter; text there makes a one-line string, which must close on the same line, and a newline in it is an error. The user's call, on a proposal: a first
  line after the delimiter has no column in common with the rest, which is what forces
  `stripMargin` on Scala and `dedent` on Python, while forbidding the one-line form outright would
  leave a regex with no way to be written without escapes. **Both forms substitute `${…}`** — the
  user's point: a one-line form that did not would mislead. They differ in layout only; the literal
  `${` stays open for both (§13).
- **A run of more than three quotes closes at its last three** (§5), Scala's rule, so a value can
  end in `"`. The user's call, on a proposal.
- **Whitespace between the opening `"""` of a block and the end of its line is an error** (§5), not
  fatal. The user's call, replacing the proposal to ignore it: it is invisible, and the slot after
  the delimiter is wanted for markers (§13).
- **Indent markers after the opening `"""` of a block** (§5): `<` strips all leading whitespace, `|`
  the first line's indent, `=` none, `>` folds as in YAML; no marker is Java's rule, the closing
  delimiter's column counting. The user's idea and choice of symbols. Rejected: `>` for keeping
  whitespace, which a YAML reader would take for folding. **Superseded in session 9:** `>` keeps
  the indent, `+` folds, `=` is gone.
- **The newline rules hold under every marker** (§5) — markers change leading whitespace only. The
  user's call, on a proposal.
- **Indents compare character by character; a mismatch is an error** (§5), including a line under
  `|` indented less than the first. The user's call, on a proposal.
- **An explicit indent width as in YAML** (§13): the user's pick over the closing delimiter's column
  for keeping a deliberate indent — which is kept as well, as the rule for no marker.
- **Folding under `>` follows YAML** (§5): the indent stripped as with no marker first, a deeper
  indented line left unfolded, an empty line a newline. The user's call, on a proposal.
- **The width counts from the indent of the opening line**, as in YAML (§5). The user's call, after
  an example: an absolute width — that many characters stripped — changes the value silently when a
  formatter shifts the block. The proposal's argument for it, that leading whitespace outside a
  string must carry no meaning (§13 item 2), was overstated: that constraint keeps v1 files from
  changing meaning once indentation arrives, and the indent of the opening line stays its indent
  under either syntax. Written `"""N` or `""">N`, N from 1 to 9 as in YAML.
- **Markers do not combine**, but for a width after `>` (§5). The user's call, on a proposal.
- **`"""|` dropped** (§5), on the user's question of how it differs from no marker. It gives the same
  value except where the first line is deeper than the rest (an error under `|`) or the closing
  delimiter stands left of the text (ignored under `|`): a weaker copy of the rule for no marker,
  whose only gain — independence from the closing delimiter — the explicit width gives more
  robustly. The user's call. `|` stays free, being an unknown marker; the candidate for it later is
  a margin as in Scala's `stripMargin`, each line starting with `|` after its indent.
- **Trailing whitespace is stripped from every line of a block** (§5), as Java does — under every
  marker, `=` included, which is about leading whitespace only; before folding; in the source text,
  so a substituted value keeps its own. The one-line form keeps it. The user's call: a value that
  needs trailing whitespace is exotic, and invisible spaces are a common source of bugs.
- **A CRLF in a block becomes LF in the value** (§5), as in Java; a substituted value keeps its own.
  The user's call. Rejected: keeping the file's newlines, which makes the value depend on the
  editor and on git's `core.autocrlf`.
- **A triple-quoted string takes no part in a concatenation** (§5, §9), in either form and on either
  side; what may follow it is what follows any value. The user's call: a substitution goes inside
  the quotes, which substitute anyway, and nothing else was seen to need the slot. An error with
  that hint, rather than silence, so the slot stays free.
- **`\"""` is the single escape of a triple-quoted string** (§5), as in Java; any other `\` stays
  literal. The user's call, on a proposal. Its cost: a `\` right before the closing delimiter
  escapes it, so a value ending in `\` needs the block form or `"…"`.
- **`\${` is the second escape of a triple-quoted string** (§5), the same as in `"…"`. The user's
  call, on a proposal. Turning substitution off for a whole block, which a script full of `${`
  wants, is left to templating (§13 item 4). With this §13 item 3 is closed.
- **Options inside `${…}` noted for later** (§13 item 4): `${array; null="-1", separator=", "}`. The
  user's idea, explicitly not in v1.
- **Indices in substitution paths** (§9): `${x.y[7].z}` is valid. The user's call, closing a gap of
  step 4. The rest follows from the round-trip promise of §3 — a path inside `${…}` is exactly what
  `Id.path` renders, so an index has no sign and no leading zeros; an index out of range is treated
  as a missing key.
- **The `description` of every location** (§10): a concatenation lists its parts as a reference
  does, comma-separated in one pair of parentheses; the environment and system properties are named
  in words. The user's call, on a proposal, at the start of step 1. Rejected: one part per line,
  which makes `description` multi-line.
- **Values never join into a concatenation** (§9): a concatenation is one scalar with `${…}` inside,
  and `"jdbc:"${host}"/db"` is an error. The user's call at the start of step 2b: the form reads
  badly and `"jdbc:${host}/db"` says the same. Supersedes session 2's touching parts and session 7's
  rule for `"""`, which now follows from the general one.
- **A `"` or `` ` `` inside an unquoted scalar is an error** (§3), with a hint to quote the value.
  The user's call: kept, `abc"def"` would silently carry its quotes.
- **A source that is not UTF-8 ends as unreadable** (§3), at the first bad byte. The user's call.
  Rejected: replacing it with U+FFFD, which corrupts a value silently.
- **A comment counts as whitespace** (§3), so a newline inside `/* … */` does not separate. The
  user's call. Rejected: such a comment counting as a newline.
- **No whitespace inside `${…}`** (§9): `${ a }` is an error with a hint. The user's call, on the
  recommendation — the path is written as `Id.path` renders it.
- **A lone CR is an error** (§3), anywhere in a source, quotes included; a value that needs a CR
  writes `\r` in `"…"`. The user's call, on a proposal giving the reasons. Tools disagree on what a
  lone CR is — VS Code and IntelliJ show a line break, `cat`, `less`, `grep`, `wc` and `git diff`
  one line — and a newline separates and ends a `//` comment, so any reading but an error makes
  `// old\rkey: v` a field to one reader and a comment to another. A terminal returns the carriage
  on a CR, so under `cat` the text after it overwrites the text before: `x: evil\r// harmless`
  displays as a comment. Line numbers (§10) would disagree with the editor or with `grep -n`,
  whichever reading were taken. Real sources hold a lone CR only from Mac OS 9 or from damage — a
  botched conversion, a split CRLF — which the error catches. And an error can be relaxed later
  without breaking a v1 file; the reverse cannot. Rejected: a newline, as in YAML 1.2, for the
  disagreement above; whitespace, as in JSON, which hides a field in the comment before it while the
  editor shows two lines; an ordinary character, which leaves an invisible CR in a value.

### Session 8 — 2026-11-04

- **Whitespace is space and tab; every other whitespace character outside quotes and comments is an
  error** (§3), read as whitespace once reported. The user's direction: whitespace as close to Scala
  3, YAML and Python as possible, with indentation as an alternative to braces coming later (§13).
  All three take a tab between tokens. Scala 3 and Python reject NBSP and the like, which YAML keeps
  in a value invisibly — the class of mistake that `a: foo bar` being an error guards against (§3),
  since `foo<NBSP>bar` would otherwise pass as one scalar. Form feed, whitespace to Python, is left
  out with YAML: a config has no use for it.
- **A tab in indentation is an error already in v1** (§3), rather than only once indentation is
  significant (§13). YAML's rule; Scala 3 and Python accept tabs and reject only a mix that cannot be
  compared. Made an error now because v1 must give leading whitespace no meaning that indentation
  could later contradict (§13), and a rule can be relaxed after v1 without breaking a file, not
  tightened. Blank and comment-only lines are exempt, as they take no part in indentation.
- **NEL, U+2028 and U+2029 are errors anywhere** (§3), quotes and comments included, for the reasons
  that make a lone CR one (session 7): VS Code shows them as a line break, `cat` and `grep` do not,
  so `// old<U+2028>key: v` is a field to one reader and a comment to another. The user's call. In
  `"…"` and backticks they are written with `\u`, and in `"""…"""` too, by the entry below. Other
  whitespace stays content inside quotes: NBSP has uses in text and breaks no line.
- **`"""…"""` takes the escape set of `"…"`** (§3, §5), `\\`, `\n`, `\r`, `\t` and `\u` included;
  a `\` outside the set is an error, as in `"…"`. The user's call, superseding session 7's two
  escapes (`\"""`, `\${`) and raw content. The trigger was the entry above: a raw string has no
  way to hold a lone CR, NEL, U+2028 or U+2029, and a `\u` on its own would have left no way to
  write a literal `\u0041`. One escape grammar for every kind of string, as session 5 chose for
  backticks. Java's text blocks work the same way, escapes included, and so does the order:
  escapes are interpreted after the layout rules, so `\t` at the end of a line and `\n` under
  folding survive. Its cost: a backslash is doubled, in regexes and Windows paths above all —
  `"""^\\d+"$"""` — but a forgotten one is an error, not a silent change. The cost of session 7,
  a value unable to end in `\` right before the delimiter, goes away: it is `\\"""`.
- **Raw strings `'…'` and `'''…'''`, as Perl's single quotes** (§5): no substitutions, and `\'` and
  `\\` the only escapes, any other `\` ordinary. The user's call, on a proposal following the entry
  above: escapes in `"""` cost regexes and Windows paths their backslashes, and a raw string beside
  the escaped one, as in Python and Rust, gives them back. `'` at the start of a value was reserved
  already (session 2), so no v1 file changes meaning, and YAML's `'x'` now means what it means
  there. Substituting nothing settles the common case of §13 item 4, a script full of `${`; it does
  not mislead as a one-line `"""` without substitutions would have (session 7), the delimiter
  itself saying so. Departing from Perl, `'…'` holds no raw newline, as `"…"` holds none, so an
  unterminated one is reported on its own line; `'''…'''` is the multi-line form, with the layout of
  `"""`. Rejected: YAML's and SQL's `''` for a quote, which leaves a backslash before the closing
  delimiter unwritable; Perl's escapes also give `'''` a literal `\'''`. The cost of Perl's rule:
  `\\` collapses, so a UNC path doubles its leading backslashes.

  **Superseded in session 9:** the one-line form of `"""` and `'''` is gone; `'^\d+"$'` is how a
  regex is written now.

**Confirmed after session 8** — proposed during the review of step 2b and written into the spec
then; confirmed by the user on 2026-11-06, before step 2c:

- **`'…'` on one line only**, departing from Perl, whose single quotes span lines (§5). The reason
  is the one for `"…"`: an unterminated quote reported on its own line. Rejected: Perl's rule as it
  stands, with `'''…'''` then only for the layout rules.
- **Escapes in `"""…"""` interpreted after the layout rules** (§5), Java's order (JEP 378): the
  layout reads an escape as the characters written, so what it produces is kept. `\t` at the end of
  a line survives the stripping of trailing whitespace, `\u0020` at the start of one is not indent,
  and `\n` survives folding. Rejected: escapes first — `\t` would then be stripped, leaving no way
  to end a block line in whitespace; `\u0020` would count as indent; and `\n` would be folded into
  a space or, under no marker, start a line with no indent and drop the common indent of the whole
  block to zero.
- **Whitespace other than space and tab inside `${…}`**: `${a<NBSP>b}` is one
  `InvalidSubstitution`, and the NBSP is skipped with the rest of the broken substitution, with no
  error of its own (§3, §9). One error per mistake, as §11 wants. Rejected: reporting both.

### Session 9 — 2026-11-06

- **No one-line form of `"""` and `'''`** (§5): a triple-quoted string is always a block. The
  user's call, finding the rules around the one-line form too tangled — which text after the
  delimiter is a marker and which a value, whether an unclosed line is fatal — for what it bought:
  a short value with quotes is written in `"…"` with `\"`, or in `'…'`, which needs no escape for
  `"` or `\`. Supersedes session 7's two forms, and with them the example `"""^\\d+"$"""`.
- **Whatever follows the opening delimiter on its line is the marker** (§5): one that is not known
  — `|`, `abc`, `a b`, `abc"""` — is an `UnknownMarker`, not fatal, and the block is read as with no
  marker. The user's call, against making any of it fatal: a fatal error ends the source for good,
  while a `"""` with a wrong marker is likely to be closed further down and read. Whitespace after
  an unknown marker is part of that one error; after a known marker or none, an error of its own.
- **`>` keeps the indent, `+` folds; `=` is gone** (§5). The user's call: `<` and `>` read as a
  pair — the text pushed to the left edge, or left where it stands — which is more logical than
  YAML's `>` for folding, and compatibility with YAML is not a goal for markers. Reverses session 7,
  which rejected `>` for keeping whitespace as misleading to a YAML reader. The width goes with
  folding: `"""+2`; `"""<2` and `""">2` are errors, as `"""=2` was. `=` becomes an unknown marker,
  free again; keeping it as a synonym of `>` was rejected — one spelling per rule. Noted when the
  symbol was picked: YAML's `|+` means keeping trailing newlines, so `+` does not read as folding
  to a YAML reader either.

**Open after session 9** — the user is thinking about markers and about the characters a string may
hold; to be settled before #134 (step 2c) merges:

- **Markers.** The set now: none (Java's rule), `<` strips all of the indent, `>` keeps it, `+`
  folds, a width `N` or `+N`; markers do not combine but for `+N`, `<N` and `>N` being errors; any
  other text after the delimiter an `UnknownMarker`, not fatal. Free and noted for later: `|`, the
  candidate for a margin as in Scala's `stripMargin`, and `=`, freed in this session. Open whether
  the set changes again, and how a marker that is not about indent — turning substitution off, or
  changing its syntax (§13 item 4) — would combine with the indent markers, which do not combine
  today.
- **Characters in strings.** As it stands: lone CR, NEL, U+2028 and U+2029 are errors anywhere,
  dropped once reported, and in `"…"`/`"""…"""` written as escapes; a raw string cannot hold them
  at all. Other whitespace (NBSP, FF, VT, …) and tabs are content inside quotes. **Other control
  characters — U+0001 and the like — are not restricted anywhere**, in quotes or out: the lexer
  only catches those Java counts as whitespace (FF, VT, U+001C–U+001F). Open whether they become
  errors, inside quotes, outside, or both, and how they are written then. **Settled in session 10**
  (below).

### Session 10 — 2026-11-07

- **Control characters other than tab are errors anywhere** (§3), quotes and comments included:
  C0 but tab, LF and the CR of a CRLF, then DEL and C1. The user's call. Until then the line ran
  where Java's `Character.isWhitespace` happens to draw it: FF, VT and U+001C–U+001F were errors
  outside quotes and content inside, while U+0001 or ESC passed anywhere. So `a: a<SOH>b` was a
  scalar of three characters that reads as two, contrary to session 8's rule against invisible
  differences; a NUL reached a value and failed far downstream; and an ESC in a value quoted by an
  error message drove the terminal. JSON forbids raw C0 in strings, TOML every control character
  but tab, YAML everything outside its printable set. Handled as a lone CR is: reported where it
  stands, read as whitespace outside quotes, dropped inside; inside `${…}` reported on its own
  beside the `InvalidSubstitution`, the invisible character being the cause. Escapes still write
  one — an escape is visible — and a raw string cannot hold one, as it cannot hold a lone CR. FF
  and VT move from `ForeignWhitespace` to the new `ControlCharacter`, and inside quotes from content
  to errors. Rejected: forbidding them only outside quotes, where they matter least — a value in
  quotes hides one as well as an unquoted one does.

- **The format becomes Ψ — Psi — once step 2 is done** (plan step 2d), everything renamed: the
  format, the loader object, the `Def*` types, `impl/def`, the sbt project, the package and the
  artifact, and this document and the plan with them. The user's call: just the letter, no
  acronym — the idea is the soul of an application, its configuration. Ψ is a valid identifier and
  no keyword, so the `defg` workaround of session 3 goes: `impl/psi`, sbt project `psi`, artifact
  `cfg-psi`, package `h8io.cfg.impl.psi`. Three
  extensions are accepted — `.Ψ`, `.ψ` and `.psi`, the ASCII one for whoever cannot type the
  others — and a search for a file tries them in that order. Supersedes session 3's DEF and
  `.def`. Noted against it: PSI is also IntelliJ's Program Structure Interface, the API an IntelliJ
  plugin for the format would be written in, and `.psi` has minor binary uses (PrimalScript help,
  Psion audio, PhotoScape images) and ParaSail's interface files.

- **Markers are an open set, as directives are** (§5, §6). The user's idea: the loader is built
  with marker handlers as it is with directive handlers —
  `Psi.builder.withMarkers(markers: (String, MarkerProcessor)*).withDirectives(directives: (String,
  DirectiveProcessor)*)` — the format fixing only the syntax of a marker, and names may be longer
  than one character. `<`, `>`, `+` and the width become handlers registered by default, as
  `#include` is the built-in directive; a name not registered is an `UnknownMarker`, as now.
- **A marker handler works on the layout** — the user's pick of three stages. It gets the lines of
  the block with escapes and substitutions already read and opaque, and gives lines back; this is
  the stage the built-in markers work at. Rejected: the lexical stage, which could turn
  substitution off or change its delimiters (§13 item 4) but would expose the lexer, the common
  case being settled by `'''…'''` anyway; the value stage, transforming the finished string, which
  would run only after substitution (§8) and give a value a meaning, the job of tags and decoders at
  the higher level (session 6).
- **`withMarkers` and `withDirectives` replace the built-in set**, not add to it: the user's call. A
  loader that wants `<` or `#include` alongside its own handlers registers them again, so the
  built-in handlers have to be public values.
  **Superseded in session 12** for markers and **in session 13** for directives: both are added to
  the built-in ones, and nothing is replaced.

- **Markers are written as directives are called** (§5): a name — a run of symbols or a name by
  the key rule — and named arguments in parentheses, `name = literal`, markers separated by
  whitespace. The user's pick of three: a bare list with a number glued to a name (`"""2 +`)
  leaves no room for an argument that is not a number; `name=value` pairs would be a third syntax
  beside `key: value` and `arg = literal`. One call syntax for both extension points. With it,
  agreed with the user: symbols and letters do not mix in a name, so `<+` is one unknown marker,
  not two; arguments are named only, as a directive's (superseded below); the width is `width(n = N)`, any positive integer
  rather than one digit, and `"""2` and `"""+2` are gone (`"""width(n = 2) +`); markers apply left
  to right, so `"""+ <` and `"""< +` differ, Java's rule first when none sets the indent, and a
  second one setting it is an error. Any error in the markers reads the block as with no marker,
  as an unknown marker did in session 9; whitespace around them is reported and the markers kept.
  `/` stays out of the symbols for a comment after the markers. Implemented in 2c, the built-in
  set hard-coded until step 10.
- **A marker the user gave as an example: `replace(str1, str2)`**, replacing text in the lines of a
  block — at the layout stage, so in the written text only, escapes and substitutions being opaque
  there. Not to be implemented now. Written as the user wrote it, it takes positional arguments,
  which the entry below allows.
- **Positional arguments are allowed**, for markers and directives alike (§5, §6), the call syntax
  being one: the user's call, raised by `replace(str1, str2)`, which reads better than
  `replace(from = str1, to = str2)`. Scala's rules: positional arguments go to the parameters in
  the order the handler declares them, and come before the named ones; `width(2)` is
  `width(n = 2)`. New errors: `ExtraArgument`, a positional argument past the last parameter, and
  `PositionalAfterNamed`; an argument given by position and again by name is a
  `DuplicateArgument`. Supersedes "named only" above, the same session. A handler's parameter order
  becomes part of its public contract, which the API of step 10 has to carry.

- **Bidirectional formatting and invisible characters are errors anywhere, as control characters
  are, and `\uXXXX` still writes them** (§3): the user's call, on the question left open by the
  entry on control characters. The set — U+202A–U+202E, U+2066–U+2069, U+200B, U+2060–U+2064 and
  U+FEFF past the start — was drawn on the proposal: the explicit bidirectional formatting of
  Unicode's bidi algorithm, the characters CVE-2021-42574 ("Trojan Source") is about and Rust lints
  against, and the zero-width characters with no use in text. U+FEFF past the start moves from
  `ForeignWhitespace`, an error outside quotes only, to the new `InvisibleCharacter`. Not taken:
  the whole of Unicode's Cf category, which would forbid the joiners U+200C and U+200D that Persian,
  the Indic scripts and emoji sequences need, the marks of direction U+200E and U+200F that
  right-to-left text uses, the soft hyphen, and the tag characters of flag emoji.

Nothing is left open before #134 (step 2c) merges.

Settled for step 2d, the rename, later in session 10:

- **The loader object is `Psi`.** The user's call. Rejected: `PSI`, which follows `HOCON` and
  `YAML` but makes an acronym of a letter; `Ψ` itself, legal in Scala but hard to type at a call
  site.
- **On a case-insensitive file system `.Ψ` and `.ψ` are one extension**, and the spec says so: on
  Windows and macOS by default the two files cannot sit side by side, a search for `.Ψ` finds a
  `.ψ`, and the order between them holds only where case matters, as on Linux. Likewise a `.PSI`
  is found as `.psi` there. Agreed with the user; nothing in the format works around it.

### Session 11 — 2026-11-08

- **Indentation runs to the first token of a line, comments included, and a line is what newline
  tokens delimit** (§3). The user's pick of two, on a review that found `/*c*/<TAB>x` accepted while
  `<TAB>x` was an error. The lexer looked for a tab only among the leading spaces, and asked for the
  tab and the token to share a physical line, so `<TAB>/* c⏎*/ x` passed too, while a token after a
  comment spanning lines was already taken as continuing the line before it. One reading now
  throughout: a comment is whitespace, a newline inside one is no newline, and the first tab
  skipped before the first token of a line is reported if a token follows. Rejected: physical
  lines, which would make `x` in `a /* c⏎*/ x` start a line, against the rule that a newline inside
  a comment is none.

- **A directive handler takes its arguments as a `Node` and gives back a fragment, not a `Node`**
  (§6). The user's idea was a function from `Node` to `Node`; the input half is taken as proposed,
  the arguments as a `Node.IMap` keyed by parameter name, positional ones laid out by declared order
  as markers' are, every value a string — so `true` and `"true"` arrive the same and parsing them
  is the handler's job. The output half cannot be a `Node`: directives expand in phase 2 (§8), and
  what `#include` returns must keep its `${…}` unresolved until phase 4, which a `cfg` scalar,
  always a finished string, cannot hold. So a handler returns an opaque fragment of Psi's own tree,
  made either by parsing a source through its context or from a `Node`, which then holds no
  substitution and whose ids are dropped. Agreed with the user. Rejected: a `Node` out — it would
  take a substitution node into the `cfg` protocol that every loader and consumer would see, or
  directives expanded after substitution, so that an included file could not take part in it, or
  substitutions banned from what a directive returns, which rules out `#include` itself; and a
  `Node` in that is the value the directive applies to, which is the value stage rejected for
  markers in session 10.

### Session 12 — 2026-11-09

Spec gaps of plan step 3, the parser of the core syntax, settled with the user before coding it.

- **A value starts on the line of its `:` or `:=`, and the value of a tag on the tag's line** (§4):
  `a:⏎5` and `a: @t⏎{ … }` are errors in v1. The lexer allowed `:` at the end of a line, and nothing
  said whether the value could follow on the next one. Scala 3 allows it — after `=` at the end of a
  line a deeper-indented line opens a region holding one expression, which means the same as the
  expression written with or without braces — and the same reading would work for Psi: after `key:`
  a region holding one value, which is a map when it holds fields. But v1 promises that leading
  whitespace means nothing (§13), so `a:⏎5` would have to be legal at any indentation, and under
  the indentation syntax the same text at the key's column is an empty region. The user's pick of
  three: forbid it now, which a later version can lift without breaking a v1 file. Rejected:
  allowing it only on a deeper-indented line, Scala's rule, consistent but taking a decision that
  belongs to the parked indentation question (§13) and giving indentation a say in v1's validity;
  allowing it at any indentation, which breaks the promise of §13.
- **`key @t { … }` is an error with a hint, `key: @t { … }`** (§4). The block form is sugar with no
  place for a tag; a second spelling of a tagged block buys nothing.
- **Every syntax error says how to fix it, where there is a fix** (§4). The user's general rule,
  restated here; plan step 12 tests the texts.
- **Dotted keys have no whitespace or comment around their dots** (§4): `a . b` and `a. b` are
  errors, `Id.path` writing none.
- **A run of newlines with at most one `,` is one separator, wherever the `,` stands** (§3), so a
  leading comma, `a: 1⏎, b: 2`, separates as a trailing one does; an empty element is two `,` with no
  value between them. Rejected: making the leading comma an error, which would forbid a common style
  of lists for no gain.
- **Newlines after `[` or before `]` are no element** (§3), as after `{` and before `}`.
- **Until step 4, `${…}` and a directive are reported as not supported yet** by the parser (plan step
  3), as `"""` was by the lexer until step 2c.

Settled with the user after step 3 was coded (#150):

- **In a sequence a second word needs a separator** (§3): `[foo bar]` is a missing `,`, while
  `a: foo bar` in a block is a value to quote. Two elements are the likelier intent in a sequence;
  in a block a second word that does not start a field can only be part of the value.
- **Of two doc comments in a row the first is the error** (§3): it stands before a doc comment, not
  before a field, an element or a directive — what the rule already said, now spelled out.

Settled for plan step 4, the parser of substitutions and directives, later in session 12:

- **`#name` alone is a call with no arguments** (§4, §6). The user's call, against the proposal to
  require `#name()`: markers already drop empty parentheses (§5), and a pasted YAML or HOCON
  comment still fails loudly — `# text` has no name, and `#text` is an unknown directive.
- **The `(` touches the directive's name** (§6), as a marker's does; `#name (…)` and a `(` on the
  next line are errors with a hint.
- **Arguments are separated by a block's rules** (§3, §6), across lines included.
- **A parameter name may be written in backticks** (§6), the rule for every other name; markers
  took bare names only.
- **Triple-quoted strings are no argument literal in v1** (§6). Lifting it later breaks no file.
- **Integer arguments keep the markers' syntax for now** (§6): an optional `-`, no leading zeros,
  `-0` left as it is.
- **A duplicate argument is an error** (§6), as for markers: by name twice, and positional after
  named, in the parser; by position and by name where the parameters are known, in step 10.
- **Tags before a value-position directive are added to the produced node's** (§6), the union of
  a graft (§9).

- **A named argument is `name: literal`, not `name = literal`** (§4, §5, §6), for directives and
  markers alike: `#include(file: "x")`, `width(n: 2)`. The user's call, raised by the hint planned
  for `#x(a: 1)`: since session 11 a handler gets its arguments as a `Node.IMap`, so they are a map
  and are written as one, and Psi keeps one way to pair a name with a value. The `:` follows the
  rules of a field's (§3), whitespace after it; `=` is an error with a hint to write `:`.
  Supersedes session 2's "directive arguments keep `name = literal`, distinct from fields", whose
  reason — a call, as in Scala, not a block — the map of session 11 took away, and the `=` of
  session 10's marker syntax. Noted against it: a positional argument then looks like a field with
  no key, which a block does not allow; `#include("x")` and `width(2)` still read well. Not taken
  now: values other than literals, which `:` makes natural to add later, substitutions excepted.

- **The built-in markers `<`, `>`, `width` and `+` are reserved** (§5): always present, never
  replaced or removed, and `withMarkers` adds to them; registering one of their names is an error
  when the loader is built. The user's call: what a file's `"""<` means cannot depend on the loader
  reading it, and the layout rules — one marker that sets the indent, Java's rule first when none
  does — rely on knowing which markers set it. All four, `+` included, being layout the spec
  defines. Supersedes, for markers, session 10's "`withMarkers` and `withDirectives` replace the
  built-in set". Directives keep that rule: a loader for untrusted input has reason to leave out
  `#include`. **Superseded for directives in session 13**: `#include` is reserved too, and is left
  out by disabling it.

### Session 13 — 2026-11-11

- **A directive or marker name is registered once** (§5, §6): a second registration of a name is
  an error when the loader is built, for markers and directives alike, whether the two come in one
  call or in several. The user's call, for safety: a handler that silently shadows another, a
  sandboxed `#include` replaced by one that is not, is found by nobody.
- **`#include` is reserved, as the built-in markers are** (§6): `withDirectives` adds to it, and
  registering `include` is the second registration above. What `#include(file: "x")` means then
  does not depend on the loader reading the file.
- **`disableDirective(name)` turns a directive off for good** (§6, §11): a call of it is a
  `DisabledDirective`, not an `UnknownDirective`; registering a disabled name, before or after
  disabling it, is an error when the loader is built, so a handler cannot bring it back. A name
  with no handler can be disabled too. The user's call; it replaces session 10's way of leaving
  `#include` out, a `withDirectives` that replaced the built-in set. Both restrictions are for now:
  lifting either breaks no v1 file.

### Session 14 — 2026-11-11

Spec gaps of plan step 5, error recovery in the parser, settled with the user before coding it
(§11). §11 named one synchronisation point, a field's; the four questions were where the others
are, and what the tree holds where an item was skipped.

- **A sequence and a directive's arguments recover as a block does**: a broken element or argument
  is skipped to the next separator at its depth or to its closing bracket, and the rest are read.
  Rejected: dropping the whole sequence at its first broken element, which hides the errors in the
  others.
- **A directive call with an error in it is left out whole**, after every error in it is reported:
  a handler run on the arguments that survived would report a missing one that is not missing.
  The lexer's errors count, `#x(1.5)` and `#` alone included.
- **A closing bracket that closes another than the innermost open one ends the source**,
  as unbalanced brackets at the end of input already did. Proposed first: skip a bracket that no
  open one of its kind waits for, and go on. Implementing it showed that inside a container this
  makes a cascade — after `a: [1}` the next field is read as elements of the sequence — so only a
  bracket at the top level with nothing open is skipped. A bracket closing one further out, as in
  `x { a: [1, 2 } b: 3 }`, is reported as the inner one unclosed, as proposed: guessing where it was
  meant to close would make errors of its own after a wrong guess.
- **A skipped item leaves a hole, not a node** (§11). An error node would serve an IDE some day;
  adding it then breaks no file.
- **What the lexer finds in skipped text is forgotten, a fatal error excepted.** Not raised with
  the user: decided while implementing, from §11's rule against invented errors — the parser skips
  in a mode it guesses, and an error of that guess is no error of the source. Skipping switches
  modes as the parser does: in a block a key at the start of an item and a value after `:`, `:=`
  or `=`, a value in `[…]`, an argument in `(…)`; the broken item itself goes on in the mode the
  parser read last. Reading a block in value mode alone, as the first version did, takes `b{c:`
  for one word and ends the block at the wrong `}` (found in review of #154).

### Session 15 — 2026-11-11

Spec gaps of plan step 6, merging, settled with the user before coding it (§7, §10).

- **A merged map carries every place it was defined, the latest first**, in a new
  `MergedLocation(at, earlier)`; a map defined once keeps its `SourceLocation`, and `:=` starts the
  list anew. Rejected: the first site, which points at `reference.psi` when the application file
  is what the reader edits; the last alone, as `impl/yaml` gives, which hides the other sites. The
  order was the user's question: latest first, because `description` leads with where the reader
  goes first (§10), the head then agrees with `impl/yaml`'s one site, and a merge adds a site at the
  head. Definition order matched reading order only.
- **A map made by a dotted key stands at its key segment**: `a.b.c: 1` puts `a` at `a` and `b` at
  `b`, and a later `a { … }` adds its `{` to `a`'s sites.
- **Keys keep the order they first appeared in**, as in `impl/yaml`; a key replaced, by `:=` too,
  keeps its place. Rejected: moving a replaced key last, as removing it and adding it again would.
- **`null` merges as a scalar does**: it replaces a map with `:`, and a map replaces it. It follows
  from last-wins; §7 named scalars and sequences only.
- **Directives are expanded before merging**, as §8 orders; one reaching the merge is a bug of the
  loader. Not raised with the user: plan step 7 said a directive "reaching this phase", the wrap,
  is reported as not supported yet; it is reported before merging instead, in step 7, which then
  needs no place in the merged tree for a directive in statement position.

### Session 16 — 2026-11-11

Spec gaps of plan step 7, the node views and the loader, settled with the user before coding it.

- **The root of a load given no source is at `NoSourceLocation`**, `no source` (§10): the empty map
  was written nowhere, and §10 gives what is no file a location of its own instead of a fake file
  position. Rejected: `SourceLocation("", 1, 1)`, that fake position.
- **A source can be loaded from a string**, `Psi.parse(name, text)`, besides `Psi(urls*)`; `name` is
  the `<source>` of its locations (§10). It costs nothing and serves tests, the docs' mdoc snippets
  and configs built in code. What a relative `#include(file: …)` resolves against in such a source
  is for plan step 11, with `Path` and `File` inputs. Rejected: URLs only, as `impl/yaml` and
  `impl/hocon` have.
- **Until directives and substitutions land, each is a `NotSupportedYet`**, a temporary error gone
  before the release (plan step 14): a directive with the syntax errors, before merging (session
  15); a substitution, alone or in a concatenation, with the merge errors, as phase 4's would be.
- Taken as they stood, not raised as questions: the extension of a URL passed to the loader is not
  checked, as in `impl/yaml`; errors come in the order of the sources, each source's by line and column
  (the first batch in the order found until session 47), since merging and resolving go by
  key and would otherwise put a later source's error first (found in review of #157); an
  unreadable source does not keep the others' errors from being reported.

### Session 17 — 2026-11-11

Spec gaps of plan step 8, the renderer, settled with the user before coding it. Correctness does
not depend on them — a rendered tree parses and merges back to itself, its locations aside, which a
property test checks — only how the output reads does.

- **A field per line**, nested maps indented by two spaces, LF, a newline after the last field; for
  documents and `toString` alike. A one-line form, for error messages if they need one, is plan
  step 12's to decide. Rejected for now: one line, and both behind a switch.
- **Nested maps in the block form**, `key { … }`, `key {}` when empty; `key: @t { … }` with tags,
  which the block form has no place for (session 12). A chain of maps stays nested, never written
  as a dotted key. Rejected: `key: { … }` always, uniform but less idiomatic.
- **A scalar is quoted only when it has to be**: bare when the lexer reads it back alone as the same
  unquoted scalar, with no error, and it is not `null`; in `"…"` otherwise, with what may not stand
  raw escaped (§3) and a literal `${` as `\${`. Text over several lines is written with `\n`, not as
  `"""`, whose markers and indent buy only looks. A concatenation is always written in `"…"`.
  Rejected: quoting every scalar, simpler and harder to read.
- **Tags in alphabetical order**, the set having none; tags and keys written as `Id.path` writes a
  key, bare or in backticks.
- **`toString`** writes the root as a document, any other node as a value with its tags.
- **No public renderer yet.** `Psi.render` for a node of any backend would make a converter from
  HOCON or YAML almost for free, but it is API to keep from the first release, and its right shape
  shows only with use: after step 14, or with it. Rejected for step 8: making it public now.
- Not raised with the user, decided while implementing: a sequence stands on one line, `[a, b]`,
  unless it holds a map or a sequence, and then takes a line per element.

### Session 18 — 2026-11-12

Spec gaps of plan step 9, substitutions, settled with the user before coding it (§9).

- **`${?x}` as an element of a sequence drops the element** when it does not resolve, as it drops a
  field. Rejected: an error, and a `null` in its place.
- **`${?x}` as a part of a concatenation reads as the empty string.** Rejected: an error, and
  dropping the whole scalar.
- **A grafted node's id is its new position**, confirmed; the graft is made in the merged tree and
  the views give it its ids while wrapping.
- **System properties override the sources** — superseded in session 25 by `#prop` and `#env` —
  only the values the sources define (§8, §9): the
  user's call — they exist to change at launch what the file says. **The environment is not read at
  all**, and a `${…}` is looked up in the overridden tree only: the user's call, after rejecting each
  way of naming a variable by a path. The user's reason besides: the environment often holds
  secrets, and a config able to read any variable could hand one out — into a value, a rendered
  tree or an error message. Supersedes, within this session: an environment not split,
  reached by a one-key path (proposed by me, confirmed, then rejected); a variable named from the
  path, `db.url` → `DB_URL` (proposed by me, taken, then rejected); system properties, split at the
  dots into a tree, and the environment as places a `${…}` falls back to, after the tree, as in
  HOCON. Rejected as well: overriding from every property, flooding the root with `java.*` as
  HOCON's `ConfigFactory.load` does.
- Mine, not raised: only a value that is not a container is overridden, at a path through maps only
  — a string cannot stand for a map or a sequence, and an index has no name as a property; the tags
  written in the source are kept.
- **Meta-fields (`${path^meta}`, §13 item 6) stay out of step 9**: they are after v1.
- Not raised with the user, decided while implementing: a cycle is reported once, at the reference
  that reaches a node still being resolved, naming the path that reference was written with; an
  optional part of a concatenation that reads as empty has no entry in its `ConcatenationLocation`,
  and a concatenation left with none is located at its own site alone; `null` in a concatenation is
  a non-scalar like a map or a sequence; a sequence is looked into by the position its elements end
  up at, so only the optional substitutions before the index are resolved to find it.

### Session 19 — 2026-11-12

Spec gaps of plan step 10, the directive and marker framework, settled with the user before
coding it (§6, §10, §13 item 5). The step is split: 10a the directives, 10b the markers as handlers,
whose API is settled when 10b starts. All proposed by me and taken by the user, the last after a
question of its own.

- **A builder**, `Psi.builder…build`, whose `build` gives every error of the configuration at once
  as a value rather than throwing, as the rest of the module does. Rejected: throwing on the first.
- **The launch overrides of §9 are the builder's to set**: `sys.props` at every load by default,
  a map given instead, an empty one turning them off, for input that is not trusted as
  `disableDirective("include")` is for.
- **A parameter is declared required or not**, so the framework reports a missing one, as it does
  for markers, before the handler runs.
- **A handler gives back a message, nothing, or a fragment.** The message becomes the framework's
  own error at the call, so the module's error type stays closed. Nothing drops a value-position
  field or element, as `${?…}` does, and adds nothing in statement position: an optional include
  of a missing file.
- **A fragment has no surface**: made by the context's `parse`, or from a `Node`. The context gives
  the call's location, the including source's name and URL, and `parse`; a source that cannot be
  read is handed back to the handler, any other error in it is reported with every source's.
- **Cycles** (§13 item 5, closed): a source's key is its normalized URI, a file's real path, a
  text source's name; the error at the call closing the cycle names the chain; a stack 64 deep is
  an error, the limit fixed in v1; a diamond is parsed again each time, no cache.
- **A fragment carries its errors**, reported where it is used, each once per load — after Codex's
  review of #161, which found a fragment kept by a handler and given back in a later load losing
  them, since they stayed with the load that made it. Rejected: tying a fragment to its load and
  checking that, which forbids a handler's cache rather than making it work.
- **Nodes of a fragment built from a `Node` keep their location as an origin behind the call**,
  `DirectiveLocation(at, directive, origin)`, as a reference does (§10) — the user's pick, with
  importing YAML (§13 item 8) in mind. Rejected: the call's location alone, simpler but losing the
  line in the imported file. `MergedLocation` takes any location for it, since a block a
  directive built merges as one written does.

Plan step 10b, the markers as handlers, settled with the user before coding it (§5).

- **A loader's markers take the block's finished string and give a string**, in a pipeline left to
  right — the user's call, over my proposal of lines of pieces at the layout stage (written text,
  escapes, opaque substitutions), and supersedes session 10's "a handler maps the lines of a block
  to lines". The first gets the value after the layout, the escapes and the substitutions: the
  user's call, the markers running after phase 5 rather than being refused on a block with a
  `${…}`, or seeing it as text. The built-in markers stay at the layout stage, and one of them
  after a loader's marker is an error, read as with no marker.
- **A failure is an error of the handler's own type**, a `MarkerError`, which the framework's error
  carries whole — the user's call, over a message as a string; the directives' `DirectiveError`
  follows it, replacing step 10a's string, so the two APIs stay alike.
- Mine, taken by the user: a handler declares parameters as a directive's, its argument errors
  are a directive's; a failure is reported at the marker, the block then standing for
  its value as with none of the loader's markers. A marker name is checked when the loader is
  built — a run of symbols or a name by the key rule, as the syntax reads one — and so is one
  registered twice, a built-in included. Markers and directives have names of their own: a marker
  `include` is no `#include`. The built-in markers stay internal, as `#include` does.
- Mine, not raised: a value overridden at launch replaces the block and its markers with it; a
  marker's failure fails no node that depends on the block, the block having a value without it.

### Session 20 — 2026-11-12

Spec gaps of plan step 11, `#include`, settled with the user before coding it (§6, §11). All
proposed by me and taken by the user but one.

- **A relative `file` in a source given as text resolves against the working directory** — the
  user's call, over my proposal of an error, there being no URL to resolve it against. A narrow
  exception to "never the working directory": a source read from a URL resolves against its URL,
  and so does every source a text source includes, so only the first step depends on where the
  application runs.
- **A `file` or `resource` with no extension is looked for as `.Ψ`, `.ψ`, `.psi`, the first found
  read**: one format under three names, unlike HOCON's three formats merged. A `url` is read as
  written.
- **`resource` reads through the thread's context class loader**, or Psi's own, as HOCON does; no
  builder option until one is needed.
- **`optional` tolerates "not found" only**, as plan step 11 proposed.
- **`#include`'s failures are `DirectiveError`s of its own**, public, inside `DirectiveFailed`.
- **`url` takes any scheme**: a loader for input it does not trust disables `#include` whole (§6).
- **Errors located in included sources sort right after the including source's** in the second
  batch, in the order the sources were parsed; before, they sorted after every source the loader
  was given.
- **`optional` asks whether a target is there before reading it** — after Codex's review of #163:
  Java throws one `FileNotFoundException` for a missing file and for one the permissions deny, so an
  optional include skipped an unreadable file, and the extension search went on past one. A file is
  there when the file system says so, a jar entry when its jar does; only for any other URL does a
  failure to read mean "not found", a page not found.
- **Two included sources named alike sort as one**, found by the same review: §13 item 9, unsolved.


### Session 21 — 2026-11-13

Spec gaps of plan step 12, error messages, settled with the user before coding it.

- **An included source is named by the full URL it resolves to** (§10), the user's proposal; this
  reverses session 4's "the argument as written". Two files included as `common.psi` from
  different directories now have different names, so a reader can tell their errors apart and the
  second batch (§11) puts each after its own includer: §13 item 9, closed. Session 4's objections
  weigh less than the ambiguity: the URL is long, but it is what a reader needs to open the file;
  the argument as written is still shown at the `#include` call. Shown is the URL as resolved, not
  the real path a cycle is keyed by, so a symbolic link stays as the reader wrote it. Rejected: the
  include chain beside the written name (long, and still ambiguous for a diamond's two parses); a
  source identity kept apart from the name shown (fixes the order, not what the reader sees).
- **Messages and the report** (§11), proposed by me and taken by the user: what was found is named,
  carried as a field where an error did not carry it; the report groups by source under a count; no
  source excerpt in v1, there being no text kept for a fragment from an earlier load; an error that
  ends its source says so; a handler's error is shown under its directive's or marker's name;
  messages are no contract, types and fields are.
- **A message is a `def` of each `PsiError`, computed from its fields** (§11): the user's condition,
  that the text is not stored but made by each error. `CfgError` stays as it is.
- **A hint is a field of its own, `hint: Option[String]`** (§11), on `PsiError`, `DirectiveError`
  and `MarkerError` alike; proposed by me and taken by the user. Rejected: the hint as part of the
  message, which a tool could not show apart.
- **A source a directive reads from a URL is named by that URL, whatever the directive**: the
  context's `parse(url)` takes no name, so no handler can name a source otherwise. Follows from the
  rule for `#include`; a source given as text keeps the name its handler gives it.

### Session 22 — 2026-11-13

Spec gaps of plan step 13, hardening, settled with the user before coding it; all proposed by me
and taken by the user.

- **Depth limited to 256, nesting and chains of substitutions** (§11). Measured first: with the
  default 1 MB stack, nesting overflowed past 850 levels of `{ … }`, 3 000 of `[ … ]` or of a dotted
  key, and chains past 2 000 links; and a `StackOverflowError` in a class's initialisation made every
  later load in the JVM fail with `NoClassDefFoundError`. Rejected: phases without recursion, a
  rewrite of the whole module for depths no config has; catching `StackOverflowError`, which cannot
  undo a class left broken. 256 over Jackson's 1 000 and SnakeYAML's 50: a margin of three on the
  default stack, and a config has no use for more.
- **Resolution is limited by its depth, levels and substitutions together, not by the links of a
  chain** (§11), found by me while reading `Resolve` and taken by the user: each link resolves what
  it finds whole, so 128 links each 250 levels deep passed a limit on links and on grafted depth
  alike and still nested 32 000 calls. A config's resolution is a few dozen steps deep.
- **Past the nesting limit the source ends; past the chain limit the reference fails, once** (§11).
- **The limit is on the tree as loaded, not as written** (§11), found by me while starting the code
  and taken by the user: an include inside a block lands at the depth of its call, 64 sources deep
  at most, and a substitution grafts a subtree at the depth of its reference, chains multiplying
  it, so a limit on each source's text alone bounds neither. Each place crossing it reports one
  `DepthExceeded`: the source's text ends the source, a fragment placed fails its call, a value
  grafted fails its reference.
- **The limit is the builder's, `withDepthLimit(n)`, 256 by default**: one setting for both, both
  running on the same stack; `n < 1` a `PsiBuildError`. Asked by the user; my proposal had it fixed,
  as 64 sources deep is, which stays so.
- **Realistic configs**: `impl/hocon`'s test resources, nine files and 47 lines that exercise HOCON
  rather than look like a config, ported as their Psi equivalents, and two or three realistic
  configs written for the module. Rejected: a third party's `reference.conf`, for its licence.
- **Large files: a test that one loads, with no assertion on time**, which would make it flaky.
- **Compatibility while 0.x** (§12): errors stay case classes, their fields and the set of them may
  change; traits users implement grow only by members with an implementation; MiMa with the first
  release.

### Session 23 — 2026-11-13

Spec gaps of plan step 14, docs and release, settled with the user; proposed by me and taken.

- **Two pages on the docs site, by reader**: `Psi`, the user's guide, the format alone, with no
  Scala; and `Psi: API`, the programmer's guide, loading, errors as types, the builder, and
  directives and markers of one's own. The user's split, over mine of format-and-loading against
  extending: whoever only writes configs has no use for the API. Every example is run by mdoc, the
  guide's shown as Psi through `mdoc:passthrough`. Rejected: one long page; this document, design
  notes with their log, as the guide.
- **MiMa with 1.0, not with the first release** (§12), reversing session 22: while 0.x promises
  no compatibility, the check would fail on every break the policy allows. Rejected: MiMa now,
  reporting without failing.
- **The release is v0.1.0**, the user's call: Psi is the first format of the project's own. The
  user tags it.

### Session 24 — 2026-11-14

From a review of the module: two fixes the user asked for, and two of its findings settled with
the user; the last, the growth of a tree by substitutions, is still to be discussed.

- **Reading a URL times out** (§6): 10 seconds to connect, 30 for each wait for the next bytes,
  fixed: the user's call to add them, the values mine, no builder setting yet. Not done: a limit
  on the whole read, and on the size of a source.
- Not a change to the format: a column is counted from the surrogate pairs of the source, found
  once, and no longer from its line's code points for every token, which took time quadratic in
  the length of a line holding any character beyond Latin-1 — 9 seconds for a line of 400 KB.
- **A system property names its path as `Id.path` writes it** (§9) — superseded in session 25,
  system properties no longer overriding anything — a key that is not bare in
  backticks: the user's call, on a finding of the module's review that `` `a.b`: 1 `` and
  `a { b: 2 }` were both overridden by `-Da.b=…`, and a key with a dot could not be overridden on
  its own. Rejected: keys joined by dots as they are, which was the rule.
- **Any key the sources define may be overridden** — superseded in session 25 — confirmed by the
  user on the same review: the
  properties of the JVM itself, `user.name` and the like, overriding keys of the same path is a
  consequence accepted, not a bug.

### Session 25 — 2026-11-15

- **A substitution already resolved counts as deep as resolving it went** (§11), the user's choice
  of the two I put: a node resolved once was used again as free, so a chain written in order, each
  link finding the one before resolved, loaded at any length — 100 000 links, its location nested
  as deep, and `hashCode` and `toString` of it overflowing the stack — where the same chain in
  reverse failed at link 257. Now each resolved substitution keeps how many steps deep resolving it
  went, and a use of it fails as resolving it again there would. A chain goes 256 links at the
  default limit in either order, and no location nests deeper than the limit. Rejected: resolution
  with a stack of its own, so that no chain has a limit, which the user had leaned towards — it
  rewrites `Resolve` and needs `equals`, `hashCode` and `toString` of locations without recursion,
  for chains no config has (session 22).
- **What resolution adds is limited: 1 000 000 nodes grafts copy, 10 000 000 characters
  concatenations build** (§11), the user's choice of the three I put, the defaults and the one
  builder method, `withSizeLimit(nodes, characters)`, as I proposed them. Measured first: ten
  grafts of a sequence of ten grafts, six levels, 484 bytes, ran out of a 1 GB heap in 5 s, and
  five levels took 145 MB; a scalar concatenated with itself, 25 links, 485 bytes, ran out of it
  too. Counted before it is built, so nothing past the limit is allocated, and only what
  resolution adds: a large source is the user's own input. Rejected: subtrees shared rather than
  copied, which leaves a concatenation and the traversal of the tree as large, for a rewrite of
  `Resolve`, the views and the locations; a limit on the substitutions grafting containers, as
  SnakeYAML's `maxAliasesForCollections`, which bounds size only roughly and fails a config
  grafting a common block a hundred times.
- **Reading the sources of a load is limited: 10 000 000 bytes and 60 seconds** (§6, §11), the
  user's choices on my proposal: a limit on the load, not on each source, the defaults, one
  builder method, `withReadLimit(bytes, time)`, and the first read past reported alone. Measured
  first: an include read again wherever it is called, seven files of 300 bytes, each including the
  one before ten times, ran out of a 1 GB heap in 31 s, which a limit on each source does not
  bound, nor a cache of what was parsed, the fragment being placed at every call all the same; and
  a read timeout set on a connection already made is not applied, so the time may be outrun by one
  wait. The error is held by the load, not by the fragment of the read, which a directive of the
  program's own may drop.
- **`impl/yaml` limits a file to 256 levels; `impl/hocon` is for trusted input** (§13 item 10),
  the user's choice on my proposal, the limit fixed, with no setting until one is needed. In YAML
  the parser and the scanner keep stacks of their own and only the composer recurses, so a parser
  that counts the starts and ends of mappings and sequences fails past the limit before the
  composer follows; and `validated`, walking the tree as composed, keeps each node's height, since
  an anchor nested deep and used deep makes the tree deeper than its text, 50 aliases to
  collections, snakeyaml-engine's own limit, reaching 50 times the limit. Typesafe-config offers no
  place to stand: its parser, its objects and its resolution all recurse, and its tokenizer is
  internal. Rejected: a lexer of our own counting brackets and dotted keys before it parses, every
  include intercepted, which still cannot measure a chain of substitutions but by their number,
  and that fails the substitutions of an ordinary `reference.conf`; parsing on a thread with a
  large stack, which takes stack in proportion to the input, gigabytes for 10 MB. YAML read
  through `impl/hocon` goes through `typesafe-config-yaml`, which composes alike; its guard
  belongs in that library.
- **Nothing set at launch reaches the sources on its own; `#prop(name)` and `#env(name)` read it
  where they stand** (§6, §8, §9), the user's idea, on the question of what the system properties
  override once a spread, under discussion, brings keys in from elsewhere: "either they override
  everything or nothing". Everything would have meant overriding every grafted node at its new
  position, inside the resolution; the user chose nothing, and an explicit read instead. The
  phase of overrides is gone, and with it the clash of a JVM property, `user.name`, with a key of
  the same path (session 24), the naming of a property by `Id.path` (session 24), and §13 item 7,
  `#define`. The environment is read after all, but only where a config says so: the reason
  session 18 kept it out, secrets a config could hand out, stands, and a loader for input it does
  not trust turns `#env` off. Settled with the user: `#prop`, my proposal over the user's `#sys`,
  "system" reading as the operating system's as well; a map of the properties under a name no
  property has, the user's addition, the property itself winning over those under it, and one
  both a value and a prefix under it an error; `#env` a scalar only; `optional: true` and
  `default: …`, not both; a dotted name quoted, as every argument is, for now. Breaks every config
  that relied on `-D` to override a key: before 1.0, as the user put it, compatibility is not
  kept.
- **Outside quotes a `$` always opens a substitution, and `$path` is `${path}` with no braces**
  (§3, §9), the user's proposal, with `${…}` kept: a `$` that opens none outside quotes is an
  error, read as text. Inside quotes nothing changes, the user's call when I proposed `$path`
  there too, with `\$` for a literal one: only `${…}` substitutes, and `"$5"` stays text. The path
  with no braces is greedy, the user's choice: it takes every key, `.key` and `[index]` that
  follows, so that `$host-name` and `$name.txt` are paths, and braces end one where it would go
  on. A `$path` in a directive's arguments is reported as `${path}` is, and the hint of that error
  says to quote the text. Breaks a value outside quotes holding a `$`, `price: 5$`, now an error.
- **Spreads: the contents of a node where a node would stand** (§9), the user's idea: the fields of
  a map among a block's, as if written there, and the elements of a sequence among a sequence's.
  Settled with the user, point by point: the merge is deep, as `:`'s; a `*` after the path marks a
  spread, optional among a block's fields, where nothing else may stand, and required among a
  sequence's elements, where `$a` grafts; a spread at the root is an error, every path going
  through it, my proposal over reading the root as written up to the spread, which would have
  made such a reference alone see a tree half built. Mine, in the code: a map keeps what is written
  from its first spread on as steps, merged once each spread is resolved, by `Merge`'s own rules,
  so that "as if written there" is the same code; the merge is memoized as a substitution is, its
  height counted (session 25, above), and a block's fields are resolved after it, so that one may
  refer to another. Covers the first jobs of §13 item 1, which stays parked.

### Session 26 — 2026-11-16

- **Spreads become injections, and the `*` is gone** (§6, §9, §13 item 1), the user's decisions:
  `$a`, `${a}`, `$?a` and `${?a}` are the only forms, and where one stands says what it does. Among
  the fields of a block nothing changes. Among the elements of a sequence a sequence found puts its
  elements there and anything else stands as one element, the user's pick, variant B, over
  requiring a sequence there; `[$a]` nests a sequence whole. The cost, told to the user: the shape
  of a sequence depends on what its injections find. A directive follows the same rule, the user's
  point that `$a` among fields does what a directive in statement position already did: among the
  elements of a sequence, a sequence it gives puts its elements, and `[#d(…)]` nests. A tag before
  an injection that finds a sequence, or a directive that gives one, is an error, the user's
  choice of the three I put, over adding it to each element or forbidding a tag there outright; it
  goes to the one element otherwise, as a graft's. "Spread" is renamed "injection" throughout, the
  code and its errors included. Mine, in the code: an index into a sequence resolves only the
  injections before the element it names, so that `a: [x, $a[0]]` is no cycle, as it was none
  before. Breaks `[x, $a, z]` nesting a sequence, and every `*`: before 1.0, compatibility is not
  kept.

### Session 27 — 2026-11-16

- **A description is cut off at 10 000 characters** (§10), the user's choice of the three I put,
  on a review finding: `a0: ""`, `a1: "${a0}${a0}"`, … `a16` loaded in 297 bytes, its values empty,
  and described in 2 425 181 characters, any error naming it as large. Rejected: describing a part
  of a concatenation by its site and path alone, which loses where the text came from; counting a
  description against the size limit, which fails a load for what only a message would hold. The
  hash of a composite location is cached, the hash of a case class walking every path to what it
  shares.
- Fixed with it, on the same review, the format unchanged: the injections of one block each report
  their own errors, the first that fails no longer hiding the rest (§11), though nothing is merged
  into the block past a failed one, a conflict with what it would have brought being no root cause; a map with injections of
  its own, merged with one an injection brings, takes its location (§10), as a map with none
  already did; `impl/yaml` merges a pair of mappings once, its result shared, where aliases
  made it copy a shared node once for every path to it; and its `toString` writes every tag
  written in the source, the user's choice to fix it there: snakeyaml-engine's serializer leaves
  out any tag its resolver would infer, `!!str` on `hello`, `!!seq` and `!!map` always, never
  asking whether it was written, so the text read back without the tags `tagOf` reported; the
  serializer now resolves by the core schema the loader reads with, so that `Null`, `0x10` or `~`,
  which the core schema infers, are not written with a tag either.

### Session 28 — 2026-11-17

- **Indentation, as in Scala 3** (§4, Indentation; §13 item 2 closed), the user's decisions: two
  ways to write a source, braces and significant indentation, mixed freely; compatibility with
  sources written so far is no concern before 1.0, so indentation counts everywhere, inside `{…}`
  too, and session 2's alternative, indentation only inside blocks it opened, is dropped with the
  question it answered. Not inside `[…]`: an indented sequence is written with `- `, as in YAML. No
  `end` markers for now. A block after `key:` may hold one value, as in YAML and Scala 3. Proposed
  by me after Scala 3 and confirmed by the user: any deeper indent opens a block, with no step
  fixed per file; no switch to turn indentation off, Psi having no warnings for one to fall back
  to; `- ` deeper than its key, YAML's marker in the key's column being an error; any value after
  `- `, `- - x` included, and a tagged map element written `- @t { … }` or `- @t` with a block
  below; `key:` with nothing deeper an error; the top level at column 1; `,` still a separator;
  `Render` writing indentation, braces only for what is empty.

### Session 29 — 2026-11-17

Fixed on a review, the format unchanged, nothing put to the user to decide:

- **`toString` of a location is cut off as its description is** (§10): the one a case class
  generates wrote `a0: ""`, `a1: "${a0}${a0}"`, … `a16` in 10 683 117 characters, and the next
  doubling would run a logger out of memory.
- **What follows a failed injection reports its own errors** (§11), fields as well as
  injections: `b { $missing, x := $other }` named `missing` alone. Fields between two injections
  are merged apart, a conflict with what the one between would have brought being no root cause.
- **Errors of resolution are reported once** (§6, §11), as those of the syntax already were: a
  source with `x: $missing` included in two blocks reported it twice, at the same position.
- **`#include(url: …)` reads a `file:` URL with a fragment**, as a source given so is read: asking
  whether the file is there passed the fragment to the path, and the include failed as an invalid
  target.
- **A read whose last wait went past the time fails** (§11): the time was looked at before each
  wait, never after the one that found the end, so a load of 605 ms succeeded under a limit of
  500.

### Session 30 — 2026-11-18

Fixed on a review, the format unchanged, nothing put to the user to decide but the last item:

- **Two locations are compared each pair under them once** (§10): the `equals` of a case class
  compared two built the same way apart once for every path to each pair, so that two loads of
  `a0: ""`, `a1: "${a0}${a0}"`, … `a100` never finished comparing.
- **A grafted node writes the path it was taken by with `Message.path`**, as every path from the
  input is written: `Id.path` recursed as deep as the node, doubling the stack `graft` uses. Since
  2027-01-01 `Id.path` does not recurse, and `Message.path` is gone.
- **A remote jar's copy that cannot be deleted is left behind**: the failure to delete it took
  the place of the read's outcome, a success or the error that ended it.
- **The last segment of a `file`, where an extension is looked for, is the file system's** (§6):
  it was cut at `/` alone, so that on Windows `C:\conf.d\db` read as having an extension and was not
  looked for as `.Ψ`, `.ψ` and `.psi`. It is now the file name `Path` gives, which knows the
  separators of the system the program runs on; a `resource` keeps `/`, the class path's on every
  system. The user's call, over writing `/` alone into the spec: what separates a path is the
  system's to say, read by `Path` or `URL`, not by the loader.

### Session 31 — 2026-11-18

- **The `*` comes back, marking an injection** (§9, §6, §4), the user's decision. I raised that the
  rule of the indented syntax, a block's first line saying what it is, read `a:⏎  $b` as
  `a { $b }` and `password:⏎  #env(name: X)` as a directive in statement position, against the
  rule of the same section that the next line is only one more place for a value. The name stays
  "injection", the forms are session 25's, `$a*`, `${a*}`, `$?a*` and `${?a*}`, and the rest are
  the user's choices of what I put, point by point: the `*` is required among fields too, `$a`
  alone among them an error, over session 25's `*` optional there; among elements `$a` grafts one
  element and `$a*` puts a sequence's, so that a sequence's shape no longer depends on what its
  substitutions find, the cost session 26 took knowingly; `$a*` finding anything but a sequence
  among elements, or anything but a map among fields, is an error, over session 26's one element,
  the `*` saying what was meant; no tags before an injection; a directive among elements injects
  with `#d(…)*` and stands as one element without it, while in statement position it puts a map's
  fields with no `*`, so that `#include(file: …)` is written as it was, the asymmetry told to the
  user and taken. In the indented syntax a block holding a field or an injection is a map, and one
  value alone, a substitution or a directive included, is the key's value: `a:⏎  $b` is `a: $b`.
  Breaks every injection written since session 26: before 1.0, compatibility is not kept.
  Implemented with indentation.
- **A line that starts with `}` may stand in any column** (§4, Indentation), my proposal, agreed:
  the width rule read literally checked it against the blocks it closes; Scala 3 does not.
- Fixed with it: a code fence in §4, Indentation, ran into the sentence after it.

### Session 32 — 2026-11-18

Two gaps of §4, Indentation, found implementing it and settled by the user as I proposed them:

- **`- $a*` puts the elements of a sequence**, as `[$a*]` does: a value means after `- ` what it
  means as an element, as after `key:` it means what it means on the line of the `:`. Rejected:
  reading it as a map element `{ $a* }`, as `a:⏎  $b*` is, which would make `- ` the one place a
  lone injection changes meaning. A map element that starts with an injection has a field after it
  or braces.
- **A `-` alone on its line takes its value in a block below**, deeper than the marker, as YAML's
  does and as `- @t` already did: the same case with no tags, as `key:` with a block below.

Indentation implemented (§4), with the `*` of session 31. Mine, in the code, the format unchanged:

- A block below a `:` goes deeper than the block its key stands in, or than the key's line when that
  goes deeper still: `a { b:⏎  c: 1 }` holds `b { c: 1 }`, the `{…}` having no width yet. Below a
  `- ` it goes deeper than the marker.
- A line holding only a doc comment takes no part in indentation, as a comment does not: the doc
  comment goes with the item after it, wherever that stands. A line that starts with a doc comment
  and goes on with its item starts where the doc comment does (session 33).
- Whether a line starts a field is read ahead: keys, then `:` or `:=` with whitespace after it, or
  `{`. `a:⏎  http://host` and `a:⏎  example.com` are values. A value that `Render` writes after a
  `- ` and that would read as a field, `x:` or `x{`, is quoted.
- A line indented deeper than its block, where nothing opens one, is `UnexpectedIndent`, and one less
  indented landing on no width `MisalignedIndent`, each skipped to its end; a line that misses
  reports every line after it, deeper ones as `UnexpectedIndent`, until one lands. A block holding
  elements and anything else is `MixedBlock`, a second value `SecondValue`, a value among fields
  `ValueAmongFields`, or `SubstitutionAmongFields` for a substitution with no `*`, and a tag before
  the first field `TagBeforeField`. A block opened by indentation that holds a map or a sequence
  counts against the depth limit as a bracket does (§11).
- `Render` writes indentation, and `toString` of a node other than the root writes a map as its
  fields and a sequence as its elements, at the top level, a block below its tags when it has any.

### Session 33 — 2026-11-18

Fixed on a review of session 32's code, the format unchanged, nothing put to the user to decide:

- **`- #d(…)*` loads**: a call injected after a `- ` was reported as tagged, tags or none.
- **A line that starts with a doc comment is placed by it** (§4): the item after the comment on its
  line skipped the check of its column, so `/** d */ b: 2` after an indented block stayed in it, and
  `   /** d */ b: 2` at the top level was taken.
- **A line of tags whose value is below counts as a level** (§11): a chain of such lines nested
  blocks that counted nothing, and 1 500 of them overflowed the stack.
- **A doc comment before an injection or a call that a block starts with is kept** once the block
  turns out to be a map, as in braces.
- One test of whether a field starts, the lexer's, where the parser had a second with other rules:
  `a: 1 x:y` is a second word of the value, as `x:y` is a value in a block.
- The hint of an injection out of place shows `${a}*` for a `*` that is text: quoting `$a*`, as it
  said, kept the `$a` as text too.
- `Render` writes an element that starts on the line of its `- ` once, where it copied it again at
  every level, and looks for a field in a scalar only when it holds a `:` or a `{`.

### Session 34 — 2026-11-19

- **The `*` is gone again: where a substitution stands says whether it injects** (§4, §6, §9), the
  user's decision, on the user's point that injections follow the logic of directives, which inject
  in statement position and give one node in value position with no `*`. A key or a `- ` before a
  substitution or a call gives it a place for one node; with none, alone among fields or alone on
  its line among `- ` elements, it injects into the block around it. Session 31's case for the `*`,
  `a:⏎  $b` read two ways, is settled as `#include` already was: one value alone after a key is its
  value, `a:⏎  $b` a graft, and `a:⏎  $b⏎  x: 1` injects. The difference, told to the user before
  deciding and taken: a key that `a:⏎  $b` grafts at cannot take a map merged into it from elsewhere
  (§7), where `a { $b }` can; and the graft brings the map's tags along and takes what is no map.
- **Alone on its line among `- ` elements a substitution puts the elements of a sequence**, the
  user's proposal: `- $b` is one element, `$b` with no marker the elements of `b`, an error when `b`
  is no sequence. It undoes session 32's `- $a*`.
- **In `[…]`, by what it finds**, the user's choice of the two I put (session 26's rule): a sequence
  puts its elements, anything else stands as one element. Taken over brackets always injecting,
  which would make `[$db.host, $cache.host]` an error and leave no way to put a scalar or `null` in
  brackets but a concatenation; and over brackets never injecting, which leaves brackets no way to
  concatenate. Brackets around it nest a sequence whole, `[[$a]]`.
- **Two or more substitutions or calls alone in a block opened by indentation, none tagged, are
  decided by what they find**, the user's choice of the two I put, over an error: the first that
  finds or gives anything makes the block a map or a sequence, and the rest must agree. Mine, in the
  code: a call there runs when the source is expanded, so one that gives a map or a sequence decides
  before any substitution is resolved; a block where none finds anything is nothing, as an optional
  graft that finds nothing is.
- Mine, in the code: a tag before an injection alone on its line is `TaggedInjection`, a call's
  included, where among fields it was `ValueAmongFields`; in brackets, before a sequence found or
  given, `TaggedSequence` or `TaggedDirectiveSequence`; a block of injections alone whose first
  finds or gives neither a map nor a sequence, `InjectionNotContainer` or `DirectiveNotContainer`.
  `SubstitutionAmongFields` and `InjectionOutOfPlace` are gone. `Render` writes a merged tree's
  injections as they are written: alone on their lines, and a sequence holding one from `[…]` in
  brackets.
- **A handler gives back `Either[DirectiveError, Fragment]`**, nothing being `Fragment.None` (§6), the
  user's proposal, over `Option[Fragment]`: nothing is a value of the type, as `Node.None` is a node
  that is not there. Named `None` over `Empty`, the user's choice of the two I put: `Empty` reads as
  an empty map, which `a: #d` gives as `a: {}`, where nothing leaves `a` out.
- Breaks every `*` written since session 31, and `[x, $a, z]`, which session 31 made nest a
  sequence whole, puts its elements again: before 1.0, compatibility is not kept.

### Session 35 — 2026-11-19

- **A directive and a substitution follow one rule of where they stand** (§6, §9), the user's
  principle: a call behaves as a substitution would standing there, and a substitution as a call,
  resolution aside. I went through the rules with it and put to the user what it leaves: the root,
  where a call stands and an injection does not, and a merge with what is written elsewhere at a key,
  which a call's result takes and a substitution's does not — both from when each is done, so within
  the principle — and two that are not.
- **In a block of injections alone, the first as written decides, a call or a substitution** (§9),
  fixing session 34's code, which let a call decide whatever stood before it, being expanded first:
  `b:⏎  $seq⏎  #map` was a map with the error at `$seq`. What a call gives is now kept in the block
  until its substitutions are resolved, and the block is then read in order. A block of calls alone
  is therefore no longer a map before merging: what is written elsewhere at its key does not merge
  with it, as with a block of substitutions alone (§7), the principle taken over the convenience.
- **A string is the exception**, the user's decision: a substitution concatenates in a scalar, a
  call does not.
- **The cost kept, the message made honest** (§7, §13 item 11), the user's choice of the two I put:
  `db:⏎  #include(…)⏎  #include(…)` no longer merges with `db.port: 6432` written elsewhere. The
  error named a substitution where there were calls; it now names a substitution or a block of
  injections alone, and its hint offers braces besides `:=`. Deferring such a merge is §13 item 11.
  The user wants the documentation to gather such traps later, in a section of their own.

### Session 36 — 2026-11-19

- **A merge with a substitution waits for it, and merges as `:` does** (§7, §13 item 11), the
  user's decision, reversing the rule of session 3, which the user had set: `a: ${x}` with
  `a.port: 1` elsewhere, an error since then, merges once `${x}` is resolved — its fields and port
  over them when it is a map, port alone when it is not, replaced. The user's points: `a.port: 1`
  is `a { port: 1 }`, and a call merges so already, a substitution being a call resolved later
  (session 35); a call's map is replaced silently by what is written over it, and a substitution's
  now is too. Settled with the user, as I put them: the map a substitution finds brings its tags,
  united as `:` unites them, unlike an injection, which brings none; what is no map is replaced
  silently, a mistake included; `${?x}` finding nothing puts nothing, `a: ${?x}` and `a.port: 1`
  giving `a { port: 1 }`.
- Mine, in the code: the merge keeps the values at a key as layers, `Tree.Layers`, read at
  resolution from the last back to the first that is no map, which stands alone or is replaced by
  the maps after it, merged in turn; what it replaces is not resolved. `MergeWithSubstitution`,
  and with it every merge error and the keys a failed merge dropped, is gone. It was the one error
  at a composite location, so every error now stands at a `SourceLocation`, and the report writes
  no origin after a message.

### Session 37 — 2026-11-20

- **A value has at most one tag** (§5), the user's decision, reversing session 6's set: an
  application has no way to settle several, and a set united on merge makes a conflict out of two
  sources that only the application could refuse and only `:=` could fix in the config. Kept, in
  the user's words, at least for now. `ISome.tags: Set[String]` becomes `ISome.tag: Option[String]`
  again, in `cfg` and every loader; `impl/yaml` loses nothing, YAML allowing one tag per node.
- **The tag written last wins, the one before it when none is written** (§5, §7, §9, §6), the
  user's rule and session 3's, which session 6 dropped only because a node had become a set:
  `b: @y $a` is tagged `y`, `b: $a` takes `a`'s, and `a: @t { … }` with `a.x: 1` stays `t`. It goes
  wherever a union went, as I put it and the user agreed: a merge of maps, a graft, a tag before a
  directive's result, and session 36's merge with a substitution, its layers read in turn.
  Concatenations, injections and blocks of injections alone are unchanged.
- **Two tags on one value are an error, a tag written twice too** (§5), the user's call over
  collapsing a repeat: with nothing to choose between, a second tag is a mistake. So is the tag
  after `key:` with one before the value in the block below, which §4 added up.
- **A replacing value comes with its own tag, a map by `:=` included** (§7), the user's call of the
  two I put: `timeout: @duration 5s` then `timeout: 10s` leaves `timeout` untagged, a trap the
  user's guide states. Rejected: inheriting the tag on any replacement, which would tag a sequence
  with what was written for the map it replaced.
- **`@-name` stays reserved** (§5), the user's call; with one tag a name may prove unneeded, which
  is left for its design.
- Before 1.0 compatibility is not kept; I noted that going back to a set united on merge later
  would change what a file with conflicting tags means.

### Session 38 — 2026-11-21

- **Formatters** (§9, §13 item 4), the user's design, replacing the options inside `${…}` noted in
  session 7: `${path; name(arguments)}`, a handler registered with the loader as a directive or a
  marker is, a function of its arguments giving a function from a node to a string. The user's
  calls on what I put: one formatter in a substitution, a chain left for later; `join` the one
  built-in for now; in quotes the call read by its own rules, as Scala reads `s"${f("x")}"`, over
  allowing only `'…'` arguments there, which would not have kept a `}` in an argument from closing
  the substitution.
- Mine, put to the user with the design: a string is the boundary, a node given back being value
  expressions (item 1, parked), so a formatter never injects and its result takes only the tag
  written before it, as a concatenation's; the handler may fail at either step, its arguments
  taken in phase 1 with the errors of the syntax and the directives; `INull` reaches the handler,
  an optional substitution finding nothing calling none; `join` reserved as the built-in markers
  are, neither replaced nor disabled; what a loader's formatter gives not counted against the size
  limit, as a marker's is not, `join` counted as a concatenation.
- **The name of a handler is given where it is registered** (§6), the user's decision:
  `withDirective(name, handler)`, `withMarker` and `withFormatter` alike, the name no longer a
  member of `Directive` or `Marker`. The user's reason: the consumer, not the author, says what a
  handler is called in the consumer's files. The built-in names stay fixed, the user's call, the
  built-in handlers not opened for registering under another name. It goes back to session 10's
  shape, `withMarkers(markers: (String, MarkerProcessor)*)`: the code of plan step 10 made the name
  a member, and I found no decision logged for it.

### Session 39 — 2026-11-21

- **Importing YAML and HOCON** (§6, §13 item 8), the user's calls on what I put: directives in
  modules of their own, `cfg-psi-yaml` and `cfg-psi-hocon`, over making `cfg-yaml` and `cfg-hocon`
  depend on `cfg-psi`, which I had recommended; one directive a format, not `#include` choosing by
  the extension; the target written as `#include`'s, its resolution given to every handler by the
  context; any node at the root of an imported YAML file.
- **The read limit, a compromise**, the user's pick of what I put: `#yaml` reads its bytes through
  the context and is counted; `#hocon` lets Typesafe Config read, since a HOCON file's `include`s
  resolve against its own URL, which reading it from text would lose, and is not counted (§11).
- Mine, from reading the loaders, put to the user with the design: `HOCON.apply` cannot be
  reused, `ConfigFactory.load` laying the system properties over a file and adding
  `reference.conf`, which would set values at launch past `#prop` (session 25). An import of HOCON
  is for trusted input only, Typesafe Config recursing with no limit (§13 item 10).
- Mine as well, decided in writing the design, not yet put to the user: environment variables
  turned off in resolving a HOCON file, Typesafe Config falling back to them for a substitution the
  file does not define, which would read the environment past `#env`; the extensions looked for,
  `.yaml` then `.yml`, and `.conf`; a file's errors one failure of the directive, the reader's
  message in it; `cfg-yaml` and `cfg-hocon` each given a function of their own for it, a node of
  any kind from bytes, and a file resolved on its own.

Fixed on a review of sessions 36 and 38's code, the format unchanged, nothing put to the user:

- An optional formatted substitution that found nothing dropped the map written before it at its key
  (`a { x: 1 }` then `a: ${?m; join(",")}`): it replaced at once rather than waiting as §9 says,
  as a merge with a substitution does (session 36). It is a layer now.
- An index into a sequence did not count a formatted substitution among its elements, so that one
  finding nothing shifted every element after it: `$s[1]` gave the first.
- A field merged over a substitution could not refer to another of its map, `a: $base` then
  `a { y: $a.x }` a false cycle: the layers' children were resolved inside the mark of their key.
  The layers are merged once, and their children resolved after, as a map's with injections are.
- Each formatter copied the rest of its line, so that a line of 8 000 took seconds: the line's end
  is found once, and read through a view of the source.

- After the review, the user's call: `#hocon` looks for a file or a resource with no extension as
  `.json` and `.properties` too, after `.conf`, both being syntaxes HOCON takes. It reads the first
  found, as `#include` does; Typesafe Config's own search by name merges every one it finds.

Fixed on a second review of sessions 39 and 36's code, nothing of the files' meaning changed:

- **A fragment a handler built from a `Node` counts against the node limit** (§11), where a
  handler's work was not counted: `#yaml` copied every use of an alias, and 316 bytes of YAML gave
  131 056 nodes, 523 bytes took a 64 MB heap. Each node is counted before it is built, the limit
  shared with grafts, which count on from what the fragments brought. Mine, put to the user. The
  default limit, 1 000 000 nodes, does not keep a 64 MB heap from filling, from YAML aliases or from
  Psi's own grafts alike (measured: some 350 000 nodes do); `withSizeLimit` sets it for such a heap.
- **A target's candidates are tried in turn when their presence is known only once read**: the
  context gave the first candidate not known not to be there, and lost the rest, so that over HTTP
  `#yaml(file: data)` asked for `data.yaml` alone. The context's `target` gives way to `find`,
  which opens each candidate by the handler's function, as `#include` did all along.
- **What the calls of a block of injections alone gave refers to itself once merged**, as layers'
  fields do since the first review: `a:⏎  #include(file: base)⏎  #include(file: other)` with
  `y: $a.x` in `other` was a false cycle. A substitution there still finds its node resolved whole
  first, so `$c` with `c { y: $a.x }` among them stays a cycle, as an injection is (§9).

Fixed on a third review of session 39's code, nothing of the files' meaning changed:

- **A fragment a handler kept and gave again was not counted**: the nodes of a source parsed
  through the context came in free on every use. They are free on the first use in the load that
  parsed it, being that source's own, and counted on every other, in that load or a later one.
- **Going past the node limit is the load's error**: reported with the fragment it was found in,
  it went with a fragment a handler dropped, and every call after it gave nothing silently, so a
  required field went missing from a load that succeeded.
- **A merge key that makes a mapping contain itself, `a: &a {<<: *a}`, held `#yaml` for ever**
  inside snakeyaml-engine, which merges keys while composing, before `cfg-yaml` checked for
  cycles. `cfg-yaml` refuses an alias to a mapping or a sequence not yet ended as the parser gives
  it, before the composer sees it; the check after composing had nothing left to find.

### Session 40 — 2026-11-22

- **Loading with no source named** (§8), the user's request, as Typesafe Config's
  `ConfigFactory.load()`: `application` and every `reference` on the class path, with Psi's
  extensions. Typesafe Config, read in its 1.4.2 sources: `application` merges every syntax it
  finds, `.conf` over `.json` over `.properties`, and `config.resource`, `config.file` and
  `config.url` replace it; `reference` is `reference.conf` alone, but every copy on the class path,
  each required to resolve on its own and then merged unresolved below the application, the
  system properties over all.
- Mine, put to the user and agreed with as a whole, the names included: separate methods,
  `standard()` and `withReferences(urls*)`, over `apply()` with no URL, which would make an empty
  list of files read the class path; the first `application` found, as `#include` and `#hocon`
  read, over merging every one; every extension of `reference`, `.Ψ` over `.ψ` over `.psi`, then
  class path order; one resolution over all the sources, with no check that a reference resolves
  alone; no system property choosing the file, as session 25 has it.

Fixed on a fourth review, the code of sessions 32 and 36 and the parser's, put to the user with the fix:

- **A chain of includes among fields overflowed the stack within both limits**: 63 sources each
  including the next among fields, the last 255 levels deep, threw a `StackOverflowError` on a
  stack of 1 MB, breaking classes for the JVM. A source parsed in value position was read a level
  below the call; among fields it was read at the call's own depth, its parse costing stack and no
  level. It is read a level below there too (§11), so that a chain of includes takes no more stack
  than the levels it is charged. Mine; it changes what fits, by a level for each include among fields.
- **The parser's errors were forgotten from a list walked from its head**, the reading ahead and
  coming back dropping a tail each time: 400 KB of `a:⏎  1: x` took 8 seconds. They are kept in an
  array.
- **An index into a sequence walked it from its first element on every lookup**: 100 000 lookups
  of a sequence of literals took 14 seconds. The walk is kept by position and taken up where it
  stopped; a lookup that finds its element already found counts as deep as walking to it would,
  and fails where that would go past the limit, as the walk would, so the limit still does not
  depend on order (§11).

### Session 41 — 2026-11-22

- **Indices from the end** (§9), `${hosts[-1]}`, as Python's: the user's request, for the last
  element of a sequence gathered from several sources. Put to the user and agreed with point by
  point: one element only, no slices, which build a new value (§13 item 1); the path kept and
  reported as written, the one exception to a path being what `Id.path` renders, since it is what
  the source holds; `[-0]` an error, as `[07]` is; an index before the first element nothing, as
  one past the last; a cycle of its own for an element that the end depends on, `a: [x, $a[-1]]`,
  which an index from 0 never makes. Meta-fields (§13 item 6) left as they are.
- Breaks: unbraced, `$a[-1]` was the substitution `a` and the text `[-1]`; it is now an index.
- Mine, put to the user: the reference keeps `Id.Index(-1, …)` in its path, `cfg`'s `Id` taking
  any `Int`, and only the lookup turns it into a position; nothing outside a reference ever holds
  one.

### Session 42 — 2026-11-22

- **The `*` comes back, for good: an injection is marked** (§4, §6, §7, §9), the user's decision,
  final, on the user's point that a reader cannot tell what a block or a sequence holds when the
  place alone decides: in `a: [$b, $c]`, `b` a sequence and `c` a scalar, the reader sees two
  elements where session 34 put three. The user's rules: `a: $b` grafts; `a: $b*` injects one map
  or one sequence, the tags dropped for simplicity; `$c` alone among fields is an error and `$c*`
  there injects; `[b, $c, d]` and `- $c` are always one element, undoing session 34's brackets
  decided by what they find; `[b, $c*, d]` and `- $c*` put `c`'s elements; `$c` alone on its line
  among `- ` elements is an error.
- Mine, put to the user and agreed with as a whole:
  - `$c*` alone on its line among `- ` elements is an error too: every line of a sequence written
    with dashes starts with one, `- $c*` being the injection;
  - a block of injections alone, `a:⏎  $b*⏎  $c*`, is a map, a line with no `- ` being a field's
    place, so session 34's rule that the first to find anything decides is gone; a sequence of
    several is `a:⏎  - $b*⏎  - $c*`. The edge, taken: `a:⏎  $b*` alone is `a: $b*` (§4) and takes a
    sequence, which a second line `$c*` then turns into an error;
  - `a: $?b*` finding nothing leaves `a` out, and an optional injection among fields or elements
    puts nothing;
  - `a: @t $b*` tags the node it makes, which has no tag of its own; a tag before an injection
    among fields or elements stays an error;
  - **a directive takes the same `*`**, by session 35's principle that a call does what a
    substitution standing there does: `#include(…)*` among fields, `- #d(…)*` and `[…, #d(…)*]`
    among elements, `a: #d(…)*` after a key; unmarked, a call is one node, an error alone among
    fields. Taken over session 31's exception for statement position, the reader's case applying to
    calls as much; every `#include` in statement position gains a `*`;
  - **the `*` marks a whole item only**: in a concatenation, `x$b*` or `$dir*.log`, it is an error
    with a hint to write `${dir}*`, so that a glob `$prefix*`, text until now, does not become an
    injection unnoticed; in quotes it is text; with braces it goes inside, `${b*}`, `${b}*` being
    the substitution and the text `*`;
  - `${b*; join(",")}` is an error, a formatter never injecting;
  - the rest stays: no injection at the root, none into its own block, the limits, `Render` writing
    the `*` back, and an index counting what injections put — now resolving only marked ones and
    optional substitutions, an unmarked element being one element.
- **Corrected in the discussion**: I said a graft does not merge with what is written elsewhere at
  its key. Session 36 made it merge once resolved, so `a: $b` and `a: $b*` merge alike; what sets
  them apart is the tags, and that `$b*` must find a map or a sequence.
- Session 41's examples of a cycle from the end gain the marker, `a: [x, $a[-1]*]` and
  `a: [x, $b*]` with `b: $a[-1]`; `a: [x, $a[-1]]`, an element referring to itself, is an ordinary
  cycle now.
- Breaks every injection written since session 34, every `#include` in statement position, and an
  unquoted value ending in `$name*`: before 1.0, compatibility is not kept. The code follows in a
  PR of its own.
- Settled in the code, put to the user: two or more injections alone in a block finding nothing make
  an empty map, as the same in braces does, where session 42's text left the key out; and `${b}*`
  after a `- ` is a string, as after a key.

### Session 43 — 2026-11-22

- **Stack headroom, by fewer and smaller frames** (§13 item 12), the user's choice of the ways I put,
  over a lower default limit, an explicit stack and a thread of its own; `TailCalls`, the user's
  suggestion, recorded there with its catch. Measured with a fresh JVM for each try, a few loads
  in, where C1's frames make it worst: a map of maps 256 levels deep took 880 KB and takes about
  620 KB. The test stays at 1 MB: built with coverage, as CI runs it, the frames are larger, and
  768 KB is not enough.

### Session 44 — 2026-11-22

Fixed on a fifth review, put to the user with the fixes:

- **A block of two or more injections alone, opened by indentation, was a level the parser never
  counted** (session 42): at the limit, resolution stopped where no substitution was being followed,
  reporting nothing, and the load gave back its tree unresolved, `${…}` left in it, the root's other
  fields included. The block opens its level as soon as a second line makes it a map, as a field
  does, and past the limit the source ends there (§11).
- **An index into a sequence resolved a required formatted substitution to count it** (§9), though it
  is always one element, a string: `a: [${a[1]; join(",")}, [z]]`, or `[-1]`, was a cycle. Only an
  optional one, which may put none, is resolved.
- **`cfg-yaml` rendered two anchors named alike as written**: two overlaid files each naming an anchor
  `x` were written with two `&x`, and an alias after the second read back as it, so a value changed
  through `toString`. Each rendering names its anchors anew, a node keeping its own name while no
  node before it has taken it.
- **`a: 1` then `a: ${?x}` left `a` out when `x` was missing** (§7), where `b: 1`, `a: ${b}` and then
  `a: ${?x}` gave 1: a value that is no map was replaced at the merge, before the optional one was
  known to put nothing. The user's call, as I put it: what stands before an optional substitution,
  formatted or not, or an optional injection after a key, stands when it finds nothing, kept below
  it as `Tree.Kept`.

### Session 45 — 2026-11-23

- **Meta-fields parked** (§13 item 6), by the user's call, for no set time: the user no longer
  remembers what they were wanted for, and nothing in the format or the docs waits on them. The
  notes of sessions 15 and 16 stay in §13 for when a case for them comes back.
- **Delimiters chosen per template declined** (§13 item 4), by the user's call: a block that picks
  its own syntax of substitution, `<…>` or `$…$` as in ST4, would leave each reader to find out which
  syntax holds where, a circus of them. A block whose text is full of `${` is written `'''…'''`,
  which substitutes nothing (§5), or escapes each as `\${`. With it the last open point of item 4 is
  gone, and the item is closed: lists joined by `join`, options by formatters (session 38).
- **The default depth limit lowered to 128, from 256** (§11, §13 item 12), my proposal on
  measurements, the user's call: even 32 levels is a lot for a configuration, and 128 is past
  anything reasonable. Measured on each phase in a fresh JVM for each try, a few loads in, where
  C1's frames make it worst: at 256 the parser was not the only cost — merging, resolving and
  rendering each took 450 to 550 KB — and the costliest load, 710 KB, was a chain of substitutions
  each referring to a key written after it, all of it resolving, where a map of maps took 620 KB.
  At 128 they take about 420 KB and 370 KB, with more than half of a 1 MB stack to spare (Java 25,
  without coverage, whose frames are larger). An explicit stack, the user's first favourite, would
  have relieved the parser alone — the chain, which takes nothing to parse, not at all, and a map
  of maps by about an eighth — unless `Merge`, `Resolve` and `Render` were rewritten too; with the
  limit at 128 the user judged none of it critical, and §13 item 12 is closed. `cfg-yaml`
  keeps its 256: its recursion is snakeyaml-engine's, measured on its own (§13 item 10). Breaks a
  source deeper than 128 levels loaded with the default: before 1.0, compatibility is not kept.

### Session 46 — 2026-11-23

- **A built-in marker reads its arguments as text, as a handler does** (§5): `width` took only an
  integer written bare, `width("2")` an error, the one place where the kind of literal written
  mattered — a handler gets each argument as text, a string, an integer and a bare name alike. The
  user's call, as I put it: one rule for the built-in markers and for a loader's, `width("2")` now
  `width(2)`, and the kinds of literal gone from the code; an integer is still checked as written,
  an optional `-` and no leading zeros.

### Session 47 — 2026-11-23

- **The first batch goes by line and column too** (§11), as the second has since session 20: the
  order found put the lexer's errors inside a token before the parser's at its start, so pasted
  HOCON, `url: "jdbc:"${host}"/db"`, was reported at 1:20 and 1:26, then 1:12. The user's call, on
  the docs page comparing Psi with YAML and HOCON. The sources keep the order of the second batch,
  an included source's errors after every error of the source including it, where before they stood
  at the call; the report groups them by source either way. A fatal error, last in the order found,
  now stands at its line and column: an unterminated string before the errors found inside it.
- **A join explains the quotes inside the word joined** (§11): pasted HOCON,
  `url: "jdbc:"${host}"/db"`, was reported three times, two quotes inside the unquoted word
  `${host}"/db"` and the join. The user's call, after the one above. Only the quotes go, and only
  with a join: an invisible character or a bad escape in the word stays wrong once the parts are one
  string, and so does a quote in a second word, `a: foo bar"baz"`, or in a second element,
  `[x b"c]`, whose fix, quoting the value or a `,`, keeps it. Forgetting every
  error in the word, my first try, lost those, and the whitespace before it too, which the lexer
  reports with the word.

### Session 48 — 2026-12-01

- **`$path` outside quotes, `{$path}` and `{#call(…)}` inside them; `${…}` gone** (§3, §5, §6, §9,
  §10), the user's idea: one spelling of a substitution for each place, the braces of a graft being
  needed nowhere. Outside quotes `$path` is the only form, and `${` an error with a hint; inside
  `"…"` and `"""…"""` `{$` opens a substitution and `{#` a call, and everything else is text, `$`,
  `#` and `${` included. What it buys: Spring's, logback's and the shell's `${…}` stand in quotes
  as written, where each needed `\${`, as HOCON leaves them in its quotes; and a call concatenates
  in quotes, `"{#env(name: "HOME")}/logs"`, with no key in the tree to hold it, so session 35's
  rule of where a call and a substitution stand loses its exception there. The user asked for the
  other brackets to be weighed as well: `{` won, as I put it, `($` and `[$` being common in
  regular expressions, `^($|x)` and `[$@]`, and `<$` among the markup a string holds; `{` before
  `$` or `#` is rare in text. What it costs, put to the user before it was taken:
  - Mustache's and Handlebars' `{{#if}}` and Jinja's `{# … #}` now need `\{#` or `'''…'''`, where
    the shell's `${` did; the trade was judged worth it, `${` being far the more common in configs.
  - `\$` is gone from the escape set, a `$` needing none in quotes, and `\{` takes its place.
  - A formatter is written in quotes only, `a: "{$hosts; join(",")}"`, its result always a string
    in a concatenation; an optional one finding nothing reads as `""`, and a key left out when a
    formatted value is missing, which `a: ${?hosts; join(",")}` gave, has no spelling any more.
  - A file written for the old syntax with `"${x}"` loads without an error, the text `${x}` in
    place of the value; outside quotes `${x}` fails loudly.
  - `$a^id`, outside quotes, is a concatenation, so the meta-fields of §13 item 6 would take that
    spelling from a valid value, or `^` after a path outside quotes has to become an error first.
- **Braces around a substitution or a call are an error outside quotes, `x{$y}` included** (§3),
  my proposal, taken with the rest when the user said to write it up: a value starting with `{`
  opens a block, `a: {$b*}` a block of an injection, so they could not be told apart at the start
  of a value, and one rule for every position is simpler than one for the start and another for
  the middle. A path that has to end where it would go on is written in quotes, `"{$name}.txt"`.
- **A call in a string comes with its semantics now, not reserved for later** (§6), taken in this
  write-up for the user to review: expanded in phase 1, its fragment resolved with the
  concatenation in phase 4, a scalar required, *nothing* the empty string, as `{$?…}`. A `*` there
  is an error, and so is a formatter on a call, `{#d(…); join(",")}`, which can be added later
  without breaking a file.
- **Locations name a substitution `$path` and a call `#name`** (§10), whichever way it was written;
  a concatenation's parts are a `ReferenceLocation` per substitution and a `DirectiveLocation` per
  call. `Render` writes a value holding `{$` or `{#` with `\{`, and a substitution it writes back as
  `$path`, or `{$path; f(…)}` in quotes with a formatter. Breaks every source with `${…}`: before
  1.0, compatibility is not kept.
- **An argument of a call may be a substitution; such a call is late** (§6, §8, §11, §13 item 13),
  the user's idea, `basic-auth: #md5($secret.login, $secret.password)`, put as merging the
  resolution of calls with that of substitutions. Merging them outright was not possible:
  `#include` brings the keys a substitution is looked up among, so it is expanded before the merge,
  and one whose target were looked up in the tree it is to bring would wait for itself. My
  proposal, taken: a call is expanded as early as its arguments allow — with literals alone
  before the merge, as before, and with a substitution among them in phase 4, as a substitution
  standing there would be, which an injection's steps already allow for (sessions 25, 36). An
  argument passes whatever it finds, a map or a sequence included, the user's call over scalars
  only, as a formatter is given it; an optional one finding nothing gives no argument. Mine, in
  the write-up: no `*` and no call in an argument, a required argument left out by an optional one
  reported in phase 4, a late call's errors in the second batch, one call where it stands. Left
  open by the user, leaning to all: which directives may be called late (§13 item 13). Session
  35's rule loses no ground: a late call stands where a substitution would, and nothing sets the
  two apart.

### Session 49 — 2026-12-01

- **What a call in a string gives is checked in phase 1, not with the concatenation in phase 4**
  (§6), found in the implementation of session 48's design and taken by the user: a source a
  handler parses is always a map, never a scalar, and a node it builds holds no substitution, so
  everything that decides whether the call gives a scalar is known when it is expanded. Waiting
  for phase 4, as session 48 wrote, would only move the error to the second batch, behind every
  substitution, with nothing to resolve first. The scalar's text is kept with its location behind
  the call and joins the concatenation in phase 4, as before.
- **A call in a string stands where its `{` does** (§10), as `{$path}` does at its `{`: the call's
  location, and the site of its `DirectiveLocation` in the concatenation, both name the `{`.
- **Braces outside quotes are one error, read as text up to the `}` that closes them** (§3, §11):
  `${…}`, and `{$` or `{#` inside a word, are read on to the next `}` on their line, a quote or a
  brace inside a literal closing nothing, so that `${hosts; join(", ")}`, written before session
  48, or `x{#env(name: "HOME")}` is one error and not a run of them. Among fields, `${a}*` reports
  that alone: the parser adds no error of its own about an injection that is not one, the lexer
  having said why.
- **What a loader's formatter gives counts against the size limit** (§11), as `join`'s always has:
  session 38 left it out where a formatter stood alone, which no longer exists, and a
  concatenation holding a formatter's text was counted already. Every formatter now stands in a
  concatenation, so all of them count.

### Session 50 — 2026-12-02

- **Every directive may be called late** (§6, §13 item 13 closed), the user's call: a rule with
  exceptions would have to be looked up in the documentation to be known. Rejected: a handler
  declaring that it takes late calls, and a loader's switch refusing them. What it costs, put in
  §6: a late `#include` reads a URL no line of the text shows, which a loader for input it does
  not trust already avoids by disabling `#include`; its keys arrive in phase 4, a lookup through
  them waiting as for an injection; and a handler gets a map or a sequence it may not take.
- **A late call keeps the chain of sources that led to it** (§6), mine, in this write-up: without
  it a late `#include` of the source it stands in would go round with nothing on the stack to see
  it, until the depth or the read limit stopped it.
- **An argument is any value a field can have** (§6, §13 item 14 opened and closed), planned for
  the next step of the implementation with late calls, the user's call. The user first answered
  yes to three questions — an argument's block or sequence indented as a field's, a substitution in
  one making the call late, and a tag, a `*`, a call and `"""…"""` allowed in one. I put two
  objections, both taken: indentation inside `(…)` would undo session 28's rule that it means
  nothing in parentheses, as in Scala 3, where a `{` opened in an argument already gives it back;
  and allowing in a block what the top of an argument refused, `#d(x: [#e])` but not `#d(x: #e)`,
  is the rule with exceptions the late calls were decided against. So: braces only, and one rule
  at every depth, `*` excepted at the top, which has nothing to inject into. Followed from it, in
  this write-up: `)` ends an unquoted scalar inside a call, as `]` and `}` do; a call in an
  argument is expanded first, and makes the call around it late when what it gives holds a
  substitution, so lateness is read off the text and the inner calls, not the text alone; markers
  and formatters keep literals.

### Session 51 — 2026-12-02

- **A call in a string takes a formatter**, `{#name(…); f(…)}` (§6, §9), the user's choice of the
  next step, among the additions earlier sessions left open. What the call gives may then be any
  node, as what a path finds may: the point is `"{#yaml(file: hosts); join(",")}"`, a sequence
  joined that no key holds. Written as after a path, one formatter, `{#d*; f}` an error; a call
  giving nothing calls no formatter and reads as the empty string.
- **Its function is applied in phase 4 for an early call too** (§6), my proposal, taken: a source
  a handler parses holds substitutions that only phase 4 resolves, so applying it at once where the
  node is ready would make two paths and still defer that one. Its cost: a formatter's error on an
  early call comes in the second batch, where the call's own "not a scalar" error without a
  formatter stays in the first. The formatter and its arguments are still checked in phase 1.
- **§6's call in a string brought up to session 50**, found while writing this: its arguments are
  read as outside quotes, no longer by a formatter's rules, and a late one is made and checked in
  phase 4.

### Session 52 — 2026-12-02

- **The review before v0.6.0** found two things against what this document says. `)` outside a
  call is ordinary (§6), but after a `- ` and on a line of its own below a key the parser took it
  as a bracket, which closed nothing: `- )` was an error where `a: )` loaded, and a sequence
  holding `)` was written by `Render` in a form that did not read back. Fixed in the parser, not
  the lexer, which reads in key mode there: a `)` there now starts a value, as after a `:`; in
  `{…}`, at the top and among a call's arguments it stays the error it was. And §11's costliest
  load was no longer a chain of substitutions but one of late calls, about twice its stack at the
  limit; 128 still holds on 1 MB, with a third to spare rather than half, and the test of the
  default limit on a 1 MB stack takes the chain of late calls too.

### Session 53 — 2026-12-03

- **Paths relative to where a reference stands**, `$.x` and `$..x`, one `.` per level up (§9),
  the user's question. Raised by how `$x` is looked for: from the root only, with no search up
  the tree, which the user wanted kept. HOCON was checked on typesafe-config 1.4.9 along the way:
  it does not search up the tree either, but looks below an include first and then from the
  root, and in the environment last; Psi keeps refusing both (session 1, §9). The marker is
  explicit, so `$x` stays absolute, a reader sees which paths are relative, and no key added
  above a reference takes it over. Mine, taken by the user: the dot, free since `$.` was an
  error, and clear of `^`, which meta-fields keep (§13 item 6); bound where written, an absolute
  path written from there, so a copy points where its original did and `#include` gets what
  HOCON's look below the include gave; a call's arguments counting from where the call stands.
  The user's: in a sequence `.` is the sequence, `$.[i]` and `$..[i]`, and many dots are a sign
  of a config built wrong, not something to ban.
- **Found while writing it down**: below an element of a sequence the absolute path is not known
  when the directives are expanded, an injection, an optional substitution or a late call before
  the element deciding its index in phase 4. Such a reference finds its own element wherever it
  ends up, rather than counting the elements before it. Going up past the root is reported with
  the directives' errors, not by `Psi.check`, a source on its own not knowing where it will be
  included; errors name the path as written and where it led, as `[-1]` is kept.

### Session 54 — 2026-12-03

- **Relative paths coded** (§9), with one change to how session 53 wrote them down, found while
  coding: a reference is not rewritten to its absolute path when the directives are expanded, a
  parsed fragment being a value a handler may give again at another place, in this load or a
  later one. It is resolved in phase 4 from the position of its container in the merged tree, an
  index on the way a position there, which is also what makes one below an element find that
  element. A late call's arguments and what a call in a string gave stand in no tree; resolution
  keeps them by position, so that a path below them finds them, and their errors name the path as
  written alone. Going up past the root is still checked once the directives are expanded, and in
  what a late call gives once it is made.
- **A late call among fields counts from the block it stands in**, which a lookup through waits
  for: `$.x` among its arguments is the cycle `$a.x` would be. Kept: the rule is the one of every
  path through such a block, and `$..x` reaches what stands beside the block.

### Session 55 — 2026-12-03

- **A formatter sees the position written** (§9), after a review: below an element of a sequence,
  a relative path takes the element's index as written, and the node a formatter is given has
  that position, as errors name it, even where an injection before the element moves it on.
  Giving the loaded index would make the reference wait for the injections before the element,
  cycles where none are now, for a position that only a formatter reading it sees. Documented.
- **`check` calls each formatter's first step**, which reports what it refuses with the errors of
  the syntax; the promise that `check` runs nothing said too much and was corrected, and the first
  step is to have no effect of its own.
- **A key holding `\u0000` is a key**: the positions resolution keeps for a late call's arguments
  and what a call in a string gave are told by having been registered, not by their keys, which
  a source can write too.

### Session 56 — 2026-12-08

- **A formatter is a chain of transformers** (§9), the user's design: a formatter took a node and
  gave a string, so that for a scalar it was a function from a string to a string, and a parse and a
  format in one. A transformer has a type in and a type out, decoders taking a node and encoders
  giving text; `{$x ~> t1 ~> t2 ~> t3}` chains them, a chain of one being what a formatter was.
  Where the chain does not start from a node, the loader's default decoder of its input type is put
  before it, and where it does not end in a string, the default encoder of its output type after it,
  both registered by type. On the way: a decoder and an encoder each as handlers of their own, the
  decoder found by the encoder's input type, which the chain covers.
- **Types at run time through `h8io.reflect`**, the user's library, built for Scala.js for this
  (reflect #87). Mine, on the way: a `ClassTag` erases arguments, `Seq[Int]` and `Seq[String]`
  one key and a cast failing at run time with no error reported; `TypeTag` is Scala 2's alone;
  izumi-reflect a dependency of another's. A `Type` holds no `equals` of its own, so the defaults
  are found by `=:=` over the few registered, not in a hash map.
- Mine, taken by the user with the design:
  - **`<:<` between the links, `=:=` at the ends**: one default for a type, the one written for it.
  - **No `toString` where no encoder is found**, the user's first proposal: `1.0` is `1.0` on the
    JVM and `1` in JavaScript, and an array, a collection or a case class give text that means
    nothing, with no error to show for it. An error in phase 1 instead; an encoder that is a
    `toString` is one line to register.
  - **The chain's types are checked in phase 1**, so that `Psi.check` reports a chain that does
    not fit, and the editors with it.
  - **Defaults take no arguments**, and a default decoder is overridden by naming a decoder in the
    file, `{$at ~> epoch ~> iso}`, which is what "default" says: two spellings of an `Instant` in
    one loader.
  - **A built-in default decoder of `String`**, a scalar's text, so that `{$x ~> upper}` needs
    nothing registered; no other built-in default.
  - **`join` stays on nodes**, `Seq[String]` needing a built-in decoder of its own.
  - **Names**: `Transformer[I, O]`, `Decoder[O]`, `Encoder[I]`, and "formatter" for the chain as
    written, which the guides already call it; `Parser` is taken by the module's own parser.
  - **Monomorphic transformers** (§13 item 15) and **no `~>` in code** (§13 item 16) for now.
  - **Java and `@h8io/psi`** get the types of `Node.Some` and `String` as values, a `Type` being
    summoned by a macro alone; they register transformers between those two.
- **`~>` links the chain, before its first link too** (§9), the user's call: `;` reads as an end,
  where the value goes on, and the arrow is stages'. I had put `;`, the spelling session 38 kept
  free for a chain, so that no file broke. Considered: `>` (reads as a comparison), `>>` (a
  shell's append), `|` (Jinja's and Liquid's filters), and `->`, out because a bare key may end in
  `-`, so that `{$a->b}` would be the path `a-`. The arrow before the first link too, so that one
  separator does one job, `{$at; instant ~> iso}` having two. Whitespace on either side is
  optional, neither `~` nor `>` standing in a bare key. Every source with a formatter is to be
  rewritten, the docs, the examples and the tests with them; accepted before 1.0.
- **The editor plugins follow**: each reads one formatter's name after a `;` (the IDEA plugin's
  `PsiCfgAnnotator`, the VS Code one's `interpolation.ts` and TextMate grammar), and is to read a
  chain linked by `~>`, whitespace around it, and highlight every link; the errors come with a bump
  of the dependency, through `Psi.check`.

### Session 57 — 2026-12-08

- **A `;` where the chain starts, a `~>` between its links** (§9), the user's call, reversing
  session 56's arrow before the first link: between the path and the first transformer the loader
  may put a default decoder, which a `~>` there would hide, a `~>` otherwise joining two
  transformers whose types meet with nothing between them. Mine, on the way: the end is no
  exception, the `}` being where a default encoder may stand, so that every place a default can
  take is a mark of its own, `;` or `}`, and every `~>` none. What session 56 held against it, a
  separator doing two jobs in `{$at; instant ~> iso}`, no longer stands: the two do different
  jobs. A source with one formatter, as written since session 38, reads as before; a `~>` right
  after the path is an error with a hint, a habit from stages, and so is a `;` between links.
- **The editor plugins follow less**: each already reads one name after a `;`, and is to read on,
  each next link after a `~>`, whitespace around it, highlighting every link.
- **Defaults found by key**: reflect 0.2.2 gives a `Type` an `equals` that is `=:=`, aliases
  dealiased, and a `hashCode` to match, so that the defaults are a map from their types, no longer
  found by `=:=` over the ones registered (session 56). Nothing a source sees changes.
- **A `join` before the end of a chain counts the text it builds** (§11), found in a review: the
  last link's pieces were counted by the concatenation they stand in, but a `join` with a link
  after it built its string uncounted, so that a chain ending in one that shrinks it passed text
  past the limit, and a large one could take the heap before any check. It counts before it
  builds, and past the limit fails at its name.
- **A node a JavaScript transformer gives back as it was given goes on as it is** (`@h8io/psi`),
  found in the same review: it was copied to the root, losing its path and how it renders.

### Session 58 — 2026-12-09

- **A tag is an object with a location**, `cfg`'s `Tag(name, location)`, and `ISome.tag` an
  `Option[Tag]` (§5), the user's idea: a tag is often written apart from its value — in a block on
  the line above it, kept by a merge from an earlier definition (§7), carried by a graft or a
  directive's result (§6, §9) — and the node's location does not say where. So a decoder that
  refuses a tag points at it. A change to `cfg`'s protocol, and to every consumer, accepted before
  1.0.
- **`Option[Tag]`, not a `Tag` of its own with a `None` and a `Some`**, considered by the user and
  dropped: it would write `Option` again, losing its combinators (a merge keeps a tag by `orElse`),
  for one allocation on a tagged node. `@-name`, the one candidate for a third state, is settled by
  a merge, so a node in the result has a tag or none; should the loader need three states, they
  belong to its own `Tree`, not to the protocol.
- **Equality is a case class's**, the location included, as a node's is; by name is
  `tag.map(_.name)`. A `tagName` on `ISome` waits until a consumer asks for it.
- **Where a tag is located**: at its `@` in Psi; one a graft carries stays where it was written, not
  wrapped in a `ReferenceLocation` as its node is, the node's location saying how it came, the tag's
  where to change it; one on a node a directive's handler gave is wrapped in a `DirectiveLocation`,
  as the node's is, a file the directive read being one the caller may not know; one given in
  JavaScript is `NoSourceLocation`. In `impl/yaml` a tag is located at its node, snakeyaml-engine
  giving no position of its own for it.
- **`@h8io/psi`**: a node's `tag` becomes `{ name: string; location: Location } | undefined`, the
  `Location` its nodes have; `tagged(tag, value)` still takes a name.
- **The editor plugins** read nothing new, the syntax unchanged; the IDEA plugin, through `cfg-psi`,
  follows the API with a bump of the dependency.

### Session 59 — 2026-12-13

- **A block takes a formatter, after its markers, and a loader has no markers of its own** (§5),
  on the user's observation that markers and formatters are both chains, one linked by whitespace,
  the other by `~>`. Mine, on the way, taken by the user: the separators are not the inconsistency.
  The built-in markers are flags of a layout, not a pipeline of values; `~` and `>` are symbols a
  marker is written in, `>` a marker itself; and `~>` says the types of two links meet with nothing
  between, which a pipeline of strings has no use for. What is, a loader's marker is a transformer
  of `String` to `String` registered apart (session 19, plan step 10b), with an API, an error type
  and a failure of its own. So the opening line holds the markers, then a `;` and a formatter as a
  substitution has: one mechanism, `;` beginning a chain wherever it stands, and session 19's rule
  that a built-in marker after a loader's is an error now the order of the syntax. `withMarker`,
  `Marker` and `MarkerError` go, a break accepted before 1.0.
- Mine, taken by the user with it:
  - **The formatter takes the node the block stands for**, not its string, so that a chain on a
    block starts as one in a substitution: the default decoder of the first link's input before it
    when a node does not conform, `String`'s built-in one for a transformer of text, and the
    default encoder of the last link's output after it. A block can be decoded into a type and
    encoded back, `"""; instant ~> iso`, through the transformers and defaults a substitution uses.
  - **A failure fails the block**, as it fails a substitution, reversing session 19's "a marker's
    failure fails no node that depends on the block": the block stood for its value before the
    loader's markers, which a node grafting it took with no sign that it was not the value meant.
  - **`;` leaves the symbols a marker is written in**, being where the formatter starts. A name, or
    a `~>`, among the markers is reported with a hint that a transformer goes after the `;`.
  - **Session 19's "a value overridden at launch replaces the block, its markers included"** is
    dropped from §5: nothing overrides a value since session 25.
- **The width is a number, `"""2`** (§5), the user's call, by way of `=N`, which the user proposed
  first and then found the `=` needless: with the loader's markers gone, `width` was the one marker
  with a name and arguments, and the call syntax leaves markers altogether. As in YAML's `|2`, and
  as session 9's `"""N`, but any integer, not one digit; what session 10 held against a number
  standing for a marker, no room for an argument that is not a number, no longer applies, no
  marker taking any. Session 46's rule, that `width` reads its argument as text, goes with the
  argument. A number is the width's for good: no other marker can be written in digits.
- **A width of `0` strips the opening line's indent and no more** (§5), which `width` could not
  take. Settled on the way, for `=` alone, between 1 and 0, the user's two candidates: 0, mine, a
  choice none of `<`, `>` and Java's rule gives, keeping what the lines have past the indent of
  their key, where 1 would, under the usual two-space indent, leave a space in the value with no
  sign of it. With digits it is written `"""0`, as any other width.
- **Whitespace between markers is optional** (§5), the user's call: each is one character or a run
  of digits, so `"""<+` reads one way only, reversing session 10's rule that a run of symbols is one
  marker, `<+` one unknown. Mine, taken by the user: an unknown symbol is an error of its own,
  `"""<|` a `<` and an unknown `|`; a `~>` among the markers is caught as a pair, for its hint; a
  marker cannot be longer than a character, `<<` being two `<`, a cost for later only, the set
  being closed; and **a marker given twice is an error**, `"""++` reading as a typo with no space
  and folding twice, which is not folding once: `"a\n\nb"` folds to `"a\nb"`, then to `"a b"`. With
  one marker setting the indent, a block holds two at most. Whitespace around the `;` is optional
  too, as in `{$at;iso~>x}`.
- **What follows**:
  - `impl/psi`: the parser of the opening line, the `Marker` API and its errors, `Resolve`'s run
    of the markers, the examples and `LimitsTest`'s matrix where they hold markers;
  - `@h8io/psi`: `loader({ markers })` goes, and `index.d.ts` with it;
  - the docs: `syntax.md`, `extending.md`, `api.md`, `java.md`, `caveats.md` where they show markers;
  - the editor plugins: each reads the markers after the opening quotes and highlights them; they
    are to read a number in place of `width(…)`, markers with or without whitespace between them,
    then the `;` and a chain linked by `~>`, as in a substitution, highlighting every link. A
    marker that is none of the four becomes an error in them rather than a warning, no loader
    being able to register one; a transformer they do not know stays a warning.
- **An HTTP connection is cut when the time of the load is gone** (§11), on an external review: a
  connection waits for its headers inside `getInputStream`, every wait within the read timeout,
  so a server sending them a byte at a time held a load with 200 ms of time for 1.5 s, and longer
  as it liked; the bound of one wait past the time held for the body alone. A timer disconnects
  the connection when the time is gone, measured to end the wait on Java 17 and 25; any other
  connection keeps the bound of one wait.

### Session 60 — 2026-12-17

- **Why a name is registered once and the built-in names are fixed** (§6, §9), the user asking
  whether the restrictions of session 13 earn their keep. Nothing changes; the reasons do, the one
  given then, a sandboxed `#include` silently replaced by one that is not, being the weakest: one
  author builds a loader, and one who wants an `#include` that is not sandboxed leaves it enabled.
  What the restrictions guard is the reader of a file who has not got that loader. Mine, taken by
  the user:
  - **A name registered twice** costs nothing: since session 38 the program names every handler as
    it registers it, so no handler is registered only to be replaced, and the error catches two
    registrations colliding by accident, which last-wins would settle silently by their order.
  - **`include`, `prop`, `env` and `join` fixed**: a library's `reference` is read by the program's
    loader (§8), its `#include(…)` and `join(", ")` written to the meaning this spec gives them,
    which a replaced handler would change under it unnoticed; and `Psi.check`, which the editors
    run, knows the built-ins alone and checks their arguments as the spec defines them.
  - **Disabling final**: a built-in name cannot be registered anyway, and disabling a name of its
    own that a builder also registers contradicts itself. The cost is that a sandboxed `#include`
    takes another name, which tells the reader the file is not read as usual, and leaves the
    `reference` of other libraries meaning what they meant.
  - **When they would be lifted**: should presets come, functions registering several handlers at
    once, a program could not swap one of them; an explicit `replaceDirective` or
    `replaceTransformer`, for names not built in, or presets taking the names as parameters, would
    answer it. Lifting breaks neither a file nor code; bringing a restriction back would break code.
- **Chains in code** (§13 item 16), the user asking what problem they solve: none yet, the item
  having been written in session 56 as a thought, with no case behind it. A chain under one name,
  and another's transformer with its arguments fixed, are written today as a `Transformer` of the
  program's own; what is missing is doing it in a line. Settled on the way, the user's call:
  **parameters belong to a link, never to a chain**, which answers session 56's question of
  which link an argument goes to: each link's arguments are given where the chain is composed, a
  file passing none. Rejected on the way, mine: a registration taking a ready function, and a
  `close` checking arguments given in code as a file's are, both machinery for a convenience no
  one asked for. The item is reworded as item 15 is, waiting for a case.
- **Secrets** (§5, §7, §11), raised by the user: a program that fails writes a piece of its
  configuration to a log the whole company reads, a password in it. The user's calls: a mark in the
  syntax, which spreads; on the value, not the key, `password: !"p@ssW0rd"` rather than
  `password!: …`; a block marked makes every scalar in it secret, its keys and the length of a
  sequence left visible; and a secret sticks to its key, every later definition marked or an
  error, which I raised as the hole of a `reference` marking a password that an `application` then
  sets in the clear. Mine, taken by the user:
  - `!` before a substitution and a call as well as quotes, since a call in quotes loses what
    `optional` means: `!"{#env(X, optional: true)}"` is `""` when `X` is not set, where `!#env(…)`
    leaves the field out and an earlier default stands. It changes what `!$b`, `!#env(…)` and `!'x'`
    mean, text until now, and `a: !` alone, the text `!`, becomes an error; `!"…"`, `!{` and `!`
    with a block below were errors. A bare scalar takes no `!`, `!hunter2` staying text, so that
    ordinary values do not change meaning.
  - The check of a later definition is on what is written, not on what it finds: `password: $x`
    over a secret is an error even when `x` is secret. `null` is the one value allowed unmarked.
    Replacing outright, `:=` included, is marked even when it drops the secret.
  - It spreads conservatively, through grafts, strings, formatters and the results of directives
    given a secret, since a handler may give an argument back; `#env` and `#prop` mark nothing.
  - The property lives in `cfg`, so that masking is one for every loader; `value` stays readable,
    and nothing writes a tree out with its secrets. First a field, `IScalar.secret`, last and with a
    default, over a sibling `ISecret`, which every reader of a scalar would have to match apart;
    then the user's sketch, `IScalar` a sealed trait of `IPlainScalar` and `ISecretScalar`, which
    reads as the field does and breaks no pattern. Mine, taken: the extractor of four kept in the
    companions, its result a `Some`; `ISecretScalar` no case class, a `Product` printing its value
    past `toString`; `def`s in the trait. The user's: the names, and no `apply` in `IScalar` or
    `Scalar`, a node built by its class.
  - Errors are masked as they are built, a handler's error given a secret replaced by its name and
    place, so that `PsiError` needs no flag and the question of its compatibility (`plan.md`,
    "Towards 1.0", item 4) is untouched.
  Rejected on the way: a reserved tag `@secret`, which takes the one tag of a value and gives tags a
  meaning to the loader; a loader's rule by key alone, which misses keys named otherwise and is not
  written in the file (§13 item 17).
- **What follows**:
  - `cfg`: `IScalar` a sealed trait, `IPlainScalar` and `ISecretScalar`, the extractors of
    `IScalar`, `Scalar`, `Null` and `None` giving a `Some`; what builds `IScalar(…)` in the code,
    the tests and the docs builds `IPlainScalar(…)`; a break, before 1.0;
  - `impl/psi`: the lexer and the parser of `!`, the merge's check and `SecretOverridden`, the
    spreading in `Resolve` and `Expand`, `Render`, the masking of errors; the examples and
    `LimitsTest`'s matrix where they hold a secret;
  - `@h8io/psi`: `secret` on a scalar node, a helper for a handler to give one, and a word in its
    README that `parse`'s plain values hold the secrets in the clear;
  - the docs: `syntax.md`, `merging.md`, `substitutions.md`, `errors.md`, `caveats.md` (a secret
    overridden; `!hunter2` is text), `differences.md` (`!` is YAML's tag), `../tree.md`, `api.md`,
    `extending.md`, `java.md`;
  - the editor plugins: they read `!` before a value, highlight it, and fold and outline a marked
    block as any; the errors come with a bump to the release.
- **A secret replaced, as far as what is written tells** (session 60, while coding step 8c). §7 had
  an earlier value secret by what it took, `a: $pw`, checked as any once resolved. But a value
  replaced outright, `a: "y"` over it, is dropped by the merge before anything is resolved: keeping
  it to resolve apart would report the errors of a value nobody uses, count it against the limits,
  and make its late calls, reading files or the network for a value thrown away; resolving it with
  its calls left out leaves a call given a secret unchecked anyway. Decided with the user: what is
  checked is what is written, of the earlier value as of the later, a `!` at any depth in it; a
  secret only taken through a substitution and replaced outright is not checked, its `!` standing
  where it was taken from. Where layers wait anyway, a substitution, an injection or a call
  replacing a secret, the check waits with them. To `caveats.md` in step 8e.
- **Errors masked, as coded** (session 60, step 8d). A character refused inside a secret is named by
  its kind, `CharacterInSecret`, the code point of one in a password being as good as the password
  to whoever guesses the rest. The errors of a source parsed by a directive given a secret collapse
  into one `FailedOnSecret`: a handler parsing its argument would quote it, and one including a URL
  given secret would name it in every location. The hint of `FailedOnSecret` says how to see the
  error: give the handler a value not marked secret.
- **A source named by a secret** (session 60, step 8e). Found after 8d: a source read from a URL
  given secret loads without error, yet names that URL in the location of its every node and in the
  errors `Resolve` reports in it. Decided with the user: such a source is named `***`, and so is
  what it reads, a relative path resolved against it holding the URL too; which file a node came
  from is then not told, its line and column are.
- **Secrets, reviewed** (session 60, after 8e, an external review). Found: a node in JavaScript
  showed its secret to `console.log`, its tree in a field; `#yaml`, `#hocon` and `#env` given a
  secret, a path or a variable's name, named it in the location of every node they built; a call
  inside `!{…}` was not given a secret, its arguments being unmarked, and its error quoted them; a
  chain whose link gave a secret node lost it; a map written over what is known only once resolved
  (after `$?x`, or over `!$x`) hid a secret vacuously, its fields being in its steps; two sources
  named `***` shared the positions of their late calls, which were keyed by location; an escape in a
  formatter's argument was quoted; `!` inside `![…]` marked an injection twice and made it an
  element. Fixed as above, the node in JavaScript keeping its tree in a weak map, late calls
  numbered by identity.
- **The scalars' names** (session 60, after the review). `IPlainScalar` and `ISecretScalar` became
  `IScalar.Plain` and `IScalar.Secret`, nested in `IScalar`'s companion, their aliases
  `Scalar.Plain` and `Scalar.Secret`, at the user's hand. Java cannot name a class nested in a Scala
  object (`Node.IScalar.Secret` is not found, nor `Node.IScalar$.Secret`), so that a program in Java
  no longer tells a secret by its type. That costs nothing, the user holding that a program does not
  need to know a scalar is a secret, the tree hiding it: the docs stopped showing how to tell one,
  and the type is for the loaders and a handler building one. Nor does `Secret` become a case of an
  `enum` in Scala 3: a case with parameters is a case class, a `Product`, which is what it is not,
  so that no printer finds its value.

### Session 61 — 2026-12-18

- **`#text`** (§6), the user's idea: a directive reading a file, a resource or a URL into one
  scalar. Settled with the user:
  - **Built in**, as `#include`, its name fixed: a library's `reference`, read by the program's
    loader (§8), can then count on it, which it cannot on a directive each program registers, the
    reason session 60 gives for fixing the built-in names. A loader that registers `text` itself no
    longer builds, a break before 1.0; the example of `docs/psi/extending.md`, a `Text` directive of
    the program's, takes another.
  - **The name**, the user's, mine weighed against it: `#text` names how the file is read, as
    `#include`, `#yaml` and `#hocon` do; `#file` fights its own parameter, `#file(file: x)`;
    `#raw` would read as Psi's raw strings; `#read` fits every directive that reads; `#contents`,
    the runner-up, names what any of them gives.
  - **The file as it is**, the user's call over my proposal to drop one final line break, the
    POSIX reading of a text file: a final line break is kept, and a password written by `echo`
    keeps it, which `caveats.md` will say. A byte order mark at the start is the one thing
    dropped, the user's call too, made after the first draft kept it: it is how the file is
    encoded, not its text, and a source skips it alike (§3); one past the start stays.
  - Mine, taken: the target as `#include`'s, with no extension looked for; UTF-8 only, binary
    content waiting for a case; no secret of its own, `!#text(…)` as `!#env(…)`.
- **`disableReading`** (§6), raised by me: a loader for input it does not trust disabled
  `#include` by name, and would gain `#text` with the release that adds it. The user's call, a
  switch on the builder over a word in the docs: it disables both names, and every name of the
  kind added later. Mine, written in for review: it also turns off the context's reading for
  every handler, `#yaml` and `#hocon` included, and leaves alone what the program gives the loader
  itself.
- **What follows**: `impl/psi`: `#text` and `disableReading`, the context refusing to read, their
  tests and `LimitsTest`'s matrix (a read counted); `Psi.check` knowing `#text`'s parameters as it
  knows `#include`'s; `@h8io/psi` unchanged, nothing being read there; the docs: `directives.md`,
  `caveats.md` (the final line break), `extending.md` (another example), `api.md` (the switch),
  `editors.md`; the editor plugins: `text` among the directive names they complete.
- **Found in coding it**, mine, in the same PR: the context names what it reads, `nameOf(url)`,
  the URL or `***` where a secret named the target or the source the call stands in, as
  `#include` names a source it reads; `#text` is located and reports by it, where the URL would
  have shown a secret's directory. A target searched for with no extensions, `find(arguments,
  Nil)`, is read as written, where it found nothing. `Psi.check` needs nothing: it runs no
  directive, and knows none's parameters. `#yaml` and `#hocon` named what they read by its URL,
  which a call in a source a secret named showed: the user's call, fixed in the same PR, where it
  is fixed for every handler — what a call standing in such a source builds names no origin, as
  what a call given a secret builds (§11), HOCON's locations being Typesafe Config's, which no
  name reaches; `#yaml` names what it reads by `nameOf` too.

### Session 62 — 2026-12-18

- **`#now`** (§6), the user's idea: the current time in ISO 8601, in the zone given, the local one
  when none is. Settled with the user:
  - **Written with its offset**, the user's call over a local time with none, mine argued: one
    with no offset names two moments in the hour a clock is turned back, and means nothing once
    it leaves the machine.
  - **JVM only for now**, the user's call: Scala.js has no `java.time`, and `scala-java-time` is
    a dependency, which Psi takes none of past `cfg` and `reflect`, with a database of zones that
    would weigh on `@h8io/psi`. Rejected for now: an implementation of its own on `Date` and
    `Intl`, a second one that has to write what the JVM's does byte for byte; it can come when
    asked for, the name being reserved in JavaScript.
  - Mine, taken with these: **built in**, its name fixed, for the reason session 61 gives for
    `#text`; **one moment a load**, the clock read once, so that a run has one time; **three
    digits of milliseconds always**, as `toISOString` writes, where Java's `toString` varies its
    length; no bracketed zone name, which is Java's and not ISO 8601's; `zone` an IANA name, `UTC`,
    `Z` or an offset, an abbreviation and a zone not known an error, `UnknownZone`;
    **`withClock(clock)`** on the builder, without which neither a test nor a program fixes the
    moment; no secret of its own.
  - Raised by me and left to `caveats.md`: the local zone of a container is usually UTC, and a
    time in a file name holds colons, which Windows refuses; a pattern to write it by waits for a
    case.
- **What follows**: `impl/psi`: `#now` on the JVM, the moment taken once a load and handed to
  `Expand` and to the late calls, `withClock`, `UnknownZone`, their tests; `@h8io/psi` unchanged
  but `now` reserved; the docs: `directives.md`, `caveats.md`, `api.md`, `editors.md`; the editor
  plugins: `now` among the directive names they complete.
- **Found in coding it**, mine, in the same PR: what `#now` gives is located at the call with the
  clock behind it, `ClockLocation`, as `#env`'s value has the variable behind it; the clock is read
  as the load's directives are made, once, which is after its sources are read, not before;
  `withClock`, taking a `java.time.Clock`, is the JVM's part of the builder, as reading URLs is the
  JVM's part of the loader. The zone is read as written: `UTC`, `Z` or an offset, `+` or `-` first,
  or a name with a `/`, which every IANA name but those two has; the rest, `EST` and `GMT` among
  them, which the JVM would take, is `UnknownZone`.

### Session 63 — 2026-12-18

- **`#base64`** (§6), the user's idea: as `#text`, but any file, its bytes in Base64 as one scalar.
  Settled with the user:
  - **The name**, mine, taken: `#base64` says how the file reaches the value, as `#text`, `#yaml`
    and `#hocon` do. Rejected: `#text(…, encoding: base64)`, the parameter session 61 left room
    for, which would make `#text`, the file's text as it is, also what is no text, its byte order
    mark rule meaningless there; `#binary` and `#bytes`, which name what the file holds and not
    what the value is.
  - Mine, taken with it: built in, its name fixed, for the reason session 61 gives; the target as
    `#text`'s; the bytes as they are; standard Base64 padded on one line, the URL-safe alphabet and
    MIME's lines waiting for a case; no secret of its own; `disableReading` disabling it, a third
    built-in that reads; JavaScript without it, the name reserved.
  - **The example of `docs/psi/extending.md`**, the `#binary` directive session 61 put there, which
    did what `#base64` now does: the user's pick of the ones I offered, `#hostname`, the host's
    name or its first label, which reads nothing, its lookup given so that a test fixes it.
- **What follows**: `impl/psi`: `#base64`, its tests and `ReadLimitTest` (a read counted); the
  docs: `directives.md`, `api.md`, `editors.md`, `secrets.md`, `extending.md`, the npm README; the
  editor plugins: `base64` among the directive names they complete. Design and code in one PR, the
  user's call.


### Session 64 — 2026-12-18

- **Three findings of an outside review**, reproduced and fixed in one PR, the user's call:
  - A formatter inside a value marked `!`, `!"{$a; t(x)}"`, showed the error its transformer
    gave as the value was built, quoting the argument: `Resolve` hid it only when what the
    formatter was given held a secret. Now a formatter standing there is secret from its start
    (§5), as `errors.md` already said; a transformer refusing its arguments as the source is read
    was hidden already.
  - A late call in a source a secret named, its arguments from outside that source, showed its
    handler's error, and `#hocon`'s quoted the file's URL, under the secret, through its own name
    and Typesafe Config's message. The user's call, over fixing `#hocon` alone: `Expand` hides the
    error of any handler in such a source, early or late, as it hides that of a handler given a
    secret, for a handler of a loader may name what it read as it likes; early ones were hidden
    already, by the `#include` that parsed the source. `#hocon` names the file by
    `DirectiveContext.nameOf` too.
  - `#now` was described as the moment the load started, where the clock is read after the
    sources the loader is given are read. The user's call: what matters is that one load has one
    moment, not which; the description follows the code, and the zone is read once with the
    moment.

### Session 65 — 2026-12-21

- **`key [ … ]` with no `:`, rejected.** The user asked why the block form exists for `{` and not
  for `[`. `key [ … ]` would be `key: [ … ]` as `key { … }` is `key: { … }`, with nothing new in
  merging, but `key[…]` touching reads as an address, the index `Id.path` writes and paths take
  (§9): `servers[0] { … }` would be `servers: [0]` and an error at the `{`, and `ports[8080]`
  silently `ports: [8080]`. My proposal, a space required before the `[` and `key[` an error with
  a hint, the user declined too: the form without `:` would confuse. A sequence after a key keeps
  its `:`, and a `[` touching a key stays free for an address.
- **Assigning by index**, `a[0]: x`, which came up there, the user liked: recorded as open (§13
  item 18), nothing decided.

### Session 66 — 2026-12-22

- **Compatibility of the errors after 1.0** ("Towards 1.0", item 4; §11, §12). My proposal, the
  user agreeing: `PsiError` is unsealed, and what is promised of an error is its `location`,
  `message` and `hint`, the texts still no contract. A new error, or a field added to one, is then
  no 2.0. This takes back session 22's "types and fields are": the errors stay case classes, to be
  matched on and compared, with no promise about them. The cost: the compiler no longer asks a
  match on `PsiError` to be exhaustive. Not taken: the errors no longer case classes, which would
  lose matching and the equality that reports an error once (§6).
- **What follows**: MiMa ("Towards 1.0", item 5) has to leave out the errors' classes, though not
  the traits.
- **The same for the other sealed errors**, my proposal, the user agreeing: `IncludeError`,
  `TextError`, `LaunchError` and `NowError`, promising `message` and `hint` as `DirectiveError`
  does, and `PsiBuildError`, which had no member and gets a `message`. `@h8io/psi` wrote those
  texts itself, in a match that a new error would have broken; it takes them from the error now, so
  they name the limits in words, not by its options. Its `kind`, the name of an error's class, is
  no contract either: which kinds there are may change.
- **What 1.0 promises for, and what besides the API** ("Towards 1.0", items 6 and 7; §12). My
  proposals, the user agreeing:
  - Every artifact on Maven Central is held to it, `cfg-hocon` too, but on trusted input only, its
    missing depth limit being known (§13 item 10); `cfg-psi-hocon`, which reads through it,
    likewise. `@h8io/psi` follows semantic versioning with no automatic check.
  - `Render`: reading back is promised, as its test on random trees holds it to, and the text is
    not, so that it may be written better. Secrets do not read back, by design (§5). The depth
    limit has to be no lower than the one the tree was loaded under, or the text may be refused.
  - The default limits only go up: lowering one refuses a file that loaded. Raising the depth
    costs stack, so a program on a small one sets its own.
  - `Psi.check` may report other errors, more or fewer, as recovery gets better.
- **Files stay compatible from 1.0 on** (§12), which "Towards 1.0" took for granted and nothing
  said. My proposal, the user agreeing, with what follows from it: a name built in after 1.0 would
  fail, as `DuplicateDirective`, a loader whose program had registered it, so the program's goes
  before it. The names fixed at 1.0 stay fixed, for session 60's reasons; a later one can be the
  program's, so a reader of a file who does not have the loader cannot tell which it is, the cost
  taken. Nothing to code until the first such name.
- **Scala 3 in earnest** ("Towards 1.0", item 3; §12). The user's call, over my proposal to leave
  the public types alone: on Scala 3 the API is Scala 3's own, before 1.0. What that comes to, my
  findings, the user agreeing:
  - The package objects go: `Node`, `Decoder` and `Encoder` are top-level definitions on Scala 3. A
    program's source stays as it is, the binary does not, hence before 1.0. 2.13 stays, with
    sources of its own for these.
  - No public type becomes an `enum`. `Id`: a case without parameters has no type of its own, so
    `Node.IMap[Id.Root]` would not compile, and `val k = Id.Key("a", Id.Root)` would be an `Id`, no
    `Id.Key`; both tried on 3.9.0. `Node`: the loaders implement `IMap` and `ISeq`, and an `enum`
    is closed. `IScalar`: `Secret` is no `Product` on purpose. The errors: open since this session.
    `PsiLocation` could be one, its cases losing their types for nothing gained; `Fragment` is
    opaque to a program.
  - The internals take no `enum` while 2.13 is built, which has none: `Token`, `AST` and `Tree` would
    each be kept twice and changed twice with the format, a program gaining nothing. `extension`
    methods and `derives` only add, and come where they give a program on Scala 3 something.
  - `Node`, `Decoder` and `Encoder` stand in an `aliases.scala` of their own, in lower case as it
    holds no object of that name. The file's name is part of what a program compiles to: with the
    file renamed, code using a library built before no longer compiled. Nor can `type Node` stand in
    `Node.scala`: `object Node` goes into `Node$package` with it, and Java loses `Node.IMap`. Both
    tried on 3.9.0.
  - What was private in the package objects goes into private objects, shared by both versions, so
    that `cfg-yaml` and `cfg-hocon`, with nothing public there, have no package object on either.
- **MiMa and tasty-mima right after 1.0.0** ("Towards 1.0", item 5), the user's call: there is
  nothing to compare with before it. They come before any other change of the 1.x, so that 1.0.1 is
  checked already.

### Session 67 — 2026-12-29

- **What an error may quote near a secret** (§5, §11), after an external review. Found: inside a
  value marked `!`, a key was quoted, `!{ "hunter2" }` or `!{ hunter2! : 1 }`, and so was a word
  where a `:` was missing, and the markers of a block, `!"""007`. Keys are left visible in the tree
  (session 60), but what is read as a key in a broken source may be the secret itself: all of these
  show `***`, and a wrong marker is `InvalidMarker`, which names none.
- **The tail of a secret**, my proposal, the user's call: `password: !"p@ss"word"`, a quote not
  escaped, ends the value at the second quote, and the error quoted `word"`, the rest of the
  password. Nothing is quoted from the end of a value marked `!` to the end of that line, past a `,`
  too, which the password may hold as well. The cost: an error in another field on the same line,
  `{ a: !"x", b: c d }`, tells its place and not the word. A block below a `!` ends with its last
  line and has no tail.
- **Names stay named**: an unknown directive, transformer or argument, and a path that finds
  nothing, inside a secret or after it. Without the name the error could not be fixed.

### Session 68 — 2026-12-29

- **A `:=` in what a late call gives** (§6, §7), found by an external review: `db: #include(file: $f)`
  over an earlier `db` kept the fields a `:=` in the included file was to replace, where
  `db: #include(file: x.psi)` dropped them. A bug, §6 placing what a late call gives as an early
  call's: its map was built before it was merged, and the operators were gone by then. Its fields
  are now merged as written, as those of a block over a substitution are (session 36).

### Session 69 — 2026-12-29

- **A `:=` in what a call injected after a key gives** (§7, §9): `db: #include(…)*` over an earlier
  `db`, early and late, kept what a `:=` in the included file was to replace, where
  `db: #include(…)` and `db { #include(…)* }` dropped it. My proposal, the user agreeing: it
  replaces there too, as §7 says of an included file, so that a `*` does not change what the
  operators in the file mean. `db: $x*` is untouched: what a substitution finds is a map as it ends
  up, with no operators left in it.

### Session 70 — 2026-12-29

A review of the marks `!` found cases where one hid too little or too much; the rules stand, and the
code now follows them everywhere. The user asked for them in one change.

- **Too little.** A syntax error in a call or an injection marked among fields, `!#d(…)*`, quoted its
  arguments: it hides them now, and the rest of its line, as in value position (§11, session 67). A
  formatter in an argument of a marked call, `!#d("{$x; f}")`, was reported with its own error: an
  argument inside a marked value is a secret (§5), so it is named alone. A secret an early
  `a: #include(…)*` gave was replaced unmarked with no error, where `a: #include(…)` had one (§7);
  what a late call gives stays unchecked, as session 60 has it. The views of a map and a sequence
  were case classes, and so `Product`s holding the text of the secrets (§5).
- **Too much.** `a: !#prop(db)`, an early call giving a map, hid what stood at `a` before it as well:
  only what it gives is marked. And `a: !#include($f)`, or either with a `*`, reported a cycle where
  one field of what it gives referred to another, `$a.x`: a lookup through a mark goes a segment at a
  time, as through what is not marked, and hides what it finds.
- **An argument takes no `*` after a `!` either**: `#d(!$m*)` went through where `#d($m*)` is an
  error (§6).

### Session 71 — 2026-12-29

- **An early call that gives nothing does what `$?x` finding nothing does** (§6, §7). `a := #env(NO,
  optional: true)` kept an earlier `a`, and `a.b: #env(NO, optional: true)` made no `a`, where the
  same calls late, and `$?x`, drop the one and make the other as `{}`: an early call dropped its
  field before the merge. I first proposed that the late call follow the early one, and took it
  back: §6 has a call do what a substitution standing there does, and §7 has nothing before a `:=`
  survive. The user agreed. A default for a value that may be missing is written with `:`.
- It stays early: such a field in an argument does not make the call it is given to late.

### Session 72 — 2027-01-01

An external review, each finding reproduced; the rules stand, and the code now follows them.

- **A secret an early call gave within a string**, `"{#env(X, default: !'s')}"`, formatted or not, was replaced
  unmarked with no error (§7), where the call alone had one. Such a string is now marked as the call alone is, so it
  also replaces a secret.
- **A relative path past the root in what a late call gives** was an error only when it was resolved, and passed when
  something replaced it, where an early call's always was (§6): what a late call gives is checked as it is put.
- **A late call reports every required argument left out**, not the first alone.
- **An early call that gives nothing holds the place of its key** (§7), as `$?x` finding nothing does: with `a: 1`,
  `b: 2`, `a := #env(NO, optional: true)` and `a: 3`, `a` comes first.
- **In `impl/yaml`** a key repeated in one mapping took the place of its last occurrence, its tests holding that; it
  takes the first's, as over sources and as here, the user agreeing to one rule. Its `toString` wrote a tag with a `!` or a `,` after the first `!` so that it read back
  as another or not at all.
- **In JavaScript** the arguments given to a handler are an object with no prototype: one left out and named
  `toString` was the function of `Object.prototype`.

### Session 73 — 2027-01-02

An external review again, each finding reproduced; the rules stand, and the code now follows them.

- **A doc comment on the first line of a block** (§4): the block's width was taken from the field after it, where every
  other line starts at the comment. `a:⏎  /** d */ b: 1` was refused, and with no indent, `a:⏎/** d */ b: 1`, it gave
  an empty `a` with no error.
- **The tail of a secret** (§11, session 67) was told by where the token being read starts. In a string holding a call
  given a secret, `"{#d(!'p')}\q"`, the rest of the string was quoted; and a comment that starts after a secret hid the
  characters refused on its later lines. An error is now hidden by its own place, and in a block that starts in the
  tail on every line of it, which the secret may hold.
- **A fragment used again deeper** (§11) was measured without the arguments of its late calls and without what the
  formatters in its strings are given, and went past the depth limit; far enough past it, with no substitution being
  followed, the load gave a tree not resolved, which threw when read. Both are measured now, a late call a level, its
  arguments below it, as where it is written. Nor were those nodes counted on the uses after the first: under a limit
  of 400, 50 uses of a source with a call of 1 000 arguments resolved 50 000 nodes. They count now, at the user's word.
- **In JavaScript** what `tagged` and `secret` make is frozen: one made to hold itself hung the load or overflowed the
  stack, and a tag set to a number went past its check. What `secret` holds many times is hidden once, and a node a
  transformer gives may hold no more nodes than the node limit, or the transformer fails: nodes that share their parts
  took time and memory exponential in their depth. Each is measured alone, what a transformer builds still not being
  counted against the load (§11).
