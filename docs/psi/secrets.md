# Psi: secrets

```scala mdoc:invisible
import h8io.cfg.pages.Example
```

A configuration that holds a password ends up in a log sooner or later: a program that fails to read it prints the
tree, or a node, or an error quoting it. A value marked **secret** is never written out: the tree, a node and every
error show `***` for it, while the program that reads it still gets its text.

## Marking a value

`!` written right before a value marks it secret: `password: !"p@ssW0rd"`. It marks what is not a bare word — a quoted
string of any kind, a substitution, a call, a block or a sequence — and `!` before a bare word is text, so that
`!hunter2` is the string `!hunter2`. A tag is written before it, `@pg !"…"`. Written last on a line, `key: !` or
`- !`, it marks the block below.

```scala mdoc:passthrough
Example.psi("""
db.password: !"p@ssW0rd"
token: !'raw\text'
plain: !hunter2
api: !
  key: k-123
  hosts: [a, b]
""")
```

A block or a sequence marked secret makes every scalar in it a secret: its keys, its length and its nulls stay as
written, and so does any field later merged in unmarked.

## A secret spreads

What is made of a secret is one, wherever it goes: a substitution that takes it, a string it is part of (the whole
string), a formatter it is given to, and whatever a directive gives when any of its arguments held one, since a handler
may give an argument back. `#env` and `#prop` mark nothing of their own: `HOME` is no secret, and the file says what
is, `password: !#env(DB_PASSWORD)`.

```scala mdoc:passthrough
Example.psi("""
db { user: app, password: !"p@ss" }
url: "jdbc:postgresql://{$db.user}:{$db.password}@host/app"
copy: $db
""")
```

## A secret stays one

Once a key holds a secret, every later definition of it is written with `!`, or is `null`; anything else is an error,
in the same source or in one loaded after it, so that an application cannot drop the mark a reference set by setting
the real password plainly:

```scala mdoc:passthrough
Example.psi("""
db.password: !"changeme"
db.password: "real"
""")
```

```scala mdoc:passthrough
Example.psi("""
db.password: !"changeme"
db.password: !"real"
cache.password: !"x"
cache.password: null
""")
```

Maps merge key by key, so a field added beside a secret is not one. A value replacing a map, a sequence or anything
after `:=` that holds a secret anywhere is marked too, even when it drops the secret. What is checked is what is
written: see [Caveats](caveats.md#a-secret-taken-by-a-substitution-is-not-checked-when-replaced).

## Where it is hidden

- **The tree** writes a secret `!"***"`, its `toString` and every node's; a secret scalar's own `toString` shows
  `***` for its text. Nothing writes a tree out with its secrets.
- **Errors** quote no text of a value marked `!`, or of a call injected with one, `!#prop(db)*`, nor of what follows
  it on its line, where a quote not escaped leaves
  the rest of a password, a character refused there is named by its kind alone, and a handler,
  a transformer, or a default decoder or encoder that fails when given a secret, or standing inside a value marked
  `!`, is reported by its name and place only, its message being free to quote what it was given:
  [Errors](errors.md#secrets).
- **A source read where a secret names it**, `#include(url: !"https://u:token@host/app.psi")`, is named `***` in the
  location of every node it gives and every error found in it, and so is what it reads in turn, `#text`, `#base64`,
  `#yaml` and `#hocon` included, and a directive that fails there, early or late, is reported by its name and place
  only, as one given a secret. A directive given a secret, or standing inside a value marked `!` or in such a source, names no
  origin for what it builds either: `#env(!"DB_PASSWORD")`
  gives a value located `(#env from ***)`, the variable's name hidden as well.

A program reads a secret as any scalar, `Node.IScalar(_, _, value, _)` matching it, and does not need to know it is one:
[Loading](api.md#secrets). In JavaScript, `parse` gives plain strings, which mark nothing: a program logs nodes, never
the plain values.
