# Psi: errors and limits

```scala mdoc:invisible
import h8io.cfg.pages.Example
```

A load reports every error it can find without guessing, each with where it is, what was found and, often, what to do
about it:

```scala mdoc:passthrough
Example.psi("""
server {
  host = localhost
  port: 8080 timeout: 5s
}
name: my service
url: "jdbc:{$db.host}"
""")
```

Errors in the syntax come first. Substitutions are resolved only when there are none, so that a field the syntax lost
is not reported as missing: `{$db.host}` above is reported once the rest is fixed.

## Secrets

An error quotes no text of a value marked `!`, from the `!` to the end of the value, nor of what stands after it on the
line it ends on, which is the rest of the secret when a quote in it is not escaped, `!"p@ss"word"`: it shows `***`, for
a key as for a value, and a character refused there, a control, invisible or foreign one, is named by its kind alone.
The names a value uses, a directive's, a transformer's, an argument's or a path, are named still. A directive, a transformer, or a default
decoder or encoder that fails when given a secret, or standing inside a value marked `!`, is reported by its name and
place, `FailedOnSecret`, without its own message, which may quote what it was given; so are the errors of a source a
directive parses when given one, and those of a directive in a source read where a secret names it. To see that error, give it a value not marked secret ([secrets](secrets.md)).

```scala mdoc:passthrough
Example.psi("""
a: !"p@ss\qword"
b: ![x y]
""")
```

## Limits

A tree loaded is at most 128 levels deep, counting each block and sequence, in brackets or by indentation, and each key
after a dot; a source a directive such as `#include` reads starts a level below the call, among fields too. Resolving a
substitution goes at most 128 steps, each a level descended or a substitution followed, a substitution used again
counting as deep as it went the first time. So a chain of substitutions goes 128 links, whatever order its keys are
written in. Resolving substitutions adds at most 1 000 000 nodes, those grafts copy and those a directive such as
`#yaml` brings, every use of a YAML alias counted, and 10 000 000 characters, those of the scalars concatenations and
`join` build; a source's own size is not limited. Reading the sources of a load takes at most 10 000 000 bytes, every
read counted, and 60 seconds; an HTTP connection is cut when the time is gone, and on any other a wait already begun
runs its course, but a read that ends past the time fails all the same. Past any of these limits, the load reports an
error. A program can [set another limit](api.md#building-a-loader).
