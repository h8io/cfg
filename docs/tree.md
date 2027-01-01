# The tree

Every loader gives the same thing: the root of a tree, a `Node.IMap[Id.Root]`. This page is how a program reads it,
whichever loader built it.

## Nodes

A node is one of five, all in `h8io.cfg.Node`:

| Node | What it is |
|---|---|
| `IMap` | a map, its children looked up by key |
| `ISeq` | a sequence, its children looked up by index |
| `IScalar` | a value, always a string: converting it is up to whoever reads it; an `IScalar.Plain`, or an `IScalar.Secret` for a value marked [secret](#secrets) |
| `INull` | an explicit null written in the source |
| `INone` | a key or an index that is not there |

Every node has an `id`, its [path](#paths), and a `location`, where to look in the source. The first four, `ISome`, are
in the source: their location is their own, and each has a `tag`. `INone` is not, and its location is that of the map or
the sequence it is missing from. Neither `INull` nor `INone` is an error in itself: whether a value may be null or left out
is for the program to say, in an [error](#errors) of its own.

Each type is parameterised by the `Id` of its position, `Node.IMap[Id.Root]` for the root and `INode[Id.Key]` for what a
map gives; `Node` is an `INode` of any `Id`, and `Node.Map`, `Node.Scalar` and the others are the types of any `Id`,
`Node.Scalar.Plain` and `Node.Scalar.Secret` those of the two kinds of scalar.

## Paths

An `Id` is a node's path: `Id.Root`, the top of the tree; `Id.Key(key, parent)`, a field of a map; or
`Id.Index(index, parent)`, an element of a sequence. Its `path` is the path written out, `server.hosts[0]`, a key that
is not a letter or `_` followed by letters, digits, `_` and `-` in backticks, as Psi writes it:
``spark.`executor.memory` ``.

A container builds a child's `Id` from its own, so a node it gives, missing or not, always sits directly below it.

## Reading a file

Take `app.yaml`:

```yaml
server:
  host: localhost
  port: 8080
```

```scala mdoc:invisible
// Writes the file above where the examples below can read it as `url`
val url = {
  val file = java.nio.file.Files.createTempFile("app", ".yaml")
  java.nio.file.Files.write(file, "server:\n  host: localhost\n  port: 8080\n".getBytes("UTF-8"))
  file.toUri.toURL
}
```

A loader takes any number of URLs and overlays them in order, the last one winning; `url` points at the file:

```scala mdoc:silent
import h8io.cfg.Node
import h8io.cfg.impl.yaml.YAML

val cfg = YAML(url)
```

A map is looked up by key and a sequence by index. What comes back is a node like any other, and so is a key that is
not there:

```scala mdoc:silent
def show(node: Node): String =
  node match {
    case scalar: Node.IScalar[?] => s"${scalar.id.path} = ${scalar.value}"
    case nul: Node.INull[?] => s"${nul.id.path} is null"
    case none: Node.INone[?] => s"${none.id.path} is missing from the container at ${none.location.description}"
    case map: Node.IMap[?] => s"${map.id.path} is a map of ${map.size.toString}"
    case seq: Node.ISeq[?] => s"${seq.id.path} is a sequence of ${seq.size.toString}"
  }

val server = cfg("server") match {
  case map: Node.IMap[?] => map
  case other => sys.error(s"${other.id.path} is not a map")
}
```

```scala mdoc
show(server)
show(server("port"))
show(server("secure"))
```

A map and a sequence are also `Iterable`s of their children, those that are there, and `map - key` is a map without
the key.

## Tags

A tag is a name the author gave a value for the program that reads it: `@duration` in Psi, `!duration` in YAML. `tag`
is a `Tag`, its `name` without the syntax that marks it, so both give the name `duration`, and its `location` where
the tag was written, which a program refusing the tag points at. That is not always where the value is: a tag goes on
the line above its value, or comes from an earlier definition of a map merged with a later one. Nothing is inferred: a
tag is there only when one was written, and a value has one at most. HOCON has none, so its loader always gives
`None`.

A tag converts nothing either. What `@duration` means is up to the program.

## Secrets

A value the source marks secret, a password or a token, is an `IScalar.Secret`: read as any scalar, by its `value`, and
matched as any, `case s: Node.IScalar[?]` or `Node.IScalar(id, tag, value, location)`, but shown to nothing that writes
the tree out. Its `toString` writes `***` for the value, and so does a map or a sequence holding it, and it is no
`Product`, so that a printer going through a case class's fields does not find it either. A program does not need to
know a scalar is one; its class is for the loaders, and a handler building one. Psi marks one with `!`
([secrets](psi/secrets.md)); YAML and HOCON have no spelling for it.

## Locations

Every `ISome` has a `location`, whose `description` names the source, line and column it was read from, for error
messages that point back into the source:

```scala mdoc
server("port") match {
  case port: Node.IScalar[?] => port.location.description.replaceAll(".*/", "")
  case other => show(other)
}
```

How a location reads is the loader's: YAML's is the file, line and column, HOCON's whatever Typesafe Config says, and
Psi's tells a value a substitution put somewhere apart from where it came from (see [Psi: loading](psi/api.md)).

## Errors

`CfgError` is the trait of every error about a configuration, raised while loading it or by whatever reads it, and
`NodeError` one about a node, which it carries. A program that reads the tree can make its own errors these, so that
whatever reports them knows the path and the place in the source.

Reading a tree as the program's own types, numbers and case classes, is [Decoding](decoder.md).
