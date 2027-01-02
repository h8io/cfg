# @h8io/psi

Ψ (Psi) for JavaScript: a configuration format with deep merge, substitutions, directives and tags, which reports every
error it finds rather than stopping at the first. The format is described in the guide, <https://cfg.h8.io/psi/>.

```js
import { parse, parseNode, check, loader, PsiErrors } from "@h8io/psi";

parse("app.psi", "server { host: localhost, port: 8080 }");
// { server: { host: "localhost", port: "8080" } }
```

- **Everything is a string.** Psi types nothing: `port: 8080` loads as `"8080"`, and the program reads it as what it
  expects.
- **`parse`** gives plain JavaScript, tags dropped. **`parseNode`** gives nodes: `kind`, `tag` (its `name` and the
  `location` it was written at), `location`, `path`, and the keys of a map in the order they first appeared, which a
  plain object loses for a key such as `"1"`.
- **Errors are collected.** A load throws `PsiErrors`: `message` is the whole report, `errors` each error with its
  `kind`, `source`, `line`, `column`, `message` and `hint`. **`check`** gives the errors of the syntax alone, for an
  editor: it runs no directive and resolves no substitution, but each transformer's `apply` is called with its
  arguments, as reading a source calls it, so that what it refuses is reported; the function it gives is not.
- **Secrets.** A value written `!"…"` is a secret: its node says `secret: true`, and its `toString`, the tree's too,
  writes it `!"***"`, as errors quote none. `value`, `toJS()` and **`parse`** give it in the clear, nothing marking a
  string in JavaScript: log a node, never the plain value.
- **Nothing is read.** A source is given as text; there is no `#include`, `#text` or `#base64`, and their names are reserved, so
  that a source means the same on the JVM. Nor is there `#now`, its name reserved too. `#prop` and `#env` read the `properties` and `environment` given to `loader`, nothing by
  default.

## A loader of its own

```js
const load = loader({
  environment: { HOME: "/home/app" },
  directives: {
    // #version() gives a map
    version: { parameters: [], apply: () => ({ major: 1, minor: 2 }) },
  },
  transformers: {
    count: { parameters: [], apply: () => (node) => String(node.kind === "seq" ? node.length : 1) },
    upper: { from: "string", apply: () => (text) => text.toUpperCase() },
  },
  depthLimit: 64,
});
```

A directive is given its arguments as nodes, by parameter name: a scalar, `null`, a map or a sequence, each with its
tag and location, `node.value` the text of a scalar and `node.toJS()` any of them as plain JavaScript. A call with a
substitution among its arguments is made once substitutions are resolved, and given what they found. A transformer is
given its as strings, literals being all it takes.

A formatter, `"{$hosts; count}"`, is a chain of transformers linked by `~>`, each given what the one before gave: a
transformer takes a node, or a string with `from: "string"`, a scalar's text where it starts the chain
(`"{$name; upper}"`), and gives a string, or with `to: "node"` a value as a directive gives one; the chain ends in a
string, `"{$hosts; count ~> upper}"`. A block takes a formatter after its markers and a `;`, `"""<; upper`, the chain
given the block's value.

A handler fails by throwing `HandlerError(message, hint)`, reported where it was called; anything else it throws goes on
out of the load. A directive gives a value — strings, numbers, booleans, `null`, arrays, objects, nodes, or
`tagged(tag, value)` or `secret(value)`, its every scalar a secret — a source parsed by `context.parse(name, text)`, or
`undefined` for nothing at all. What a directive gives is a secret anyway when an argument held one. An object
written `{ value: "…" }` by hand is a map, its scalars in the clear: a secret is what `secret` made. What `tagged` and
`secret` make is frozen. A node a transformer gives may hold no more nodes than `nodeLimit`. A handler may be an object
of a class, its methods and fields inherited too.
