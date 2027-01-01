# Psi: caveats

What is easy to get wrong, each with the page that has the rule.

```scala mdoc:invisible
import h8io.cfg.pages.Example
```

## Whitespace does not separate

Fields on one line, and elements in `[…]`, are separated by `,` ([syntax](syntax.md)):

```scala mdoc:passthrough
Example.psi("""
server { host: localhost port: 8080 }
hosts: [a b]
""")
```

## Nothing is typed

`null`, unquoted, is the one reserved word. `true`, `007` and `1e5` are strings, kept as written, and so is `"null"`
quoted ([syntax](syntax.md)). Reading them is the program's business.

## `#` is not a comment

A comment is `//` or `/* … */`. `#` starts a [directive](directives.md):

```scala mdoc:passthrough
Example.psi("""
port: 8080 # the default
""")
```

## An unquoted `$` is a substitution

Outside quotes `$` always opens a [substitution](substitutions.md), and a path takes all it can: `$name.txt` is the
path `name.txt`, not `name` and the text `.txt`. A path that has to end there is written in quotes, where the braces
end it, `"{$name}.txt"`, and where a `$` alone is text:

```scala mdoc:passthrough
Example.psi("""
name: report
file: "{$name}.txt"
price: "$5"
""")
```

## `${…}` in quotes is text

In quotes only `{$` substitutes: `"${HOME}/bin"`, as a shell, Spring or HOCON writes it, is the text `${HOME}/bin`,
with no error. A value written for HOCON loads with the text where a value was meant. Outside quotes `${…}` is an
error, which says to drop the braces.

```scala mdoc:passthrough
Example.psi("""
home: /home/app
shell: "${home}/bin"
psi: "{$home}/bin"
""")
```

## `{#` in quotes is a call

In `"…"` and `"""…"""`, `{$` opens a substitution and `{#` a [call](directives.md#in-a-string), so a Mustache,
Handlebars or Jinja template there, with its `{{#if}}` and `{# … #}`, is read as calls. Write a template in
`'''…'''`, which substitutes nothing, or each `{#` as `\{#`:

```scala mdoc:passthrough
Example.psi("""
raw: '''
  {{#items}}{{name}}{{/items}}
  '''
escaped: "{\{#items}}{{name}}{{/items}}"
""")
```

## A substitution makes a call late

A call with a substitution among its arguments is made once everything has merged, as a
[late call](directives.md#arguments): what it gives is placed then, a lookup through it waits for it, and its errors come
after every error of syntax. It cannot stand among the fields of the root, where it would build the tree it refers to;
call it in a block. Its handler is given what a substitution finds, a map or a sequence as well as a scalar, and one
that takes text reports the rest:

```scala mdoc:passthrough
Example.psi("""
hosts: [a, b]
home: #env($hosts)
""")
```

## An optional substitution in a string can vanish

`$?path` with nothing at `path` is left out: a field disappears, and an element is dropped. Inside a string it is
empty, so that `"jdbc:{$?db.host}/orders"` silently loses its host, and a value in quotes is never left out:
`a: "{$?b}"` is `""` when `b` is missing, where `a: $?b` leaves `a` out. `{$?path; join(",")}` is no different: with
nothing at `path` no formatter is called, and the string is empty.

## A := drops what stood there, even for nothing

`:=` drops what its key held whatever comes after it, so with nothing at `path`, `a := $?path` leaves no `a`, and so
does `a := #env(NAME, optional: true)` with `NAME` not set. To keep a default, write `:`:

```scala mdoc:passthrough
Example.psi("""
port: 1
port: $?missing
host: a
host := $?missing
""")
```

A key with dots makes the maps on its way even when its value is left out: `a.b: $?missing` gives `a: {}`.

## A replacing value brings its own tag only

Merged maps keep a tag, but a value that replaces another does not inherit one ([merging](merging.md)):

```scala mdoc:passthrough
Example.psi("""
timeout: @duration 5s
timeout: 10s
""")
```

## A value has one tag

A value carries one tag at most, so tags never add up: `@a @b x` is an error, and maps merged keep the later's tag,
not both. Two sources that tag one map differently leave it with the tag of the source loaded last
([merging](merging.md)):

```scala mdoc:passthrough
Example.psi("""
pool: @pooled { max: 10 }
pool: @readonly { min: 1 }
""")
```

## `!` before a bare word is text

`!` marks a value secret only before one that is not a bare word: `!hunter2` is the string `!hunter2`, shown as it
is. A password is quoted to be marked, `!"hunter2"` ([secrets](secrets.md)):

```scala mdoc:passthrough
Example.psi("""
a: !hunter2
b: !"hunter2"
""")
```

## A secret taken by a substitution is not checked when replaced

A secret stays one: replacing it takes a value marked `!` ([secrets](secrets.md#a-secret-stays-one)). What is checked
is what is written, so a key that holds a secret only through a substitution, `a: $pw`, and is then replaced outright,
`a: "y"`, is not checked: the value replaced is dropped as the sources merge, before any substitution is resolved. The
`!` that counts stands where the secret was taken from.

```scala mdoc:passthrough
Example.psi("""
pw: !"p@ss"
a: $pw
a: "y"
""")
```

## A key written twice merges

`:` merges a map into the one before it, so keys an earlier definition gave stay. `:=` replaces, and is the one way
to drop them ([merging](merging.md)).

## A path with no dot starts at the root

`$path` is looked for from the root of the whole tree, never from the block it stands in: a block refers to a key
beside it with a dot, `$.old`, or by the full path, `$config.old`, not `$old` ([paths](substitutions.md#paths)).
Nothing is searched for up the tree.

```scala mdoc:passthrough
Example.psi("""
config {
  old { user: app }
  new: $config.old
  beside: $.old
  wrong: $old
}
""")
```

The same holds in a source read by `#include`: a path in it starts at the root of the tree it is included into, not
at the block the `#include` stands in, where HOCON would look first. A source that refers to its own keys writes them
with a dot, `$.x`, which starts where it is included.

## An index counts the elements an injection brings in

Below an element of a sequence, `$.x` finds its own element wherever it ends up. An index counts the elements of the
sequence as it ends up: `$..[1]` below is `b`, the second of them, and not the second written. But the path a relative
one is told by, in an error or as the position of the node a formatter is given, has the element where it is written,
`s[1].x` for the `$.x` below, not where it stands once loaded, `s[2]`: knowing that would wait for the injections before
it.

```scala mdoc:passthrough
Example.psi("""
prefix: [a, b]
s: [$prefix*, { y: $.x }]
""")
```

```scala mdoc:passthrough
Example.psi("""
prefix: [a, b]
s: [$prefix*, c, { y: $..[1] }]
""")
```

## Substitutions see the end

A substitution is resolved once every source is merged, so it refers to a value as the last source left it, not as it
stood where the substitution is written ([substitutions](substitutions.md)):

```scala mdoc:passthrough
Example.psi("""
host: localhost
url: "http://{$host}/"
host: example.com
""")
```

## An index from the end needs the whole sequence

`$s[-1]` is the last element of `s` once every source is merged, and a key written twice replaces a sequence, never
appends to it: of two sources each setting `hosts`, it is the last one's last host. A sequence gathered from several
is written with injections, `[$a.hosts*, $b.hosts*]`. Counting from the end needs to know how many elements there are, so an
injection, which may put any number of them, cannot count from the end of its own sequence, and nor can an optional
substitution ([substitutions](substitutions.md)):

```scala mdoc:passthrough
Example.psi("""
hosts: [db1, db2]
hosts: [db3]
last: $hosts[-1]
""")
```

```scala mdoc:passthrough
Example.psi("""
base: [db1, db2]
site: [db3]
hosts: [$base*, $site*]
last: $hosts[-1]
""")
```

```scala mdoc:passthrough
Example.psi("""
all: [x, $all[-1]*]
""")
```

## A second injection below a key makes a map

Below a key, one injection alone is the key's value, `a:⏎  $s*` meaning `a: $s*`, and takes a map or a sequence. A
second line makes the block a map, a line with no `- ` being a field's place, so each injection then has to find a
map ([injections](substitutions.md#injections)). A line added below one that worked can break it; a sequence of
several is written with dashes, `- $s*` on each line:

```scala mdoc:passthrough
Example.psi("""
s: [a, b]
m { x: 1 }
one:
  $s*
two:
  $s*
  $m*
""")
```

## A field added below a substitution drops its tag

A substitution alone below a key is the key's value, and brings the tag of what it finds, as `key: $b` does. With a
field below it, it has to be an [injection](substitutions.md#injections), `$b*`, which brings the fields and no tag.
The fields come out the same either way; the tag stays only when the field is merged in from elsewhere:

```scala mdoc:passthrough
Example.psi("""
b: @t { y: 1 }
value:
  $b
merged:
  $b
merged.x: 1
injected:
  $b*
  x: 1
""")
```

To keep the tag, write it again, `injected: @t`, or merge the field in rather than write it below.

## A `*` after a substitution marks it

`$prefix*`, a whole value, is an [injection](substitutions.md#injections), not the text of `prefix` followed by `*`,
and in a longer value, `$dir*.log`, it is an error. A glob or any other text with a `*` right after a substitution is
written in quotes, where the braces end the path before it:

```scala mdoc:passthrough
Example.psi("""
dir: /var/log
logs: $dir*.log
""")
```

```scala mdoc:passthrough
Example.psi("""
dir: /var/log
logs: "{$dir}/*.log"
prefix: app
pattern: "{$prefix}*"
""")
```

## A formatter needs quotes

`{$path; name(…)}` formats only in quotes ([formatters](substitutions.md#formatters)). Outside them, `$hosts` is a
substitution and `;join(-)` text after it, a concatenation, and the error says that a sequence is no part of a
string, with no word of a formatter:

```scala mdoc:passthrough
Example.psi("""
hosts: [a, b]
bare: $hosts;join(-)
""")
```

In quotes, `$hosts` with no braces is text, and the value is taken as written:

```scala mdoc:passthrough
Example.psi("""
hosts: [a, b]
quoted: "$hosts; join(-)"
""")
```

## A formatter gives a string, and no tag

A formatted substitution is part of a string, never the fields or elements of what it finds: marked with a `*`,
`{$hosts*; join(",")}`, it is an error. Nor does the string keep the node's tag, as `$path` does: it has only the one
written before it:

```scala mdoc:passthrough
Example.psi("""
hosts: @hosts [a, b]
copy: $hosts
joined: "{$hosts; join(",")}"
tagged: @csv "{$hosts; join(",")}"
""")
```

## An empty block is written

`key:` at the end of a line needs something deeper below it; an empty block is `{}` or `[]`
([indentation](syntax.md#indentation)).

## `#hocon` reads one file

With no extension, `#hocon(file: app)` reads the first of `app.conf`, `app.json` and `app.properties` it finds, and
only that one ([importing](directives.md#importing-yaml-and-hocon)). Typesafe Config's own `include "app"` merges every
one of them, `.conf` over `.json` over `.properties`. To have that, write one `#hocon` for each, with its extension, in
that order from `.properties` to `.conf`, so that the later wins, and `optional: true` on those that may be missing.

## `#hocon` keeps no order of keys

Psi keeps keys in the order they first appear in ([merging](merging.md)), and `#yaml` the order of its file, a key
repeated in one mapping standing where it was written last. Typesafe Config keeps none, so the keys `#hocon` adds come in an order the file does not fix, and a program that goes through them in order,
or a map written back, may see them in another. Keys a source defined before the import keep their places.

## `#text` keeps the final line break

`#text` gives a file's text as it is ([a file as a value](directives.md#a-file-as-a-value)), and `echo s3cr3t >
db_password` writes `s3cr3t` and a line break: the password read is seven characters, and a login with it fails with
nothing to show why. Write the file with none, `printf %s s3cr3t > db_password`, as Kubernetes writes the keys of a
secret, or drop it with a transformer of the program's in a string, `"{#text(file: db_password); trim}"`, `trim`
being registered with [`withTransformer`](extending.md); none is built in.

## The local zone of a container is UTC

`#now` with no zone writes the moment in the system's ([the current time](directives.md#the-current-time)), and a
container's is usually UTC whatever the machine it runs on says: the same image gives `…Z` there and `…+03:00` on a
laptop. Name the zone where it matters, `#now("Europe/Moscow")`, or set the container's, `TZ=Europe/Moscow`.

## A time in a file name

`"app-{#now}.log"` holds colons, `2026-12-18T14:05:03.123+03:00`, which Windows takes in no file name, and which some
tools read as a host or a drive. `#now` has no pattern to write it by: a transformer of the program's in the string
does it, registered with [`withTransformer`](extending.md).

## Two references setting one key

`standard()` and `withReferences` merge every `reference` on the class path, those of one name in the order of the
class path ([loading](api.md#from-the-class-path)). Nothing fixes that order, so two libraries that set one key are
settled by where their jars stand, silently, as in Typesafe Config. The program's own configuration, merged over
them, settles it for good.

## A reference resolves with the application

A reference is resolved with everything else, not on its own as Typesafe Config requires: it sees what the
application overrides, and it may refer to a key only the application sets. Loaded without such an application, it
fails at the reference, in the library's jar.

