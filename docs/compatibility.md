# Compatibility

What stays as it is from 1.0 on, until a 2.0. A release before 1.0 may change anything.

## Artifacts

Every artifact has one version, and they are released together. The promise holds for each on Maven Central: `cfg`,
`cfg-yaml`, `cfg-hocon`, `cfg-psi`, `cfg-psi-yaml`, `cfg-psi-hocon` and `cfg-decoder`. A program compiled against one
release runs with a later one of the same major version.

- **`cfg-hocon` and `cfg-psi-hocon`** are held to it for [trusted input](hocon.md#trusted-input-only) only: that deep
  input overflows the stack there is no broken promise.
- **`@h8io/psi`**, the npm package, follows semantic versioning too, what its `index.d.ts` declares being the promise.
  No tool checks its declarations against the release before, as one does the classes of the others.

## Errors

A Psi error keeps its `location`, `message` and `hint`. Which errors there are, and the fields of each, may change in
any release, and so may the texts ([Loading](psi/api.md#errors)).

## Psi files

A Psi file that loads goes on loading as the same tree, its locations aside: a later release only accepts what an
earlier one refused. What a directive reads is its own matter, a variable, a clock or a file, as is what the YAML and
HOCON libraries make of a file imported, and a fault, a file loading otherwise than these pages say, may be fixed.

A later release may bring a built-in directive, a built-in transformer or a default decoder or encoder of one more
type. One that a program registers itself under that name, or for that type, goes before it, so that the program's
loader builds as it did and its files mean what they meant. Those built in at 1.0 stay as they are: `include`, `text`,
`base64`, `prop`, `env` and `now`, the transformer `join` and the decoder of `String` cannot be replaced.

## Behaviour

- **A tree written back as Psi**, the `toString` of the root a Psi load gives, reads back as the same tree, its
  locations aside, by a loader whose depth limit is no lower. A [secret](psi/secrets.md) does not: it is written
  `!"***"`. How the text looks, its indentation and quotes, may change in any release: compare trees, not texts.
- **The default limits** may be raised and are never lowered: those of [Psi](psi/errors.md#limits) and the 256 levels
  of [YAML](yaml.md#errors-and-limits). A program that needs a limit to stay where it is, to run on a small stack for
  one, sets it ([Loading](psi/api.md#building-a-loader)); YAML's cannot be set.
- **What `Psi.check` reports** may change in any release: which errors it finds in a source that is wrong, how many, and
  where.
