# Psi: editors

Two plugins read Psi in an editor, each from a repository of its own: one for IntelliJ IDEA, one for VS Code. Both see
the syntax as `cfg-psi` does, with its messages and hints, and both follow its releases.

| Editor | Install | Needs | Source |
|---|---|---|---|
| IntelliJ IDEA | [JetBrains Marketplace](https://plugins.jetbrains.com/plugin/36555-psi-configuration), *Psi Configuration* | IntelliJ IDEA 2026.3 or later | [h8io/psi-idea-plugin](https://github.com/h8io/psi-idea-plugin) |
| VS Code | [VS Code Marketplace](https://marketplace.visualstudio.com/items?itemName=H8IO.psi), `h8io.psi` | VS Code 1.90 or later, on the web too | [h8io/psi-code-plugin](https://github.com/h8io/psi-code-plugin) |

## What they do

- Highlighting: substitutions, calls in quotes (`{#env(…)}`), escapes, every link of a
  [formatter's](substitutions.md#formatters) chain, and the markers and formatter of a block string are painted inside
  values, and a key is told from a value as the format tells them, `url: http://host:8080` being one value.
- Errors in the syntax, as [`Psi.check`](api.md#checking-a-source) reports them: the IDEA plugin runs `cfg-psi`, the
  VS Code one the same parser compiled to JavaScript, `@h8io/psi`.
- An outline of the keys, and folding of maps, sequences, blocks opened by indentation, block strings and comments.
- Going to the key a substitution refers to, `$server.port` or `"{$server.port}"`, relative paths
  ([`$.port`, `$..host`](substitutions.md#paths)) included; completing keys in a substitution and directive names
  after `#`.
- `//` and nested `/* */` comments, matching brackets and quotes.

## What they do not see

- [Secrets](secrets.md), the mark `!`, are newer than both plugins: until one follows the release of `cfg-psi` that
  reads them, it shows `!"…"` as an error, and a block marked `key: !` as a value `!`.
- [`#text`](directives.md#a-file-as-a-value), [`#base64`](directives.md#a-file-in-base64) and
  [`#now`](directives.md#the-current-time) are newer than both plugins too: until one follows the release that adds them, it does not complete their names after `#`.

An editor checks a source alone, as it is written: it reads no other file and runs no directive. So:

- Errors that only directives and substitutions find are not shown: an unknown directive, a missing `#include`, a
  substitution that finds nothing, what a late call's handler reports. A load finds them ([Errors](errors.md)).
- A transformer that plain `Psi` does not know is a warning, not an error: it may be one a program registers on its own
  loader ([Extending](extending.md)). The markers of a block are a closed set, and one that is none of them is an
  error.
- A substitution is looked up in the file it is written in. What another source, an include, `#prop` or `#env` would
  bring is not found, and a path that finds nothing is not marked. A relative path in a file that is included counts
  from where it is included, which the file does not know: the editor counts it from the file's own root.
