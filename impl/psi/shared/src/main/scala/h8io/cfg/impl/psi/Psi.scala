package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

/** Ψ (Psi) backend for the `cfg` protocol. The format is described in the user's guide, https://cfg.h8.io/psi/.
  *
  * Load one or more Psi sources and receive a `Node.IMap[Id.Root]`, or every error found on the way.
  *
  * ==Phases==
  * Each source is read and parsed on its own, so an error in one never hides an error in another, and the parser goes
  * on past a broken field to report the next. Directives are expanded, the sources merged in order, the substitutions
  * resolved, and the result wrapped. Errors come in two batches: the syntax and directive errors of every source first;
  * if there were none, the merge and substitution errors.
  *
  * ==Merging==
  * Deep merge, the last one wins, in one rule for duplicate keys, dotted keys and the sources given: maps merge,
  * keeping the later tag if one is written there and the earlier otherwise, anything else is replaced; `:=` replaces a
  * map too. Keys keep the order they first appeared in. No sources give an empty root map.
  *
  * ==Launch values==
  * Nothing set at launch reaches a source on its own: `#prop(name)` reads a system property, or a map of those under
  * it, and `#env(name)` an environment variable, where the call stands.
  *
  * ==Substitutions==
  * `\$path` grafts the node at `path` whole, looked up in the merged tree; `\$?path` with nothing there drops its field
  * or element. In quotes `{\$path}` is part of the string, and `{\$?path}` with nothing there reads as empty;
  * `{\$path; name(…)}` turns the node into text with the transformer registered as `name`, the built-in `join` or one
  * of the loader's own, or a chain of them linked by `~>`, `{\$path; t1 ~> t2(…)}`, and `{#name(…)}` puts there the
  * scalar a directive gives.
  *
  * ==Directives==
  * `#name(…)` is expanded by the handler registered for it, while its source is read; [[builder]] builds a loader with
  * handlers of its own. The built-in `#include(file: …)`, `#include(resource: …)` and `#include(url: …)` read another
  * Psi source where the call stands and `#text(…)` a file's text as one scalar, on the JVM alone, and `#prop` and
  * `#env` a value set at launch. `cfg-psi-yaml` and `cfg-psi-hocon` give handlers that import a YAML or a HOCON file.
  *
  * ==Blocks==
  * A triple-quoted block's markers, `<`, `>`, `+` and a width, shape its lines; a formatter after them,
  * `"""<; t1 ~> t2`, runs the loader's transformers over the block's finished value once its substitutions are
  * resolved, as it does in a substitution.
  */
object Psi extends PsiPlatform {

  /** A builder of a loader with directives, transformers or limits of its own. */
  def builder: PsiBuilder = PsiBuilder.empty

  /** Loads a source held as `text`, named `name` in locations. */
  def parse(name: String, text: String): Either[PsiErrors, Node.IMap[Id.Root]] = loader.parse(name, text)

  /** The errors in the syntax of a source held as `text`, named `name` in locations, nothing read and no directive run
    * ([[PsiLoader.check]]).
    */
  def check(name: String, text: String): List[PsiError] = loader.check(name, text)

  private[psi] val loader: PsiLoader = new PsiLoader(Settings(), Transformers.builtIn)

  /** Loads `sources` with no directive of its own, `#prop` reading `properties`. */
  private[psi] def load(
      sources: Seq[Either[PsiError, Source]],
      properties: Map[String, String]): Either[PsiErrors, Node.IMap[Id.Root]] = {
    val loader = new PsiLoader(Settings(properties = Some(properties)), Transformers.builtIn)
    loader.load(sources, loader.limits())
  }
}
