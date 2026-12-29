package h8io.cfg.impl.hocon

import com.typesafe.config.{
  Config,
  ConfigException,
  ConfigFactory,
  ConfigOrigin,
  ConfigOriginFactory,
  ConfigParseOptions,
  ConfigResolveOptions
}
import h8io.cfg.impl.hocon.Nodes.wrap
import h8io.cfg.{Id, Node}
import io.h8.config.yaml.{ConfigLoader, YamlConfigFactory}

import java.net.URL
import scala.annotation.varargs

/** HOCON/YAML backend for the `cfg` protocol.
  *
  * Load one or more HOCON or YAML files and receive a `Node.IMap[Id.Root]`.
  *
  * ==Merging and substitution==
  * When multiple URLs are supplied they are merged in order — later files take precedence over earlier ones
  * (last-wins), following Typesafe Config's `withFallback` semantics. After merging, `ConfigFactory.load` is called so
  * that variable substitutions are resolved before the tree is returned.
  *
  * ==YAML support==
  * YAML files are parsed via `io.h8:typesafe-config-yaml` with `stringsOnly = true`. This aligns with the protocol
  * contract: `Node.IScalar` always carries a raw string, and converting it is up to the consumer.
  *
  * HOCON and JSON files, however, go through Typesafe Config's own parser, which infers types (booleans, numbers,
  * lists, etc.) before this library can see the values. Scalars are then recovered by calling `unwrapped.toString` on
  * the parsed Java object, so the string stored in `Node.IScalar` may not match the original text in the file exactly
  * (e.g. a number written as `1e5` may come back as `100000.0`).
  *
  * YAML tags are not propagated; `tag` is always `None`.
  *
  * ==Trusted input only==
  * Typesafe Config parses and resolves by recursion with no limit of its own: a source nested a few thousand levels
  * deep, or a chain of a few thousand substitutions, overflows the stack, and the `StackOverflowError` reaches the
  * caller as it is, and may leave a class broken for the JVM. YAML goes through `typesafe-config-yaml` alike. Load
  * input that is not trusted with `cfg-psi` or `cfg-yaml`, which limit their depth.
  *
  * ==Thread safety==
  * The shared `ConfigLoader` is stateless after construction and safe for concurrent use.
  */
object HOCON {
  private val yamlFactory = YamlConfigFactory.builder().stringsOnly(true).build()

  /** For the standard application config, where a missing `application.conf` is normal. */
  private val loader = ConfigLoader.builder().yamlFactory(yamlFactory).build()

  /** For URLs passed explicitly, where a missing file is a mistake. An `include` inside one stays optional unless it is
    * written `include required(…)`.
    */
  private val urlLoader =
    ConfigLoader.builder()
      .yamlFactory(yamlFactory)
      .parseOptions(ConfigParseOptions.defaults().setAllowMissing(false))
      .build()

  /** Loads and merges the given HOCON/YAML URLs into a single config tree.
    *
    * @param urls
    *   zero or more URLs to HOCON or YAML files; an empty argument list returns the result of `ConfigFactory.load`
    *   (system properties + reference.conf + application.conf on the classpath)
    * @return
    *   the root map node of the merged, substitution-resolved config tree
    * @note
    *   a `ConfigException` is thrown if one of the URLs cannot be parsed, or a substitution does not resolve, a
    *   `ConfigException.IO` if one cannot be read, whatever its syntax
    */
  @varargs def apply(urls: URL*): Node.IMap[Id.Root] =
    wrap(
      Id.Root,
      urls.iterator
        .map(parsed)
        .reduceOption((p, n) => n.withFallback(p))
        .map(ConfigFactory.load)
        .getOrElse(parsing(ConfigOriginFactory.newSimple("the standard application config"))(loader.load))
        .root()
    )

  /** Loads the HOCON or YAML file at `url` on its own: its substitutions resolved inside it and the files its
    * `include`s name, and nowhere else — no system property, no environment variable, no `reference.conf`, unlike
    * [[apply]], whose `ConfigFactory.load` lays the system properties over the file. What Psi's `#hocon` imports, where
    * nothing set at launch may reach a value but by `#prop` and `#env`.
    *
    * @note
    *   a `ConfigException` is thrown if the file cannot be read or parsed, or a substitution in it does not resolve
    */
  def isolated(url: URL): Node.IMap[Id.Root] =
    wrap(
      Id.Root, parsed(url).resolve(ConfigResolveOptions.defaults().setUseSystemEnvironment(false)).root())

  private def parsed(url: URL): Config = parsing(ConfigOriginFactory.newURL(url))(urlLoader.parseURL(url))

  /** `config`, what a parser lets out for an escape it cannot take, `\u12XZ` in a `.properties` file or `"\UFFFFFFFF"`
    * in YAML, thrown as a `ConfigException` at `origin`, as any other error of parsing.
    */
  private def parsing(origin: => ConfigOrigin)(config: => Config): Config =
    try config
    catch { case e: IllegalArgumentException => throw new ConfigException.Parse(origin, e.getMessage, e) }
}
