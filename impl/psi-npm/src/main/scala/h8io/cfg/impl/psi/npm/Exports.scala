package h8io.cfg.impl.psi.npm

import h8io.cfg.impl.psi.*

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel

/** A loader, as JavaScript sees it. */
final class LoaderJS private[npm] (loader: PsiLoader) extends js.Object {

  /** Loads a source held as text, as plain JavaScript; throws PsiErrors. */
  def parse(name: Any, text: Any): Any = Values.toJS(load(name, text))

  /** Loads a source held as text, as nodes; throws PsiErrors. */
  def parseNode(name: Any, text: Any): MapNodeJS = NodeJS(load(name, text)).asInstanceOf[MapNodeJS]

  /** The errors of a source's syntax alone, no directive run: transformers only given their arguments. */
  def check(name: Any, text: Any): js.Array[PsiErrorJS] =
    loader.check(Checks.string(name, "a source's name"), Checks.string(text, "a source's text"))
      .map(new PsiErrorJS(_))
      .toJSArray

  private def load(name: Any, text: Any) =
    loader
      .parse(Checks.string(name, "a source's name"), Checks.string(text, "a source's text"))
      .fold(errors => throw js.JavaScriptException(PsiErrorsJS(errors)), identity)
}

/** What the package exports. */
object Exports {

  /** A loader with the handlers and limits of `options`; nothing set at launch is read unless given. */
  @JSExportTopLevel("loader")
  def loader(options: js.UndefOr[Any] = js.undefined): LoaderJS = {
    val record = options.toOption.filterNot(_ == null).map(Checks.record(_, "the options"))
    def option(key: String): Option[Any] = record.flatMap(Checks.field(_, key))
    def strings(key: String): Map[String, String] =
      option(key).fold(Map.empty[String, String])(value =>
        Checks.fields(Checks.record(value, key)).map { case (k, v) => k -> Checks.string(v, key + "." + k) }.toMap)
    def handlers(key: String): Seq[(String, Any)] =
      option(key).fold(Seq.empty[(String, Any)])(value =>
        Checks.fields(Checks.record(value, key)))
    def limit(key: String, default: Int): Int = option(key).fold(default)(Checks.int(_, key))
    val depth = limit("depthLimit", PsiLoader.DefaultDepthLimit)
    val nodes = limit("nodeLimit", PsiLoader.DefaultNodeLimit)
    val disabled = option("disabledDirectives").fold(Seq.empty[String])(value =>
      Checks.array(value, "disabledDirectives").toSeq.map(Checks.string(_, "a disabled directive")))
    val builder = Psi.builder
      .withSystemProperties(strings("properties"))
      .withEnvironment(strings("environment"))
      .withDepthLimit(depth)
      .withSizeLimit(nodes, limit("characterLimit", PsiLoader.DefaultCharacterLimit))
    val withDirectives = handlers("directives").foldLeft(disabled.foldLeft(builder)(_.disableDirective(_))) {
      case (built, (name, handler)) => built.withDirective(name, Handlers.directive(name, handler, depth))
    }
    val withTransformers = handlers("transformers").foldLeft(withDirectives) { case (built, (name, handler)) =>
      built.withTransformer(name, Handlers.transformer(name, handler, depth, nodes))
    }
    withTransformers.build.fold(errors => throw js.JavaScriptException(PsiBuildErrorsJS(errors)), new LoaderJS(_))
  }

  private lazy val default: LoaderJS = loader()

  @JSExportTopLevel("parse")
  def parse(name: Any, text: Any): Any = default.parse(name, text)

  @JSExportTopLevel("parseNode")
  def parseNode(name: Any, text: Any): MapNodeJS = default.parseNode(name, text)

  @JSExportTopLevel("check")
  def check(name: Any, text: Any): js.Array[PsiErrorJS] = default.check(name, text)

  /** A value marked secret, as `!value` writes it; frozen, so that it cannot be made to hold itself. */
  @JSExportTopLevel("secret")
  def secret(value: Any): SecretJS = js.Object.freeze(new SecretJS(value))

  /** A value with a tag, as `@tag value` writes it; frozen, so that its tag stays the string checked here, and it
    * cannot be made to hold itself.
    */
  @JSExportTopLevel("tagged")
  def tagged(tag: Any, value: Any): TaggedJS =
    js.Object.freeze(new TaggedJS(Checks.string(tag, "a tag"), value))
}
