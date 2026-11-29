package h8io.cfg.impl.psi.npm

import h8io.cfg.{Id, Node}
import h8io.cfg.impl.psi.*

import scala.scalajs.js

/** What a directive is given besides its arguments, as JavaScript sees it. */
final class DirectiveContextJS private[npm] (context: DirectiveContext) extends js.Object {
  val location: LocationJS = new LocationJS(context.location)
  val source: String = context.source
  def parse(name: Any, text: Any): ParsedJS =
    new ParsedJS(context.parse(Checks.string(name, "a source's name"), Checks.string(text, "a source's text")))
}

/** The handlers of a loader, given in JavaScript as objects of `parameters` and `apply`. */
private[npm] object Handlers {

  /** A parameter, a bare name or `{ name, required }`, required unless `required` is `false`. */
  def parameters(handler: js.Dictionary[Any], what: String): Seq[Parameter] =
    Checks
      .array(Checks.field(handler, "parameters").getOrElse(js.Array()), what + "'s parameters")
      .toSeq
      .map {
        case name: String => Parameter(name, required = true)
        case other =>
          val parameter = Checks.record(other, what + "'s parameter")
          Parameter(
            Checks.string(Checks.field(parameter, "name").orNull, what + "'s parameter's name"),
            Checks.field(parameter, "required").forall(Checks.boolean(_, what + "'s parameter's required"))
          )
      }

  /** `handler.apply(arguments*)`, called as a method. */
  private def call(handler: js.Dictionary[Any], arguments: Any*): Any =
    handler.asInstanceOf[js.Dynamic].applyDynamic("apply")(arguments.map(_.asInstanceOf[js.Any])*)

  private def checked(handler: Any, what: String): js.Dictionary[Any] = {
    val record = Checks.record(handler, what)
    val _ = Checks.function(Checks.field(record, "apply").orNull, what + "'s apply")
    record
  }

  final class DirectiveJS(handler: js.Dictionary[Any], what: String, limit: Int) extends Directive {
    val parameters: Seq[Parameter] = Handlers.parameters(handler, what)

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      HandlerFailure.caught(call(handler, Values.arguments(arguments), new DirectiveContextJS(context))).flatMap {
        case gave if js.isUndefined(gave) => Right(Fragment.None)
        case parsed: ParsedJS => Right(parsed.fragment)
        case gave =>
          try Right(Fragment(wrap(Id.Root, Values.fromJS(gave, limit))))
          catch {
            case e: Values.TooDeep =>
              Left(HandlerFailure("what it gives is deeper than the depth limit, " + e.limit.toString, None))
          }
      }
  }

  final class MarkerJS(handler: js.Dictionary[Any], what: String) extends Marker {
    val parameters: Seq[Parameter] = Handlers.parameters(handler, what)

    def apply(arguments: Node.IMap[Id.Root], value: String): Either[MarkerError, String] =
      HandlerFailure.caught(Checks.string(call(handler, Values.arguments(arguments), value), what + "'s value"))
  }

  final class FormatterJS(handler: js.Dictionary[Any], what: String) extends Formatter {
    val parameters: Seq[Parameter] = Handlers.parameters(handler, what)

    def apply(arguments: Node.IMap[Id.Root]): Either[FormatterError, Node.Some => Either[FormatterError, String]] =
      HandlerFailure.caught(Checks.function(call(handler, Values.arguments(arguments)), what + "'s function")).map {
        function => node =>
          HandlerFailure.caught(
            Checks.string(function.asInstanceOf[js.Function1[NodeJS, Any]](NodeJS(node)), what + "'s text"))
      }
  }

  def directive(name: String, handler: Any, limit: Int): Directive = {
    val what = "directive '" + name + "'"
    new DirectiveJS(checked(handler, what), what, limit)
  }

  def marker(name: String, handler: Any): Marker = {
    val what = "marker '" + name + "'"
    new MarkerJS(checked(handler, what), what)
  }

  def formatter(name: String, handler: Any): Formatter = {
    val what = "formatter '" + name + "'"
    new FormatterJS(checked(handler, what), what)
  }
}
