package h8io.cfg.impl.psi.npm

import h8io.cfg.impl.psi.*

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel

/** An error a load found, as JavaScript sees it. */
final class PsiErrorJS private[npm] (error: PsiError) extends js.Object {

  /** The error's type as cfg-psi names it, `UnknownMarker` or `ExpectedColon`: what a program reads it by, its message
    * being for people. Every `PsiError` is a case class.
    */
  val kind: String = error.asInstanceOf[Product].productPrefix
  val source: String = error.location.source
  val line: Int = error.location.line
  val column: Int = error.location.column
  val message: String = error.message
  val hint: js.UndefOr[String] = error.hint.orUndefined
}

/** Thrown by a load: every error it found; the message is the whole report. */
@JSExportTopLevel("PsiErrors")
final class PsiErrorsJS(report: String, val errors: js.Array[PsiErrorJS]) extends js.Error(report) {
  override val name: String = "PsiErrors"
}

private[npm] object PsiErrorsJS {
  def apply(errors: PsiErrors): PsiErrorsJS =
    new PsiErrorsJS(errors.message, errors.errors.map(new PsiErrorJS(_)).toJSArray)
}

/** Thrown by `loader` for a configuration that is wrong: every error of it at once. */
@JSExportTopLevel("PsiBuildErrors")
final class PsiBuildErrorsJS(report: String, val errors: js.Array[String]) extends js.Error(report) {
  override val name: String = "PsiBuildErrors"
}

private[npm] object PsiBuildErrorsJS {
  def apply(errors: PsiBuildErrors): PsiBuildErrorsJS = {
    val messages = errors.errors.map(message)
    val count = messages.size.toString + (if (messages.size == 1) " error" else " errors")
    new PsiBuildErrorsJS((count + " in the loader's configuration" :: messages.map("  " + _)).mkString("\n"),
      messages.toJSArray)
  }

  private def quoted(name: String): String = "'" + name + "'"

  def message(error: PsiBuildError): String =
    error match {
      case DuplicateDirective(name) =>
        "directive " + quoted(name) + " is taken already, by a built-in one or another registered"
      case DisabledDirectiveRegistered(name) => "directive " + quoted(name) + " is registered and disabled"
      case DuplicateParameter(directive, parameter) =>
        "directive " + quoted(directive) + " declares parameter " + quoted(parameter) + " twice"
      case InvalidMarkerName(name) => "marker name " + quoted(name) + " is neither a run of symbols nor a name"
      case DuplicateMarker(name) => "marker " + quoted(name) +
          " is taken already, by a built-in one or another registered"
      case DuplicateMarkerParameter(marker, parameter) =>
        "marker " + quoted(marker) + " declares parameter " + quoted(parameter) + " twice"
      case DuplicateTransformer(name) =>
        "transformer " + quoted(name) + " is taken already, by a built-in one or another registered"
      case DuplicateTransformerParameter(transformer, parameter) =>
        "transformer " + quoted(transformer) + " declares parameter " + quoted(parameter) + " twice"
      // the defaults are registered by type, which JavaScript cannot name
      case DuplicateDecoder(tpe) => "a default decoder of " + tpe + " is registered already"
      case DecoderWithParameters(tpe) => "the default decoder of " + tpe + " declares parameters"
      case DecoderRefused(tpe, error) => "the default decoder of " + tpe + " refused to be called: " + error.message
      case DuplicateEncoder(tpe) => "a default encoder of " + tpe + " is registered already"
      case EncoderWithParameters(tpe) => "the default encoder of " + tpe + " declares parameters"
      case EncoderRefused(tpe, error) => "the default encoder of " + tpe + " refused to be called: " + error.message
      case InvalidDepthLimit(limit) => "depthLimit is " + limit.toString + ", below 1"
      case InvalidSizeLimit(nodes, characters) =>
        "nodeLimit is " + nodes.toString + " and characterLimit " + characters.toString + ", either below 0"
      case InvalidReadLimit(bytes, time) =>
        "the read limit is " + bytes.toString + " bytes and " + time.toString + ", either below 0"
    }
}

/** Thrown by a handler to fail: reported at the call, with `hint` under it. */
@JSExportTopLevel("HandlerError")
final class HandlerErrorJS(text: String, val hint: js.UndefOr[String] = js.undefined) extends js.Error(text) {
  override val name: String = "HandlerError"
}

/** A handler's failure, as the loader reports it. */
private[npm] final case class HandlerFailure(message: String, hinted: Option[String])
    extends DirectiveError with MarkerError with TransformerError {
  override def hint: Option[String] = hinted
}

private[npm] object HandlerFailure {

  /** What `body` gives, or the failure of a `HandlerError` it throws; anything else thrown goes on. */
  def caught[A](body: => A): Either[HandlerFailure, A] =
    try Right(body)
    catch {
      case js.JavaScriptException(error: HandlerErrorJS) =>
        Left(
          HandlerFailure(
            Checks.string(error.message, "a HandlerError's message"),
            error.hint.toOption.map(Checks.string(_, "a HandlerError's hint"))))
    }
}
