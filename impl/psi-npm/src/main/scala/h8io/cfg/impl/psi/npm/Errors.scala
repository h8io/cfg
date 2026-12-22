package h8io.cfg.impl.psi.npm

import h8io.cfg.impl.psi.*

import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel

/** An error a load found, as JavaScript sees it. */
final class PsiErrorJS private[npm] (error: PsiError) extends js.Object {

  /** The error's type as cfg-psi names it, `UnknownMarker` or `ExpectedColon`: for a program to tell errors apart,
    * though which there are may change in any release. Every error of cfg-psi is a case class.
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
    val messages = errors.errors.map(_.message)
    val count = messages.size.toString + (if (messages.size == 1) " error" else " errors")
    new PsiBuildErrorsJS((count + " in the loader's configuration" :: messages.map("  " + _)).mkString("\n"),
      messages.toJSArray)
  }
}

/** Thrown by a handler to fail: reported at the call, with `hint` under it. */
@JSExportTopLevel("HandlerError")
final class HandlerErrorJS(text: String, val hint: js.UndefOr[String] = js.undefined) extends js.Error(text) {
  override val name: String = "HandlerError"
}

/** A handler's failure, as the loader reports it. */
private[npm] final case class HandlerFailure(message: String, hinted: Option[String])
    extends DirectiveError with TransformerError {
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
