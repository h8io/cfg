package h8io.cfg.impl.psi

/** Why `#text` failed, besides the errors of its target, `#include`'s, carried by the [[DirectiveFailed]] at the call.
  */
sealed trait TextError extends DirectiveError

/** A file `#text` read that is not UTF-8: `source` holds a byte that is not, at `line` and `column` of what it decodes
  * to.
  */
final case class TextNotUtf8(source: String, line: Int, column: Int) extends TextError {
  def message: String = source + " holds a byte that is not UTF-8, at " + line + ":" + column

  override def hint: Option[String] = Some("save the file as UTF-8")
}
