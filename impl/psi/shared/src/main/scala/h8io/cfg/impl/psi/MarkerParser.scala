package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.CallReader.isDigit
import h8io.cfg.impl.psi.Lexer.*

import scala.annotation.tailrec

/** Reads the opening line of a triple-quoted block — what stands between the opening delimiter and the end of its line
  * — into the layout stages its markers pick and the formatter after a `;`, if any.
  *
  * A marker is `<`, `>`, `+` or a width in digits, whitespace between markers optional. `line` is that text with the
  * forbidden characters already reported and left out, and `offsets` the offset in the source of each of its
  * characters, and of the end of the line after them. An error of the markers is reported where it stands and leaves
  * the block to be read as with no marker; one that cannot be read leaves the rest of the line unread.
  */
private[psi] final class MarkerParser(
    text: CharSequence,
    positions: IndexedSeq[Int],
    reporter: (SourceLocation => PsiError, Int) => Unit,
    locator: Int => SourceLocation,
    transformers: Transformers)
    extends CallReader(text, positions, reporter, locator) {
  import MarkerParser.*

  protected val invalidCall: SourceLocation => PsiError = InvalidMarker.apply

  /** The stages to apply, in order, Java's rule first when no marker sets the indent, none but it when any marker is
    * wrong; and the formatter to run over the block's value, none when it is wrong.
    */
  def stages(): (Vector[Stage], Option[Token.Formatting]) = {
    if (has(0) && isSpace(line.charAt(0))) {
      report(WhitespaceAfterDelimiter.apply, offsets(0))
      skipSpaces()
    }
    val stages = markers()
    val formatting = if (at(i, ';')) formatter() else None
    val picked =
      if (failed) Vector(CommonIndent)
      else if (stages.exists(_.isInstanceOf[Indent])) stages
      else CommonIndent +: stages
    (picked, formatting)
  }

  /** The markers up to the end of the line or a `;`, every one that is wrong reported; past one that cannot be read,
    * nothing more is read.
    */
  private def markers(): Vector[Stage] = {
    val stages = Vector.newBuilder[Stage]
    var indent: Option[String] = None
    var folded = false
    def picked(stage: Stage, written: String, at: Int): Unit =
      stage match {
        case Fold =>
          if (folded) error(MarkerTwice(_, written), at)
          folded = true
          stages += stage
          ()
        case _: Indent =>
          indent match {
            case Some(before) if before == written => error(MarkerTwice(_, written), at)
            case Some(_) => error(ConflictingIndent(_, written), at)
            case None => ()
          }
          indent = Some(written)
          stages += stage
          ()
      }
    @tailrec def loop(): Unit =
      if (has(i) && !at(i, ';')) {
        val start = i
        val c = line.charAt(i)
        if (isSpace(c)) {
          skipSpaces()
          if (!has(i)) report(WhitespaceAfterDelimiter.apply, offsets(start))
          loop()
        } else if (c == '~' && at(i + 1, '>')) {
          error(TransformerAmongMarkers.apply, i)
          i = line.length
        } else if (c == '<' || c == '>' || c == '+') {
          i += 1
          picked(if (c == '<') StripIndent else if (c == '>') KeepIndent else Fold, c.toString, start)
          loop()
        } else if (isDigit(c)) {
          i = after(i)(isDigit)
          val written = line.subSequence(start, i).toString
          if (written.length > 1 && written.charAt(0) == '0') error(LeadingZeroWidth(_, written), start)
          // more digits than an `Int` holds is wider than any line
          picked(WidthIndent(written.toIntOption.getOrElse(Int.MaxValue)), written, start)
          loop()
        } else if (isSymbol(c)) {
          i = (i until line.length)
            .find(j => !isSymbol(line.charAt(j)) || isMarker(line.charAt(j)) || at(j, '~') && at(j + 1, '>'))
            .getOrElse(line.length)
          error(UnknownMarker(_, line.subSequence(start, i).toString), start)
          loop()
        } else if (isNameStart(Character.codePointAt(line, i)) || c == '`') {
          error(TransformerAmongMarkers.apply, i)
          i = line.length
        } else {
          syntaxError()
          i = line.length
        }
      }
    loop()
    stages.result()
  }

  /** Where the run of characters `p` takes from `from` on ends. */
  private def after(from: Int)(
      p: Char => Boolean): Int = (from until line.length).find(j => !p(line.charAt(j))).getOrElse(line.length)

  /** The formatter after the `;` at `i`, read by [[FormatterParser]] up to the end of the line. */
  private def formatter(): Option[Token.Formatting] =
    new FormatterParser(
      line.subSequence(i + 1, line.length),
      offsets.drop(i + 1),
      report,
      locate,
      transformers,
      block = true).formatter()._1
}

private object MarkerParser {

  /** A character an unknown marker is written in: ASCII punctuation but brackets, quotes, `,`, `\`, `_`, `/`, which is
    * kept for a comment after the markers, and `;`, which starts the formatter.
    */
  def isSymbol(c: Char): Boolean = "!#$%&*+-.:<=>?@^|~".indexOf(c.toInt) >= 0

  /** A marker of one character. */
  def isMarker(c: Char): Boolean = c == '<' || c == '>' || c == '+'
}
