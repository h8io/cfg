package h8io.cfg.impl.psi

/** Reads a call in quotes from just after its `{#`: a directive's name by the key rule, its arguments in parentheses
  * touching it if it takes any, and the `}` that closes the call. `line` is the rest of the source's line, up to a
  * forbidden character, and `offsets` the offset in the source of each of its characters and of the end after them; a
  * `"` or a `}` inside an argument's literal closes nothing.
  *
  * The call is not checked against its directive here: it is expanded with the others, which reports an unknown one or
  * an argument to no parameter. What a call in a block cannot have the parser reports, a positional argument after a
  * named one and one given twice, and so does this.
  */
private[psi] final class CallParser(
    text: CharSequence,
    positions: IndexedSeq[Int],
    reporter: (SourceLocation => PsiError, Int) => Unit,
    locator: Int => SourceLocation)
    extends CallReader(text, positions, reporter, locator) {

  protected val invalidCall: SourceLocation => PsiError = InvalidCall.apply

  /** The call, at `location`, the `{` that opens it, or none once an error has been reported; and where reading stopped
    * in `line`: at the `}` when there is a call.
    */
  def call(location: SourceLocation): (Option[AST.Call], Int) = {
    val read = name().flatMap(name =>
      if (at(i, '(')) passed().map(AST.Call(name, _, location)) else Some(AST.Call(name, Vector.empty, location)))
    read.foreach(_ => closed())
    (read.filter(_ => !failed), i)
  }

  /** A name by the key rule, bare or in backticks; with none, the directive's name is missing. */
  private def name(): Option[String] =
    if (at(i, '`')) backticked()
    else {
      val start = i
      identifier()
      if (i > start) Some(line.subSequence(start, i).toString)
      else {
        failed = true
        // the `#` is the character before the line
        report(MissingDirectiveName.apply, offsets(0) - 1)
        None
      }
    }

  /** The arguments after the `(`, as the call gets them, each one out of place reported. */
  private def passed(): Option[Vector[AST.Argument]] =
    arguments().map { read =>
      var named = Set.empty[String]
      read.map { case MarkerParser.Argument(name, at, value, valueAt) =>
        name match {
          case Some(name) =>
            if (named(name)) error(DuplicateArgument(_, name), at)
            named += name
          case None => if (named.nonEmpty) error(PositionalAfterNamed.apply, at)
        }
        AST.Argument(name, value, locate(offsets(at)), locate(offsets(valueAt)))
      }
    }

  /** The `}` after the call; a `*` or a formatter before it reported as such, and anything else as what cannot be read.
    */
  private def closed(): Unit =
    if (!at(i, '}'))
      if (at(i, '*') && at(i + 1, '}')) {
        failed = true
        // where the call starts, as for a substitution marked in quotes: the `{` two characters before the line
        report(MarkedInString.apply, offsets(0) - 2)
        i += 1
      } else if (at(i, ';')) error(FormattedCall.apply, i)
      else syntaxError()
}
