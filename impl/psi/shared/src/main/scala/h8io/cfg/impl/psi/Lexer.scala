package h8io.cfg.impl.psi

import h8io.cfg.Id
import h8io.cfg.impl.psi.Lexer.*
import h8io.cfg.impl.psi.Token.*

import java.nio.CharBuffer
import scala.annotation.tailrec
import scala.collection.mutable

/** Reads the tokens of one source, in the mode the parser asks for, from `start` up to `end`: the whole source, or the
  * rest of a line holding a call in quotes, which a parser of its own reads.
  *
  * Errors are collected rather than thrown. A fatal one — an unterminated quote or comment — leaves nothing to
  * resynchronise on, so the lexer reports it and answers [[Token.End]] from then on.
  *
  * @param limit
  *   how many levels deep the tree may go, which the arguments of a call in quotes count against
  * @param known
  *   the strings read already that hold a call or a formatter, shared with the lexers of the calls in quotes
  */
private[psi] final class Lexer(
    source: Source,

    transformers: Transformers,
    limit: Int,
    start: Int = 0,
    end: Int = -1,
    known: mutable.Map[Place, Reading] = mutable.HashMap.empty[Place, Reading]) {
  private val text = source.text
  private val until = if (end < 0) text.length else end
  private var offset = start
  private var atLineStart = start == 0
  private var afterDash = false
  private var ended = false
  // errors are forgotten from the end, often, as the parser reads ahead and comes back: an array drops a tail in place
  private val reported = mutable.ArrayBuffer.empty[PsiError]

  /** How many values marked secret the parser is reading, one inside another: in any, an error names no text. */
  private[psi] var masking = 0

  // the rest of the line a value marked secret ends on, `from` until `to`: what a quote not escaped cuts off a secret
  private var tailFrom = 0
  private var tailTo = 0
  // where the token read last starts and ends
  private var tokenFrom = start
  private var tokenTo = start
  // where the string being read starts, -1 outside one
  private var stringAt = -1
  // how many calls in quotes and formatters have been read
  private var nested = 0

  /** Whether an error about the token read last names no text: inside a value marked secret, or when any of the token
    * stands after one on its line, as the end of a string does that holds a call given a secret.
    */
  private[psi] def hides: Boolean = masking > 0 || tokenFrom < tailTo && tailFrom < tokenTo

  /** Whether an error at `i`, found as it is read, names no text: inside a value marked secret, after it on its line,
    * or in a string that starts there, on any line of it.
    */
  private def hidesAt(i: Int): Boolean = masking > 0 || inTail(i) || inTail(stringAt)

  private def inTail(i: Int): Boolean = tailFrom <= i && i < tailTo

  /** Hides the rest of the line from here on, a value marked secret having ended here. */
  private[psi] def hideTail(): Unit =
    // the tail of an earlier secret on the line ends where this one does
    if (offset < tailFrom || offset >= tailTo) {
      tailFrom = offset
      // the line of the source, past the end of the part of it this lexer reads
      val feed = text.indexOf('\n', offset)
      tailTo = if (feed < 0) text.length else feed
    }

  /** Hides the tail that `other`, reading a part of the same source, hides. */
  private def hideAs(other: Lexer): Unit = {
    tailFrom = other.tailFrom
    tailTo = other.tailTo
  }

  /** Reports `error` at `at`, one the parser of a formatter or of a block's markers reports, naming no text inside a
    * value marked secret or after it on its line: an escape in an argument hidden, a marker not named, and a
    * transformer refusing its arguments inside the value reported by its name alone.
    */
  private def reportHiding(error: SourceLocation => PsiError, at: Int): Unit =
    report(
      if (!hidesAt(at)) error
      else
        location =>
          error(location) match {
            case InvalidEscape(at, _) => InvalidEscape(at, Message.Hidden)
            case UnknownMarker(at, _) => InvalidMarker(at)
            case MarkerTwice(at, _) => InvalidMarker(at)
            case LeadingZeroWidth(at, _) => InvalidMarker(at)
            case ConflictingIndent(at, _) => InvalidMarker(at)
            case TransformerFailed(at, name, _) if masking > 0 =>
              FailedOnSecret(at, "transformer " + Message.quote(name))
            case other => other
          },
      at
    )

  /** `error` of the character here, or the error of `kind` of character in a secret, which names none, where
    * [[hidesAt]] says so.
    */
  private def character(error: SourceLocation => PsiError, kind: CharacterInSecret.Kind): SourceLocation => PsiError =
    if (hidesAt(offset)) CharacterInSecret(_, kind) else error

  /** The errors found so far, in order. */
  def errors: List[PsiError] = reported.toList

  /** How many errors have been found so far. */
  def errorCount: Int = reported.length

  /** Where the lexer stands, to come back to with [[reset]] after reading ahead. */
  def mark(): Mark = new Mark(offset, atLineStart, afterDash, ended, reported.length)

  /** `mark`'s position with the errors found so far, and a fatal one: to come back to it and keep them. */
  def remark(mark: Mark): Mark = new Mark(mark.offset, mark.atLineStart, mark.afterDash, ended, reported.length)

  /** Comes back to `mark`, forgetting the tokens read and the errors found since. */
  def reset(mark: Mark): Unit = {
    offset = mark.offset
    atLineStart = mark.atLineStart
    afterDash = mark.afterDash
    ended = mark.ended
    reported.remove(mark.reported, reported.length - mark.reported)
  }

  /** Forgets the errors after the first `count` that `explained` holds explained by an error the parser reports; a
    * fatal error stays, and stays last.
    */
  def forget(count: Int)(explained: PsiError => Boolean): Unit = {
    val kept = reported.drop(count).filterNot(explained)
    reported.remove(count, reported.length - count)
    reported ++= kept
  }

  /** Keeps the first `count` errors and forgets the rest, then adds `error`; a fatal error stays, and stays last.
    *
    * What the parser found goes in among the lexer's errors, in the order found, and what it skipped is forgotten.
    */
  def settle(count: Int, error: Option[PsiError]): Unit = {
    // a fatal error is always the last one: nothing is read after it, and this puts it back last
    val fatal = if (ended) Some(reported.remove(reported.length - 1)) else None
    val kept = math.min(count, reported.length)
    reported.remove(kept, reported.length - kept)
    error.foreach(reported += _)
    fatal.foreach(reported += _)
  }

  /** Whether a `*` stands right here, touching what was read last, which it marks as an injection: a call's name or the
    * `)` of its arguments; read past when it does.
    */
  def marker(): Boolean =
    at(offset, '*') && {
      offset += 1
      true
    }

  /** Whether a field goes on from the key just read, read ahead and come back from: dotted keys, then `:` or `:=` with
    * whitespace after it, or `{`. With none, a `:` is text of a value, as in `http://host`.
    */
  def fieldAhead(): Boolean = {
    val mark = this.mark()
    @tailrec def loop(): Boolean = {
      val count = reported.length
      next(KeyMode).kind match {
        case Dot => next(KeyMode).kind.isInstanceOf[Name] && loop()
        case Colon | Replace => reported.length == count
        case LeftBrace => true
        case _ => false
      }
    }
    val found = loop()
    reset(mark)
    found
  }

  /** Whether a fatal error has ended the source, so that its [[Token.End]] is no real end. */
  def halted: Boolean = ended

  /** Where reading stands in the source. */
  def position: Int = offset

  /** Where reading stands, as a location. */
  def here: SourceLocation = source.location(offset)

  /** Whether `c` stands right where reading does. */
  def ahead(c: Char): Boolean = at(offset, c)

  /** How many levels stand around the token read next, which the parser keeps up to date: those a call in quotes stands
    * in.
    */
  var depth = 0

  /** Whether the token read next stands inside a directive's parentheses, where a `)` ends an unquoted scalar; the
    * parser keeps it up to date.
    */
  var inArguments = false

  def next(mode: Mode): Token = {
    val before = offset
    skipBlanks()
    val start = offset
    val startsLine = atLineStart
    val kind = if (ended || offset >= until) End else read(mode)
    tokenFrom = start
    tokenTo = offset
    atLineStart = kind == Newline
    afterDash = kind == Dash
    Token(kind, source.location(start), startsLine, spaced = start > before)
  }

  private def report(error: SourceLocation => PsiError, at: Int): Unit = {
    reported += error(source.location(at))
    ()
  }

  /** Reports a fatal error: nothing after it can be trusted, so the source ends here. */
  private def stop(error: SourceLocation => PsiError, at: Int): Unit = {
    report(error, at)
    ended = true
  }

  private def fail(error: SourceLocation => PsiError, at: Int): Kind = {
    stop(error, at)
    End
  }

  @inline private def has(i: Int): Boolean = i < until
  @inline private def at(i: Int, c: Char): Boolean = has(i) && text.charAt(i) == c
  @inline private def startsWith(s: String, i: Int = offset): Boolean = text.startsWith(s, i)

  /** LF or CRLF. */
  private def isNewline(i: Int): Boolean = at(i, '\n') || at(i, '\r') && at(i + 1, '\n')

  /** A CR that is not part of a CRLF: an error, read as whitespace once reported. */
  private def isLoneCarriageReturn(i: Int): Boolean = at(i, '\r') && !at(i + 1, '\n')

  /** NEL, U+2028 and U+2029, which some tools show as a line break and others do not. An error anywhere, as a lone CR
    * is.
    */
  private def isForeignLineBreak(c: Char): Boolean = c == '\u0085' || c == '\u2028' || c == '\u2029'

  /** A character that is an error anywhere, quotes and comments included: a lone CR, NEL, U+2028 or U+2029, which tools
    * disagree on whether it ends a line; a control character other than tab; or an invisible character, which makes the
    * source read otherwise than it parses.
    */
  private def isForbidden(i: Int): Boolean =
    isLoneCarriageReturn(i) || has(i) && {
      val c = text.charAt(i)
      isForeignLineBreak(c) || isControl(c) || isInvisible(c)
    }

  /** Whitespace other than space and the line breaks — NBSP and the other Unicode spaces. An error outside quotes and
    * comments, read as whitespace once reported; content inside them. All of them are single UTF-16 units. Those that
    * are control characters, such as FF and VT, are forbidden.
    */
  private def isForeignSpace(c: Char): Boolean =
    c != ' ' && !isForeignLineBreak(c) &&
      Character.isSpaceChar(c)

  /** Ends a token: whitespace, a newline, or a character that is read as whitespace once reported. */
  private def isBreak(i: Int): Boolean = {
    val c = text.charAt(i)
    isSpace(c) || isNewline(i) || isForbidden(i) || isForeignSpace(c)
  }

  /** A forbidden character is reported where it stands and then treated as whitespace — dropped, inside quotes and
    * comments.
    */
  private def skipForbidden(): Boolean =
    if (isLoneCarriageReturn(offset)) {
      report(LoneCarriageReturn.apply, offset)
      offset += 1
      true
    } else if (has(offset) && isForeignLineBreak(text.charAt(offset))) {
      report(character(ForeignLineBreak(_, text.charAt(offset)), CharacterInSecret.LineBreak), offset)
      offset += 1
      true
    } else if (has(offset) && isControl(text.charAt(offset))) {
      report(character(ControlCharacter(_, text.charAt(offset)), CharacterInSecret.Control), offset)
      offset += 1
      true
    } else if (has(offset) && isInvisible(text.charAt(offset))) {
      report(character(InvisibleCharacter(_, text.charAt(offset)), CharacterInSecret.Invisible), offset)
      offset += 1
      true
    } else false

  /** Skips spaces, tabs, comments and stray comment ends — everything that is whitespace to the grammar — and the
    * characters read as whitespace once reported. Newlines are tokens.
    *
    * At the start of a line what it skips is the line's indentation, comments included, and the first tab in it is
    * reported, in its place among the errors, if a token follows: a blank or comment-only line has no indentation. A
    * line is what newline tokens delimit, so one that a block comment carries on past is still the same line.
    */
  private def skipBlanks(): Unit = {
    var tab = -1
    var tabIndex = 0
    var blank = true
    while (blank && !ended && has(offset))
      if (isSpace(text.charAt(offset))) {
        if (atLineStart && tab < 0 && text.charAt(offset) == '\t') {
          tab = offset
          tabIndex = reported.length
        }
        offset += 1
      } else if (skipForbidden()) ()
      else if (isForeignSpace(text.charAt(offset))) {
        report(character(ForeignWhitespace(_, text.charAt(offset)), CharacterInSecret.Whitespace), offset)
        offset += 1
      } else if (startsWith("//")) skipLineComment()
      else if (startsWith("/*") && !isDocComment) skipBlockComment().fold(())(_ => ())
      else if (startsWith("*/")) {
        report(StrayCommentEnd.apply, offset)
        offset += 2
      } else blank = false
    if (tab >= 0 && !ended && has(offset) && !isNewline(offset))
      reported.insert(tabIndex, TabInIndentation(source.location(tab)))
  }

  /** A doc comment opens here: `/` and two `*`, but not followed by `/`, which makes an empty ordinary comment. */
  private def isDocComment: Boolean = startsWith("/**") && !startsWith("/**/")

  private def skipLineComment(): Unit =
    while (has(offset) && !isNewline(offset))
      if (!skipForbidden()) offset += 1

  /** Skips a nesting block comment from its opening, and gives its text; an unterminated one is fatal. */
  private def skipBlockComment(): Option[String] = {
    val start = offset
    offset += 2
    @tailrec def loop(depth: Int): Option[String] =
      if (depth == 0) Some(text.substring(start + 2, offset - 2))
      else if (!has(offset)) {
        stop(UnterminatedComment.apply, start)
        None
      } else if (startsWith("/*")) {
        offset += 2
        loop(depth + 1)
      } else if (startsWith("*/")) {
        offset += 2
        loop(depth - 1)
      } else {
        if (!skipForbidden()) offset += 1
        loop(depth)
      }
    loop(1)
  }

  private def read(mode: Mode): Kind = {
    val start = offset
    text.charAt(offset) match {
      case '\n' => advance(1, Newline)
      case '\r' => advance(2, Newline) // a CRLF: a lone CR was skipped as whitespace
      case '{' => advance(1, LeftBrace)
      case '}' => advance(1, RightBrace)
      case '[' => advance(1, LeftBracket)
      case ']' => advance(1, RightBracket)
      case ',' => advance(1, Comma)
      case ')' if inArguments => advance(1, RightParen)
      case '/' if isDocComment => skipBlockComment().fold[Kind](End)(comment => DocComment(comment.substring(1)))
      case '"' => string(start, '"')
      case '\'' if startsWith("'''") => string(start, '\'')
      case '\'' => raw()
      case '`' => backticked(start).fold[Kind](End)(Name(_, quoted = true))
      case '#' =>
        offset += 1
        name(MissingDirectiveName.apply, start).fold[Kind](End)(Directive.apply)
      case '@' => tag(start)
      case '!' if marks(offset + 1) => advance(1, Secret)
      case '-' if (atLineStart || afterDash) && (!has(offset + 1) || isBreak(offset + 1)) => advance(1, Dash)
      case c =>
        mode match {
          case KeyMode => keyMode(c, start)
          case ValueMode => unquoted()
        }
    }
  }

  /** Whether a `!` before `i` marks what follows it secret: a value in quotes, a substitution, a call, a block or a
    * sequence touching it, a block below it at the end of its line, or a second `!` or a tag, which the parser reports.
    * Before anything else it is text, as in `!hunter2`.
    */
  private def marks(i: Int): Boolean =
    !has(i) || isNewline(i) ||
      (text.charAt(i) match {
        case '"' | '\'' | '#' | '{' | '[' | '!' | '@' => true
        case '$' => text.startsWith("${", i) || startsBare(i)
        case _ => false
      })

  private def advance(by: Int, kind: Kind): Kind = {
    offset += by
    kind
  }

  private def keyMode(c: Char, start: Int): Kind =
    c match {
      case '(' => advance(1, LeftParen)
      case ')' => advance(1, RightParen)
      case '.' => advance(1, Dot)
      case '=' => advance(1, Equals)
      case ':' =>
        val kind = if (at(offset + 1, '=')) advance(2, Replace) else advance(1, Colon)
        if (has(offset) && !isBreak(offset)) report(ColonWithoutSpace.apply, start)
        kind
      // a substitution among the fields of a block: an injection, which the parser takes
      case '$' if startsWith("${") || startsBare(offset) => unquoted()
      case _ =>
        while (has(offset) && !endsKey(offset)) offset += 1
        val key = text.substring(start, offset)
        if (!Id.isSafeKey(key)) report(InvalidKey(_, if (hidesAt(start)) Message.Hidden else key), start)
        Name(key, quoted = false)
    }

  private def endsKey(i: Int): Boolean =
    isBreak(i) ||
      (text.charAt(i) match {
        case '.' | ':' | '=' | '{' | '}' | '[' | ']' | '(' | ')' | ',' | '"' | '`' => true
        case _ => startsWith("//", i) || startsWith("/*", i)
      })

  /** `@name` from its `@`. */
  private def tag(start: Int): Kind = {
    offset += 1
    if (at(offset, '-')) {
      report(ReservedTagRemoval.apply, start)
      offset += 1
    }
    val tag = name(MissingTagName.apply, start)
    if (at(offset, '(')) report(TagArguments.apply, start)
    tag.fold[Kind](End)(Tag.apply)
  }

  /** A tag or directive name after its prefix: bare, or in backticks. */
  private def name(missing: SourceLocation => PsiError, prefix: Int): Option[String] =
    if (at(offset, '`')) backticked(offset)
    else {
      val start = offset
      if (has(offset) && isNameStart(text.codePointAt(offset))) skipNameChars()
      if (offset == start) report(missing, prefix)
      Some(text.substring(start, offset))
    }

  private def skipNameChars(): Unit =
    while (has(offset) && isNamePart(text.codePointAt(offset))) offset += Character.charCount(text.codePointAt(offset))

  /** A name in backticks from its opening one; `None` once an unterminated one has ended the source. */
  private def backticked(start: Int): Option[String] = {
    offset = start + 1
    val value = new StringBuilder
    while (has(offset) && !at(offset, '`') && !isNewline(offset))
      if (at(offset, '\\')) escape(value)
      else if (!skipForbidden()) {
        value += text.charAt(offset)
        offset += 1
      }
    if (at(offset, '`')) {
      offset += 1
      Some(value.result())
    } else {
      stop(UnterminatedName.apply, start)
      None
    }
  }

  /** Reads an escape from its backslash into `value`; one outside the set is reported and dropped. */
  private def escape(value: StringBuilder): Unit = {
    val start = offset
    val (read, end) = readEscape(text, start, has(start + 1) && !isNewline(start + 1))
    read match {
      case Some(escaped) => value ++= escaped
      case None => report(InvalidEscape(_, if (hidesAt(start)) Message.Hidden else text.substring(start, end)), start)
    }
    offset = end
  }

  /** A scalar in `"…"` or a triple-quoted one. The parser reads ahead and comes back, and a call in quotes holds
    * strings that are read the same way: one that holds a call or a formatter is kept with what reading it found, or
    * each level of calls would multiply the readings of the next.
    */
  private def string(start: Int, quote: Char): Kind = {
    val place = Place(start, until, depth, masking, hidesAt(start))
    known.get(place) match {
      case Some(reading) =>
        offset = reading.offset
        ended = reading.ended
        tailFrom = reading.tailFrom
        tailTo = reading.tailTo
        reported ++= reading.errors
        reading.kind
      case None =>
        val count = reported.length
        val before = nested
        stringAt = start
        val kind = if (at(start + 1, quote) && at(start + 2, quote)) triple(start, quote) else quoted()
        stringAt = -1
        if (nested > before)
          known(place) = new Reading(kind, offset, ended, tailFrom, tailTo, reported.drop(count).toList)
        kind
    }
  }

  /** A scalar in `"…"`, with its escapes and substitutions. */
  private def quoted(): Kind = {
    val start = offset
    offset += 1
    val parts = new Parts
    while (!ended && has(offset) && !at(offset, '"') && !isNewline(offset))
      if (startsWith("{$")) reference().foreach(parts.reference)
      else if (startsWith("{#")) call().foreach(parts.reference)
      else if (at(offset, '\\')) escape(parts.buffer)
      else if (!skipForbidden()) {
        parts.buffer += text.charAt(offset)
        offset += 1
      }
    if (ended) End
    else if (at(offset, '"')) {
      offset += 1
      Scalar(parts.result(), quoted = true)
    } else fail(UnterminatedString(_, "\""), start)
  }

  /** An unquoted scalar: everything up to whitespace, `,`, `}` or `]`, and `)` inside a directive's parentheses,
    * comment openers and backslashes included. A `$` in it opens a substitution, `\$path`; one that opens none is
    * reported and read as text, and so are `\${`, `{$` and `{#`, braces being for quotes, up to the `}` that closes
    * them, if any.
    */
  private def unquoted(): Kind = {
    val parts = new Parts
    // where each substitution marked with a `*` starts, which must be the whole scalar
    var marks = List.empty[Int]
    while (!ended && has(offset) && !endsUnquoted(offset))
      if (startsWith("${") || startsWith("{$") || startsWith("{#")) {
        val start = offset
        if (at(offset, '$')) report(BracedSubstitution.apply, start)
        else report(BracesOutsideQuotes(_, text.substring(start, start + 2)), start)
        pastBraces()
        parts.buffer ++= text.substring(start, offset)
      } else if (at(offset, '$') && startsBare(offset)) {
        val start = offset
        marked = false
        bare().foreach(parts.reference)
        if (marked) marks ::= start
      } else if (at(offset, '$')) {
        report(StrayDollar.apply, offset)
        parts.buffer += '$'
        offset += 1
      } else {
        val c = text.charAt(offset)
        if (c == '"' || c == '`') report(QuoteInUnquotedScalar.apply, offset)
        parts.buffer += c
        offset += 1
      }
    if (ended) End
    else {
      val result = parts.result()
      (marks, result) match {
        case (List(_), Vector(reference: Reference)) => Spread(reference)
        case _ =>
          marks.reverse.foreach(report(MarkedInString.apply, _))
          Scalar(result, quoted = false)
      }
    }
  }

  /** Whether an unquoted scalar ends at `i`: at whitespace, `,`, `}` or `]`, and inside a directive's parentheses at
    * `)`.
    */
  private def endsUnquoted(i: Int): Boolean =
    isBreak(i) || at(i, ',') || at(i, '}') || at(i, ']') || inArguments && at(i, ')')

  /** A raw string in `'…'`, Perl's single quotes: `\'` and `\\` are its only escapes, and `{$` and `{#` are text. */
  private def raw(): Kind = {
    val start = offset
    offset += 1
    val value = new StringBuilder
    while (has(offset) && !at(offset, '\'') && !isNewline(offset)) {
      val escaped = rawEscape()
      escaped.foreach(value += _)
      if (escaped.isEmpty && !skipForbidden()) {
        value += text.charAt(offset)
        offset += 1
      }
    }
    if (at(offset, '\'')) {
      offset += 1
      Scalar(if (value.isEmpty) Vector.empty else Vector(Text(value.result())), quoted = true)
    } else fail(UnterminatedString(_, "'"), start)
  }

  /** `\'` or `\\` here, read; any other backslash is an ordinary character in a raw string. */
  private def rawEscape(): Option[Char] =
    if (at(offset, '\\') && (at(offset + 1, '\'') || at(offset + 1, '\\'))) {
      offset += 2
      Some(text.charAt(offset - 1))
    } else None

  /** A triple-quoted string from its opening delimiter, `"""` or `'''`: always a block, and what stands between the
    * delimiter and the end of its line are its markers and its formatter, read by [[MarkerParser]].
    */
  private def triple(start: Int, quote: Char): Kind = {
    offset = start + 3
    val (stages, formatting) = blockMarkers()
    nested += 1
    if (has(offset)) {
      offset += (if (at(offset, '\r')) 2 else 1)
      content(start, quote).fold[Kind](End)(lines => scalar(arrange(lines, stages, start), formatting))
    } else fail(UnterminatedString(_, quote.toString * 3), start)
  }

  /** The layout stages the markers on the rest of this line pick, and the formatter after them; a forbidden character
    * there is reported and left out.
    */
  private def blockMarkers(): (Vector[Stage], Option[Formatting]) = {
    val line = new StringBuilder
    val offsets = Vector.newBuilder[Int]
    while (has(offset) && !isNewline(offset))
      if (!skipForbidden()) {
        line += text.charAt(offset)
        offsets += offset
        offset += 1
      }
    offsets += offset
    new MarkerParser(
      line.result(), offsets.result(), reportHiding(_, _), source.location, transformers)
      .stages()
  }

  /** The content of a triple-quoted string up to its closing delimiter, split into lines, escapes and substitutions
    * read but no layout applied; `None` once the source has ended.
    */
  private def content(start: Int, quote: Char): Option[Vector[Line]] = {
    val lines = Vector.newBuilder[Line]
    @tailrec def loop(line: mutable.Builder[Piece, Vector[Piece]], lineStart: Int): Option[Vector[Line]] =
      if (ended || !has(offset)) {
        if (!ended) stop(UnterminatedString(_, quote.toString * 3), start)
        None
      } else {
        var run = 0
        while (at(offset + run, quote)) run += 1
        if (run >= 3) {
          // a run of more than three quotes closes at its last three
          for (_ <- 3 until run) line += Written(quote)
          offset += run
          Some(lines.result() :+ Line(lineStart, line.result()))
        } else if (isNewline(offset)) {
          lines += Line(lineStart, line.result())
          offset += (if (at(offset, '\r')) 2 else 1)
          loop(Vector.newBuilder[Piece], offset)
        } else {
          if (run > 0) {
            for (_ <- 0 until run) line += Written(quote)
            offset += run
          } else if (quote == '\'') {
            val escaped = rawEscape()
            escaped.foreach(c => line += Escaped(c.toString))
            if (escaped.isEmpty) written(line)
          } else if (at(offset, '\\')) {
            val value = new StringBuilder
            escape(value)
            if (value.nonEmpty) line += Escaped(value.result())
          } else if (startsWith("{$")) reference().foreach(line += Substituted(_))
          else if (startsWith("{#")) call().foreach(line += Substituted(_))
          else written(line)
          loop(line, lineStart)
        }
      }
    loop(Vector.newBuilder[Piece], offset)
  }

  /** A character as written, here; a forbidden one is reported and dropped instead. */
  private def written(line: mutable.Builder[Piece, Vector[Piece]]): Unit =
    if (!skipForbidden()) {
      line += Written(text.charAt(offset))
      offset += 1
    }

  /** Applies the layout stages of a block to its lines, in order, the last line being the one of the closing delimiter,
    * which is dropped with the newline before it when it holds nothing but whitespace. Trailing whitespace goes first.
    */
  private def arrange(lines: Vector[Line], stages: Vector[Stage], start: Int): Vector[Piece] = {
    val last = lines.last
    val closing = if (last.pieces.forall(isBlank)) Vector(last) else Vector.empty
    val body = (if (closing.isEmpty) lines else lines.init).map(_.trimmed)
    join(stages.foldLeft(body)((body, stage) => layout(stage, body, closing, start)))
  }

  private def layout(stage: Stage, body: Vector[Line], closing: Vector[Line], start: Int): Vector[Line] =
    stage match {
      case CommonIndent =>
        val indent = commonIndent(body.filter(_.pieces.nonEmpty) ++ closing)
        body.map(_.drop(indent))
      case StripIndent => body.map(line => line.drop(line.indent.length))
      case KeepIndent => body
      case WidthIndent(width) =>
        val opening = indentOf(start)
        body.map(line =>
          if (line.pieces.isEmpty) line else line.drop(widthIndent(line, opening, required(opening, width))))
      case Fold => fold(body)
    }

  /** The indent an explicit width asks for: the opening line's and `width` more. A width can be as large as an `Int`,
    * so the sum is capped there rather than overflowing to a negative indent; no line is that long, so every line is
    * short of it, as when the opening line has no indent.
    */
  private def required(opening: String, width: Int): Int = math.min(opening.length.toLong + width, Int.MaxValue).toInt

  /** The indent of the line holding `offset`. */
  private def indentOf(offset: Int): String = {
    var i = text.lastIndexOf('\n', offset - 1) + 1
    val from = i
    while (isSpace(text.charAt(i))) i += 1
    text.substring(from, i)
  }

  /** The longest indent `lines` share; any two of which neither is a prefix of the other are reported, at the first
    * character that differs. `lines` is never empty: it holds the closing delimiter's line, or a last line that is not
    * blank.
    */
  private def commonIndent(lines: Vector[Line]): Int = {
    var longest = ""
    lines.foreach { line =>
      val indent = line.indent
      if (!longest.startsWith(indent))
        if (indent.startsWith(longest)) longest = indent
        else report(InconsistentIndent.apply, line.start + sharedPrefix(longest, indent))
    }
    lines.map(_.indent).reduce((a, b) => a.substring(0, sharedPrefix(a, b))).length
  }

  private def sharedPrefix(a: String, b: String): Int = {
    var i = 0
    while (i < a.length && i < b.length && a.charAt(i) == b.charAt(i)) i += 1
    i
  }

  /** How much of `line`'s indent to strip under an explicit width: `required` characters, the first of them `opening`;
    * a line that falls short is reported where it does, and loses what indent it has up to that.
    */
  private def widthIndent(line: Line, opening: String, required: Int): Int = {
    val indent = line.indent
    if (indent.startsWith(opening) && indent.length >= required) required
    else {
      val short = if (indent.startsWith(opening)) indent.length else sharedPrefix(opening, indent)
      report(InsufficientIndent.apply, line.start + short)
      math.min(indent.length, required)
    }
  }

  /** Folds lines as YAML does: two lines with no indent and nothing between them become one, joined by a space, and of
    * a run of empty lines between two such lines one is dropped; a line with an indent is not folded, nor are the empty
    * lines around it.
    */
  private def fold(lines: Vector[Line]): Vector[Line] = {
    def isText(line: Line): Boolean = !isBlank(line.pieces.head) // called on non-empty lines only
    val folded = mutable.ArrayBuffer.empty[Line]
    val empty = mutable.ArrayBuffer.empty[Line]
    var afterText = false
    lines.foreach { line =>
      if (line.pieces.isEmpty) {
        empty += line
        ()
      } else {
        val text = isText(line)
        if (afterText && text && empty.isEmpty)
          folded(folded.length - 1) = folded.last.copy(pieces = (folded.last.pieces :+ Escaped(" ")) ++ line.pieces)
        else {
          folded ++= (if (afterText && text) empty.drop(1) else empty)
          folded += line
        }
        empty.clear()
        afterText = text
      }
    }
    (folded ++ empty).toVector
  }

  /** The pieces of `lines` joined with newlines. */
  private def join(lines: Vector[Line]): Vector[Piece] =
    lines.map(_.pieces).reduceOption((a, b) => (a :+ Escaped("\n")) ++ b).getOrElse(Vector.empty)

  /** A quoted scalar of `pieces`, a block's formatter to run over its value. */
  private def scalar(pieces: Vector[Piece], formatting: Option[Formatting]): Kind = {
    val parts = new Parts
    pieces.foreach {
      case Written(c) =>
        parts.buffer += c
        ()
      case Escaped(value) =>
        parts.buffer ++= value
        ()
      case Substituted(reference) => parts.reference(reference)
    }
    Scalar(parts.result(), quoted = true, formatting)
  }

  /** `{\$path}` or `{\$?path}` in quotes from its `{`, its path written as `Id.path` renders one, and a formatter after
    * a `;` if any, a chain linked by `~>`. A path that cannot be read is reported — at the space or tab, if that is
    * what broke it, at the `{$` otherwise — and skipped up to the next `}` on its line, or with none up to where the
    * string around it ends; so is a formatter that cannot be read, from where it stops fitting.
    */
  private def reference(): Option[Part] = {
    val start = offset
    offset += 2
    val optional = at(offset, '?')
    if (optional) offset += 1
    path() match {
      case Some(path) if at(offset, '}') =>
        offset += 1
        Some(Reference(path, optional, source.location(start)))
      // marked with a `*`: an error in quotes, which hold a string
      case Some(path) if at(offset, '*') && at(offset + 1, '}') =>
        offset += 2
        report(MarkedInString.apply, start)
        Some(Reference(path, optional, source.location(start)))
      // a formatter gives a string, which injects nothing
      case Some(path) if at(offset, '*') && at(offset + 1, ';') =>
        report(FormattedInjection.apply, start)
        offset += 1
        formatted(Formatted(Reference(path, optional, source.location(start)), _))
      case Some(path) if at(offset, ';') => formatted(Formatted(Reference(path, optional, source.location(start)), _))
      // a `~>` where the `;` belongs, whitespace before it if any, a `*` before that if any
      case Some(_) if arrowFrom(if (at(offset, '*')) offset + 1 else offset) >= 0 =>
        offset = arrowFrom(if (at(offset, '*')) offset + 1 else offset)
        report(ArrowBeforeFormatter.apply, offset)
        skipCall()
        None
      case _ if !ended =>
        if (has(offset) && isSpace(text.charAt(offset)))
          report(WhitespaceInSubstitution.apply, offset)
        else report(InvalidSubstitution.apply, start)
        skipCall()
        None
      case _ => None
    }
  }

  /** `{#name}` or `{#name(…)}` in quotes from its `{`, read up to the `}` by a parser of its own over the rest of the
    * line, its arguments values as anywhere: a `"` or a `}` inside an argument closes nothing; and a formatter after a
    * `;` if any, a chain linked by `~>`. One that cannot be read is reported, and skipped up to the next `}` on its
    * line.
    */
  private def call(): Option[Part] = {
    val start = offset
    nested += 1
    val lexer = new Lexer(source, transformers, limit, offset + 1, lineStop(offset + 2), known)
    lexer.masking = masking
    lexer.hideAs(this)
    val read = new Parser(lexer, depth, limit).quoted(source.location(start))
    hideAs(lexer)
    read match {
      case Right(call) =>
        offset = lexer.position
        if (at(offset, '}')) {
          offset += 1
          Some(Calling(call))
        } else formatted(formatting => Calling(call, Some(formatting)))
      case Left((errors, trusted)) =>
        reported ++= errors
        // read on from where it went wrong, or, when it ran past the string's end, from the start of the call
        offset = if (trusted) lexer.position else start + 2
        skipCall()
        None
    }
  }

  /** Past `\${`, `{$` or `{#` outside quotes, which open nothing there: up to the `}` that closes them on their line,
    * whitespace and literals included, as a formatter's or a call's arguments hold them, and the two characters alone
    * with none.
    */
  private def pastBraces(): Unit = {
    val close = closingCall(offset + 2)
    offset = if (close >= 0) close + 1 else offset + 2
  }

  /** Where the line from `from` ends for a formatter: at a line break, a forbidden character, or the end of the source.
    * Kept for the formatters after it on the line, which end there too, so that a line of many is scanned once.
    */
  private def lineStop(from: Int): Int = {
    if (from < stopFrom || from > stopAt) {
      var stop = from
      while (has(stop) && !isNewline(stop) && !isForbidden(stop)) stop += 1
      stopFrom = from
      stopAt = stop
    }
    stopAt
  }

  /** The line [[lineStop]] found last: from where it was looked for, and where it ends. */
  private var stopFrom = 0
  private var stopAt = -1

  /** The rest of a broken substitution or call in quotes, skipped: up to the next `}` on its line, or with none up to
    * where the string around it ends.
    */
  private def skipReference(): Unit = {
    val close = closingBrace()
    if (close >= 0) offset = close + 1
    else while (has(offset) && !endsAfterReference(offset)) offset += 1
  }

  /** Where the `~` of a `~>` from `from` on stands, whitespace before it if any, on the line; -1 with none: a `~>`
    * where the `;` before a formatter belongs.
    */
  private def arrowFrom(from: Int): Int = {
    var i = from
    while (has(i) && isSpace(text.charAt(i))) i += 1
    if (at(i, '~') && at(i + 1, '>')) i else -1
  }

  /** Where the `~` of a `~>` ahead of reading stands, whitespace before it if any; none with no `~>` there. */
  def arrowAhead: Option[SourceLocation] = {
    val arrow = arrowFrom(offset)
    if (arrow >= 0) Some(source.location(arrow)) else None
  }

  /** The part `part` makes of the formatter after the `;` reading stands at, read by its own rules up to the `}`: in
    * quotes, a `"` or a `}` inside an argument closes nothing. One that cannot be read, or that its arguments do not
    * bind, is reported, and the substitution or the call it follows is skipped.
    */
  private def formatted(part: Formatting => Part): Option[Part] = {
    val from = offset + 1
    val stop = lineStop(from)
    nested += 1
    val (formatting, end) =
      new FormatterParser(
        CharBuffer.wrap(text, from, stop),
        from to stop,
        reportHiding(_, _),
        source.location,
        transformers).formatter()
    offset = from + end
    formatting match {
      case Some(formatting) =>
        offset += 1
        Some(part(formatting))
      case None =>
        skipCall()
        None
    }
  }

  /** The rest of a call or a formatter in quotes that could not be read, skipped from where reading stopped: up to the
    * next `}` on its line, a quote or a brace inside a literal closing nothing, as in their arguments; with none, as a
    * broken substitution is.
    */
  private def skipCall(): Unit = {
    val close = closingCall(offset)
    if (close >= 0) offset = close + 1 else skipReference()
  }

  /** The `}` from `i` on, past literals, before the end of the line or a forbidden character; -1 with none. */
  @tailrec private def closingCall(i: Int): Int =
    if (!has(i) || isNewline(i) || isForbidden(i)) -1
    else if (at(i, '}')) i
    else if (at(i, '"') || at(i, '\'')) {
      val end = literalEnd(i + 1, text.charAt(i), escaped = false)
      if (end < 0) -1 else closingCall(end + 1)
    } else closingCall(i + 1)

  /** The quote that closes a literal from `i` on, the character after a backslash read past, before the end of the line
    * or a forbidden character; -1 with none.
    */
  @tailrec private def literalEnd(i: Int, quote: Char, escaped: Boolean): Int =
    if (!has(i) || isNewline(i) || isForbidden(i)) -1
    else if (escaped) literalEnd(i + 1, quote, escaped = false)
    else if (at(i, quote)) i
    else literalEnd(i + 1, quote, at(i, '\\'))

  /** Whether a `\$path` or a `\$?path` starts at the `$` at `i`: a key, bare or in backticks, after it, or after the
    * dots of a relative path a key or an index.
    */
  private def startsBare(i: Int): Boolean = {
    val after = if (at(i + 1, '?')) i + 2 else i + 1
    val up = dots(after, 0)
    val path = after + up
    at(path, '`') || has(path) && isNameStart(text.codePointAt(path)) || up > 0 && at(path, '[') && indexAt(path + 1)
  }

  /** How many dots stand from `i` on, `n` counted before it. */
  @tailrec private def dots(i: Int, n: Int): Int = if (at(i, '.')) dots(i + 1, n + 1) else n

  /** Whether an index and its `]` stand at `i`, after a `[`; nothing read. */
  private def indexAt(i: Int): Boolean = {
    val start = offset
    offset = i
    try index(Id.Root).isDefined
    finally offset = start
  }

  /** The dots of a path, how many, read. */
  private def up(): Int = {
    val up = dots(offset, 0)
    offset += up
    up
  }

  /** The first segment of a path after its `up` dots: a key, or after a dot an index too. */
  private def first(up: Int): Option[Id.Branch] =
    if (up > 0 && at(offset, '[')) {
      offset += 1
      index(Id.Root)
    } else key(Id.Root)

  /** `\$path` or `\$?path` from its `$`, outside quotes: it takes all it can, a `.` followed by a key and an `[index]`,
    * and stops before anything else, which is text again — `\$name.txt` is the path `name.txt`, and `"{\$name}.txt"` in
    * quotes the path `name` and the text `.txt`. A `*` right after the path marks it, and is read with it. `None` once
    * an unterminated key in backticks has ended the source.
    */
  private def bare(): Option[Part] = {
    val start = offset
    offset += 1
    val optional = at(offset, '?')
    if (optional) offset += 1
    val dots = up()
    first(dots).map { first =>
      val path = greedy(first)
      if (at(offset, '*')) {
        offset += 1
        marked = true
      }
      Reference(Path(dots, path), optional, source.location(start))
    }
  }

  /** Whether the last substitution read was marked with a `*`, `\$a*`, unquoted. */
  private var marked = false

  /** The segments of a path with no braces after `current`, as many as there are. */
  @tailrec private def greedy(current: Id.Branch): Id.Branch =
    if (at(offset, '.') && (at(offset + 1, '`') || has(offset + 1) && isNameStart(text.codePointAt(offset + 1)))) {
      offset += 1
      key(current) match {
        case Some(next) => greedy(next)
        case None => current
      }
    } else if (at(offset, '[')) {
      val bracket = offset
      offset += 1
      index(current) match {
        case Some(next) => greedy(next)
        case None =>
          offset = bracket
          current
      }
    } else current

  /** The `}` that closes a broken substitution or call: the next one on its line before the closing quote. A forbidden
    * character stops the search too, so that it is reported rather than skipped.
    */
  private def closingBrace(): Int = {
    var i = offset
    while (has(i) && !at(i, '}') && !isNewline(i) && !isForbidden(i) && !at(i, '"')) i += 1
    if (at(i, '}')) i else -1
  }

  /** With no `}` to close it, a broken substitution or call runs to the end of the string around it, a newline or a
    * forbidden character, so that one is reported rather than skipped.
    */
  private def endsAfterReference(i: Int): Boolean = at(i, '"') || isNewline(i) || isForbidden(i)

  /** A path in braces: its dots, if relative, then its first segment, then `.key` or `[index]` any number of times. */
  private def path(): Option[Path] = {
    val dots = up()
    first(dots).flatMap(segments).map(Path(dots, _))
  }

  @tailrec private def segments(current: Id.Branch): Option[Id.Branch] =
    if (at(offset, '.')) {
      offset += 1
      key(current) match {
        case Some(next) => segments(next)
        case None => None
      }
    } else if (at(offset, '[')) {
      offset += 1
      index(current) match {
        case Some(next) => segments(next)
        case None => None
      }
    } else Some(current)

  private def key(parent: Id): Option[Id.Key] =
    if (at(offset, '`')) backticked(offset).map(Id.Key(_, parent))
    else if (has(offset) && isNameStart(text.codePointAt(offset))) {
      val start = offset
      skipNameChars()
      Some(Id.Key(text.substring(start, offset), parent))
    } else None

  /** An index after its `[`: a decimal with no leading zeros, as `Id.path` prints one, or after a `-` one that is not
    * zero, counting from the end, `-1` the last element.
    */
  private def index(parent: Id): Option[Id.Index] = {
    val negative = at(offset, '-')
    if (negative) offset += 1
    val start = offset
    while (has(offset) && text.charAt(offset) >= '0' && text.charAt(offset) <= '9') offset += 1
    val digits = text.substring(start, offset)
    if (digits.isEmpty || digits.charAt(0) == '0' && (digits.length > 1 || negative) || !at(offset, ']')) None
    else if (digits.length > 10 || digits.toLong > Int.MaxValue) None
    else {
      offset += 1
      Some(Id.Index(if (negative) -digits.toInt else digits.toInt, parent))
    }
  }

  /** The parts of a scalar being read: text accumulates until a substitution closes it. */
  private final class Parts {
    val buffer = new StringBuilder
    private val parts = Vector.newBuilder[Part]

    def reference(part: Part): Unit = {
      flush()
      parts += part
      ()
    }

    def result(): Vector[Part] = {
      flush()
      parts.result()
    }

    private def flush(): Unit =
      if (buffer.nonEmpty) {
        parts += Text(buffer.result())
        buffer.clear()
      }
  }
}

private[psi] object Lexer {

  /** A position of the lexer and what it had found by then. */
  final class Mark private[Lexer] (
      val offset: Int,
      val atLineStart: Boolean,
      val afterDash: Boolean,
      val ended: Boolean,
      val reported: Int)

  /** Where a string is read, and all that what is read there depends on: where it starts, the end of what is read, the
    * levels around it, the secrets it stands in, and whether its errors name no text.
    */
  final case class Place(start: Int, until: Int, depth: Int, masking: Int, hides: Boolean)

  /** A string read: its token, where the lexer stood after it, the tail of a secret it left hidden, and its errors. */
  final class Reading(
      val kind: Kind,
      val offset: Int,
      val ended: Boolean,
      val tailFrom: Int,
      val tailTo: Int,
      val errors: List[PsiError])

  /** Whitespace inside a line: space and tab, nothing else. */
  def isSpace(c: Char): Boolean = c == ' ' || c == '\t'

  /** A control character other than tab, LF and CR, C1 and DEL included; NEL is one, with an error of its own. LF and
    * CR are line breaks, a lone CR being forbidden too.
    */
  def isControl(c: Char): Boolean = Character.getType(c) == Character.CONTROL && c != '\t' && c != '\n' && c != '\r'

  /** A character that makes source read otherwise than it parses: the bidirectional embeddings, overrides and isolates,
    * U+202A–U+202E and U+2066–U+2069; the zero-width space U+200B; the word joiner and the invisible operators,
    * U+2060–U+2064; and U+FEFF past the start of a source.
    */
  def isInvisible(c: Char): Boolean = {
    val code = c.toInt
    code >= 0x202a && code <= 0x202e || code >= 0x2066 && code <= 0x2069 || code == 0x200b ||
    code >= 0x2060 && code <= 0x2064 || code == 0xfeff
  }

  def isNameStart(cp: Int): Boolean = Character.isLetter(cp) || cp == '_'

  def isNamePart(cp: Int): Boolean =
    isNameStart(cp) || cp == '-' || {
      val kind = Character.getType(cp)
      kind == Character.DECIMAL_DIGIT_NUMBER || kind == Character.LETTER_NUMBER || kind == Character.OTHER_NUMBER
    }

  /** The escape whose backslash stands at `i` of `s`: what it gives, `None` for one outside the set, and where it ends.
    * `next` says whether a character the escape can take follows the backslash.
    */
  def readEscape(s: CharSequence, i: Int, next: Boolean): (Option[String], Int) =
    if (!next) (None, i + 1)
    else
      s.charAt(i + 1) match {
        case c @ ('"' | '`' | '\\' | '{') => (Some(c.toString), i + 2)
        case 'b' => (Some("\b"), i + 2)
        case 'f' => (Some("\f"), i + 2)
        case 'n' => (Some("\n"), i + 2)
        case 'r' => (Some("\r"), i + 2)
        case 't' => (Some("\t"), i + 2)
        case 'u' if i + 5 < s.length && s.subSequence(i + 2, i + 6).toString.forall(isHexDigit) =>
          (Some(java.lang.Integer.parseInt(s.subSequence(i + 2, i + 6).toString, 16).toChar.toString), i + 6)
        case _ => (None, i + 2)
      }

  private def isHexDigit(c: Char): Boolean = Character.digit(c, 16) >= 0

  /** What a line of a triple-quoted string holds before its layout is applied: a character as written, what an escape
    * produced — never whitespace to the layout, which comes first — or a substitution or a call.
    */
  sealed trait Piece
  private final case class Written(c: Char) extends Piece
  private final case class Escaped(value: String) extends Piece
  private final case class Substituted(reference: Part) extends Piece

  private def isBlank(piece: Piece): Boolean =
    piece match {
      case Written(c) => isSpace(c)
      case _ => false
    }

  /** A line of a triple-quoted string from `start`, its newline left out. */
  final case class Line(start: Int, pieces: Vector[Piece]) {
    def indent: String = pieces.iterator.takeWhile(isBlank).collect { case Written(c) => c }.mkString

    def drop(n: Int): Line = copy(pieces = pieces.drop(n))

    /** Without trailing whitespace; a line of nothing else becomes empty. */
    def trimmed: Line = copy(pieces = pieces.reverseIterator.dropWhile(isBlank).toVector.reverse)
  }

  /** A step of a block's layout, picked by a marker. */
  sealed trait Stage

  /** A stage that sets the indent; one per block. */
  sealed trait Indent extends Stage
  case object CommonIndent extends Indent
  case object StripIndent extends Indent
  case object KeepIndent extends Indent
  final case class WidthIndent(width: Int) extends Indent

  case object Fold extends Stage
}
