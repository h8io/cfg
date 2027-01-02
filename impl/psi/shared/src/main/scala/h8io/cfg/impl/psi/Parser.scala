package h8io.cfg.impl.psi

import h8io.cfg
import h8io.cfg.impl.psi.Parser.*
import h8io.cfg.impl.psi.Token.*

import scala.annotation.tailrec
import scala.util.control.ControlThrowable

/** Reads the syntax tree of one source by recursive descent over its tokens.
  *
  * The lexer's errors are collected as it reports them, and it goes on past them. So does the parser, at its
  * synchronisation points: a broken field, element or argument is reported, skipped to the next separator at its
  * bracket depth or to the bracket closing its container, and left out of the tree. A directive call with any error in
  * it is left out whole. An unbalanced bracket ends the source, as a fatal error of the lexer does; one that closes
  * nothing at the top level is skipped.
  */
private[psi] final class Parser(lexer: Lexer, base: Int, limit: Int) {

  /** How many errors had been reported before the last token taken through [[next]] was read. */
  private var reportedBefore = 0

  /** How many errors had been reported once the last token taken through [[next]] was read. */
  private var reportedAfter = 0

  /** Whether the last value read was an unquoted scalar, which a second word after it makes `a: foo bar`. */
  private var unquoted = false

  /** Whether the last value read held a substitution, which a value after it joins, as HOCON joins `\${a}"b"`. */
  private var substituted = false

  /** The mode the last token taken through [[next]] was read in, where skipping a broken item goes on in. */
  private var reading: Mode = KeyMode

  /** The brackets open around the token being read, innermost first; the lexer is told whether a directive's
    * parentheses are among them.
    */
  private var brackets: List[Closing] = Nil

  private def open: List[Closing] = brackets

  private def open_=(brackets: List[Closing]): Unit = {
    this.brackets = brackets
    lexer.inArguments = brackets.exists(_.kind == RightParen)
  }

  /** The keys after a dot of the dotted keys around the token being read, each a level. */
  private var dots = 0

  /** The maps and sequences opened by indentation around the token being read, each a level. */
  private var levels = 0

  /** The levels open around the token being read: those around the source, its brackets, its dotted keys and its blocks
    * opened by indentation.
    */
  private def depth: Int = base + open.size + dots + levels

  /** The containers around the token being read, innermost first: a block's region, whose lines the indentation syntax
    * counts, or none for `[…]` and `(…)`, where indentation means nothing.
    */
  private var layouts: List[Option[Region]] = Nil

  /** The column of the first token on the line of the last token taken through [[next]]. */
  private var lineColumn = 1

  /** The column that a block opened below a `:`, a tag or a `- ` ending its line must go deeper than. */
  private var deeper = 0

  /** Where a line indented less than a block stands, the block having ended there: a block further out has to have it
    * on its width, or it lands on none.
    */
  private var dedent: Option[SourceLocation] = None

  /** Where the last token read stands, to come back to before it. */
  private var before: Lexer.Mark = lexer.mark()

  /** Where the item being read starts, read from there again in another mode when its first token says to. */
  private var itemMark: Lexer.Mark = lexer.mark()

  /** Where the doc comment before the item being read stands, if it has one. */
  private var docAt: Option[SourceLocation] = None

  /** Before `token` opens a level: past the limit, the source ends there. */
  private def enter(token: Token, reported: Int = reportedAfter): Unit =
    if (depth >= limit) halt(token, DepthExceeded(token.location, limit, fatal = true), reported)

  def document(): Result[AST.Document] = {
    // the top level starts at column 1
    val statements = new Statements
    new Items(KeyMode, None, documented = true, Some(new Region(1, indented = false)), statements).read()
    Result(AST.Document(statements.read.result()), lexer.errors)
  }

  private def next(mode: Mode): Token = {
    reportedBefore = lexer.errorCount
    reading = mode
    before = lexer.mark()
    lexer.depth = depth
    val token = lexer.next(mode)
    reportedAfter = lexer.errorCount
    if (token.startsLine && token.kind != Newline) lineColumn = token.location.column
    token
  }

  /** Comes back to `mark`, after reading ahead found nothing to stop at. */
  private def rewind(mark: Lexer.Mark): Unit = {
    lexer.reset(mark)
    reportedAfter = lexer.errorCount
  }

  /** Reads past newlines without taking the tokens through [[next]]: what it finds only explains an error already
    * found, and the lexer's errors on it are none of the parser's business.
    */
  @tailrec private def skipNewlines(mode: Mode): Token = {
    val token = lexer.next(mode)
    if (token.kind == Newline) skipNewlines(mode) else token
  }

  /** Breaks the item being read at `error`, found at `token`, keeping the lexer's errors up to `reported`; the item is
    * skipped from `token` on. At the end of a source that a fatal error has ended nothing is reported but the fatal
    * error, which is the cause, and the source ends.
    */
  private def fail(token: Token, error: PsiError, reported: Int = reportedAfter): Nothing =
    if (token.kind == End && lexer.halted) throw Halt(None, lexer.errorCount)
    else throw Broken(Some(error), reported, token)

  /** Breaks the item being read at `token`, which the lexer has reported already: braces outside quotes, read as text
    * where only a substitution could stand.
    */
  private def reported(token: Token): Nothing = throw Broken(None, reportedAfter, token)

  /** Ends the source at `error`, found at `token`, keeping the lexer's errors up to `reported`. */
  private def halt(token: Token, error: PsiError, reported: Int): Nothing =
    if (token.kind == End && lexer.halted) throw Halt(None, lexer.errorCount)
    else throw Halt(Some(error), reported)

  /** Reports `error`, keeping the lexer's errors up to `reported`, and goes on. */
  private def record(error: PsiError, reported: Int = reportedAfter): Unit = {
    lexer.settle(reported, Some(error))
    reportedAfter = lexer.errorCount
  }

  /** The fields of a block, the elements of a sequence or the arguments of a directive, separated by `,` and newlines:
    * a run of newlines with at most one `,` is one separator, and a `,` with no item before it in its container is an
    * empty element.
    *
    * In a `region` the lines are counted: a line starts at the region's width, set by the first line of a `{…}` that
    * starts in it; a line further left ends a block opened by indentation, the line then read by a block further out,
    * and one that lands on no width, or goes deeper where nothing opens a block, is reported and skipped. A line
    * holding only a doc comment is not counted, the comment going with the item after it; one that starts with a doc
    * comment and goes on with its item starts where the doc comment does.
    *
    * A broken item is skipped. A bracket that closes another container than this one ends the source when any is open,
    * and is skipped when none is; in a block opened by indentation it ends the block, for a container further out to
    * close.
    *
    * @param closing
    *   the bracket that ends the container, with the location of the one that opened it; none for a document, which the
    *   end of the source ends, and for a block opened by indentation, which a line further left ends
    * @param documented
    *   whether an item may have a doc comment before it; arguments may not
    */
  private final class Items(
      mode: Mode,
      closing: Option[Closing],
      documented: Boolean,
      region: Option[Region],
      item: Item) {
    // the state of the loop is kept in fields, not in locals of `read`: an item nested in another recurses through
    // `read`, and the smaller its frame, the less stack each level costs
    private val indented = region.exists(_.indented)
    private var separated = true
    private var afterItem = false
    private var mark = lexer.mark()
    private var token = next(mode)
    private var done = false
    // the doc comment waiting for its item, with where it starts
    private var doc: Option[(Token, Lexer.Mark)] = None

    private def advance(): Unit = {
      mark = lexer.mark()
      token = next(mode)
    }

    private def misplaced(): Unit = {
      // at the end a fatal error made, the doc comment may have stood before what it cut off
      doc.foreach(doc => if (token.kind != End || !lexer.halted) record(MisplacedDocComment(doc._1.location)))
      doc = None
    }

    // a block opened by indentation ends before `token`, and before the doc comment waiting for it
    private def end(): Unit = {
      rewind(doc.fold(mark)(_._2))
      doc = None
      done = true
    }

    // a line starts at `start`: its first token, or the doc comment it starts with when its item goes on after it;
    // whether the item on it is to be read
    private def lined(region: Region, start: SourceLocation): Boolean = {
      val column = start.column
      if (region.width < 0) region.width = column
      if (column == region.width) true
      else {
        if (column < region.width && region.indented) {
          dedent = Some(start)
          end()
        } else {
          // its doc comment is skipped with the line it documents
          doc = None
          record(
            if (column < region.width || dedent.contains(start)) MisalignedIndent(start) else UnexpectedIndent(start))
          token = skipLine(token, mode, textParen)
          mark = lexer.remark(before)
        }
        false
      }
    }

    // whether a `)` is text here, as `atItem` tells: in a block opened by indentation, outside a call's arguments
    private def textParen: Boolean = indented && !lexer.inArguments

    // whether `token` starts an item, everything else it stands for taken care of
    private def atItem(): Boolean =
      token.kind match {
        case Newline =>
          separated = true
          advance()
          false
        case Comma =>
          misplaced()
          if (!afterItem) record(EmptyElement(token.location))
          afterItem = false
          separated = true
          advance()
          false
        case End =>
          closing match {
            case Some(closing) => halt(token, unclosed(closing), reportedAfter)
            case None if indented => end()
            case None =>
              misplaced()
              done = true
          }
          false
        case RightBrace | RightBracket | RightParen if indented && open.exists(_.kind == token.kind) =>
          end()
          false
        // in a block opened by indentation a `)` outside a call's arguments starts a value, which it is the text of
        case RightBrace | RightBracket | RightParen if closes(token) || !indented =>
          misplaced()
          if (closing.exists(_.kind == token.kind)) done = true
          else if (open.isEmpty) {
            record(UnmatchedBracket(token.location, bracket(token), fatal = false))
            advance()
          } else closedElsewhere(token, reportedAfter)
          false
        case DocComment(_) if documented && (separated || token.startsLine) =>
          misplaced()
          doc = Some((token, mark))
          advance()
          false
        case DocComment(_) =>
          misplaced()
          record(MisplacedDocComment(token.location))
          advance()
          false
        case _ =>
          region match {
            case Some(region) if token.startsLine => lined(region, token.location)
            case Some(region) =>
              doc match {
                case Some((comment, _)) if comment.startsLine => lined(region, comment.location)
                case _ => true
              }
            case None => true
          }
      }

    // the item at `token`, its doc comment taken; what it is followed by checked first
    private def take(): Option[String] = {
      // a line starts with the item, or with the doc comment before it
      val starts = token.startsLine || doc.exists(_._1.startsLine)
      val text = doc.collect { case (Token(DocComment(text), _, _, _), _) => text }
      docAt = doc.map(_._1.location)
      itemMark = mark
      doc = None
      // a line that starts after a block opened by indentation is separated from the item that opened it
      if (!separated && !starts) afterValue(token, mode, mark)
      text
    }

    def read(): Unit = {
      open = closing.toList ++ open
      layouts = region :: layouts
      try
        while (!done)
          // the item is read here rather than in a helper: an item nested in another recurses through this method
          if (atItem()) {
            try {
              item(token, take())
              advance()
            } catch {
              case Broken(error, reported, at) =>
                lexer.settle(reported, error)
                reportedAfter = lexer.errorCount
                token = skip(at, mode, textParen)
                // what was reported stays, should a block opened by indentation end before the token
                mark = lexer.remark(before)
              case Dropped => advance()
            }
            afterItem = true
            separated = false
          }
      catch {
        case Halt(error, reported) if closing.isEmpty && !indented => lexer.settle(reported, error)
      } finally {
        open = open.drop(closing.size)
        layouts = layouts.tail
      }
    }
  }

  /** Skips the rest of a line from `token`, which is part of it, to the newline, closing bracket or end after it; a `)`
    * is passed over when `textParen` makes it text.
    */
  @tailrec private def skipLine(token: Token, context: Mode, textParen: Boolean): Token = {
    val found = skip(token, context, textParen)
    if (found.kind == Comma) skipLine(lexer.next(context), context, textParen) else found
  }

  /** A bracket, `token`, that closes none of the brackets open: an unclosed bracket when it closes one further out, a
    * bracket closing nothing otherwise, either ending the source.
    */
  private def closedElsewhere(token: Token, reported: Int): Nothing =
    if (open.exists(_.kind == token.kind)) halt(token, unclosed(open.head), reported)
    else halt(token, UnmatchedBracket(token.location, bracket(token), fatal = true), reported)

  /** The bracket `closing` closes, never closed. */
  private def unclosed(closing: Closing): UnclosedBracket =
    UnclosedBracket(
      closing.opening,
      closing.kind match {
        case RightBrace => '{'
        case RightBracket => '['
        case _ => '('
      })

  /** A closing bracket as written. */
  private def bracket(token: Token): Char =
    token.kind match {
      case RightBrace => '}'
      case RightBracket => ']'
      case _ => ')'
    }

  /** Skips a broken item from `token`, which is part of it, to the separator, closing bracket or end after it at the
    * same bracket depth, and answers that. The item is in a container whose items start in `context` and goes on in the
    * mode the parser read last.
    *
    * What the lexer finds on the way is forgotten, a fatal error but excepted: the tokens are read in a guessed mode,
    * and the parser cannot tell what they were meant to be.
    *
    * @param textParen
    *   whether a `)` is text of the item rather than a bracket, as in a block opened by indentation outside a call's
    *   arguments: stopping at one, the skipping would come back to it without having moved
    */
  private def skip(token: Token, context: Mode, textParen: Boolean): Token = {
    val reported = lexer.errorCount
    @tailrec def loop(token: Token, mode: Mode): Token =
      token.kind match {
        case Newline | Comma | End | RightBrace | RightBracket => token
        case RightParen if !textParen => token
        case _ =>
          val after = skipOver(token, context, mode, reported)
          before = lexer.mark()
          loop(lexer.next(after), after)
      }
    val found = loop(token, reading)
    lexer.settle(reported, None)
    reportedAfter = lexer.errorCount
    found
  }

  /** Skips past `token`, read in `mode` in a container whose items start in `context`: a container it opens with
    * everything in it, the arguments of a directive it names, `(` on the directive's line. Answers the mode to read on
    * in, as the parser would: in a block, a value after `:`, `:=` or `=`, a key after a separator.
    */
  private def skipOver(token: Token, context: Mode, mode: Mode, reported: Int): Mode =
    token.kind match {
      case LeftBrace =>
        enter(token, reported)
        skipNested(Closing(RightBrace, token.location), KeyMode, reported)
        mode
      case LeftBracket =>
        enter(token, reported)
        skipNested(Closing(RightBracket, token.location), ValueMode, reported)
        mode
      case LeftParen =>
        enter(token, reported)
        skipNested(Closing(RightParen, token.location), KeyMode, reported)
        mode
      case Directive(_) =>
        // arguments apart from the name on its line are its still, or their separators would end the skipping
        val mark = lexer.mark()
        val paren = lexer.next(KeyMode)
        if (paren.kind == LeftParen) {
          enter(paren, reported)
          skipNested(Closing(RightParen, paren.location), KeyMode, reported)
        } else lexer.reset(mark)
        mode
      case Newline | Comma => context
      case Colon | Replace | Equals if context == KeyMode => ValueMode
      case _ => mode
    }

  /** Skips to the bracket that closes `closing`'s, its items starting in `context`; the end of the source or a wrong
    * bracket first ends it.
    */
  private def skipNested(closing: Closing, context: Mode, reported: Int): Unit = {
    open = closing :: open
    @tailrec def loop(mode: Mode): Unit = {
      val token = lexer.next(mode)
      token.kind match {
        case kind if kind == closing.kind => ()
        case End => halt(token, unclosed(closing), reported)
        case RightBrace | RightBracket | RightParen => closedElsewhere(token, reported)
        case _ => loop(skipOver(token, context, mode, reported))
      }
    }
    loop(context)
    open = open.tail
  }

  /** Something other than a separator after an item, `token`, read from `mark`.
    *
    * In a block that is a second field on the line, or a second word of a value, told apart by whether a field starts
    * there, read ahead in key mode. The word is then read again from `mark` in value mode, last, so that what the lexer
    * reports is a value's — in key mode it may find an invalid key in a word of a value — and stays as found.
    */
  private def afterValue(token: Token, mode: Mode, mark: Lexer.Mark): Nothing =
    mode match {
      case KeyMode =>
        lexer.reset(mark)
        val field = lexer.next(KeyMode).kind.isInstanceOf[Name] && lexer.fieldAhead()
        lexer.reset(mark)
        val word = next(ValueMode)
        // a word with a substitution in it starts no field, keys being never computed
        val error =
          if (field && !substitutes(word)) MissingSeparator(word.location, described(word.kind))
          else wordError(word, inBlock = true)
        fail(word, explain(error))
      case ValueMode => fail(token, explain(wordError(token, inBlock = false)))
    }

  /** A second value after one: joined, as HOCON joins them, when either holds a substitution; a second word of an
    * unquoted scalar in a block; two values with no separator otherwise.
    */
  private def wordError(word: Token, inBlock: Boolean): PsiError =
    word.kind match {
      case Scalar(_, _, _) if substituted || substitutes(word) => JoinedValues(word.location)
      case Scalar(parts, quoted, _) if inBlock && unquoted =>
        SpaceInValue(word.location, shown(parts, quoted))
      case _ => MissingSeparator(word.location, described(word.kind))
    }

  /** `error`, the lexer's errors on the word it is about that it explains forgotten: a quote inside a word joined to a
    * value is where HOCON's `"a"\${b}"c"` meant a value to start or end, and goes once the parts are one string.
    */
  private def explain(error: PsiError): PsiError = {
    if (error.isInstanceOf[JoinedValues]) {
      lexer.forget(reportedBefore)(_.isInstanceOf[QuoteInUnquotedScalar])
      reportedAfter = lexer.errorCount
    }
    error
  }

  private def substitutes(token: Token): Boolean =
    token.kind match {
      case Scalar(parts, _, _) => parts.exists(Token.substitutes)
      case _ => false
    }

  /** A statement that starts with anything but a key, which [[Statements]] reads with [[keys]] itself. */
  private def statement(first: Token, doc: Option[String]): AST.Statement =
    first.kind match {
      // among the fields of a block a call or a substitution alone injects when marked with a `*`
      case Directive(name) =>
        val (read, marked) = call(first, name)
        if (marked) AST.DirectiveStatement(read, doc)
        else {
          record(UnmarkedInjection(first.location))
          throw Dropped
        }
      case Spread(reference) => AST.InjectionStatement(reference.path, reference.optional, first.location, doc)
      case Secret =>
        // what it marks is read as a secret, as a value is
        lexer.masking += 1
        var below = false
        try {
          val token = next(KeyMode)
          below = token.kind == Newline
          token.kind match {
            case Spread(reference) =>
              AST.InjectionStatement(reference.path, reference.optional, token.location, doc, secret = true)
            case Directive(name) =>
              val (read, marked) = call(token, name)
              if (marked) AST.DirectiveStatement(read, doc, secret = true)
              else fail(token, UnmarkedInjection(token.location))
            case _ => fail(token, SecretAmongFields(first.location))
          }
        } finally unmasked(below)
      case Scalar(Vector(_: Reference), false, _) => fail(first, UnmarkedInjection(first.location))
      // key mode reads a `$` as a substitution, and `${` as the text the lexer reported it is
      case Scalar(parts, false, _) if !parts.exists(Token.substitutes) => reported(first)
      case Scalar(_, false, _) => fail(first, MisplacedInjection(first.location))
      case Tag(_) => fail(first, TagBeforeKey(first.location))
      case Scalar(parts, _, _) => fail(first, QuotedKey(first.location, shown(parts, quoted = true)))
      case _ => fail(first, ExpectedKey(first.location, described(first.kind)))
    }

  /** The rest of a field after its first key; `rest` holds the keys after the first, last first.
    *
    * The keys after a dot are counted in [[dots]] here rather than by a helper taking the value by name: a value nested
    * in a value recurses through this method, and every frame on that path costs stack at each level.
    */
  @tailrec private def keys(head: AST.Key, rest: List[AST.Key], doc: Option[String]): AST.Field = {
    val mark = lexer.mark()
    val token = next(KeyMode)
    token.kind match {
      case Dot =>
        dots += rest.size
        try enter(token)
        finally dots -= rest.size
        keys(head, dotted(token) :: rest, doc)
      case Colon | Replace | LeftBrace =>
        if (token.kind != LeftBrace) below(lineColumn)
        dots += rest.size
        val read =
          try if (token.kind == LeftBrace) block(token, None) else value(next(ValueMode), None)
          finally dots -= rest.size
        val operator = if (token.kind == Replace) AST.Operator.Replace else AST.Operator.Merge
        AST.Field(::(head, rest.reverse), operator, read, doc)
      case Tag(_) => fail(token, TagAfterKey(token.location))
      case Newline =>
        val after = skipNewlines(KeyMode)
        if (after.kind == LeftBrace) fail(after, BraceOnNextLine(after.location))
        lexer.reset(mark)
        fail(next(KeyMode), ExpectedColon(token.location, described(token.kind)))
      case DocComment(_) => fail(token, MisplacedDocComment(token.location))
      case _ => fail(token, ExpectedColon(token.location, described(token.kind)))
    }
  }

  /** The key after `dot`, which touches it on both sides. */
  private def dotted(dot: Token): AST.Key = {
    if (dot.spaced) fail(dot, SpaceAroundDot(dot.location))
    val token = next(KeyMode)
    token.kind match {
      case Name(name, _) =>
        if (token.spaced) fail(token, SpaceAroundDot(dot.location))
        AST.Key(name, token.location)
      // a substitution, which key mode reads as one for an injection: a key is never computed
      case Scalar(parts, false, _) if !parts.exists(Token.substitutes) => reported(token)
      case Scalar(parts, false, _) => fail(token, InvalidKey(token.location, shown(parts, quoted = false)))
      case Scalar(parts, _, _) => fail(token, QuotedKey(token.location, shown(parts, quoted = true)))
      case _ => fail(token, ExpectedKey(token.location, described(token.kind)))
    }
  }

  /** A value from `token`, after the tag already read before it; a second one is reported. */
  @tailrec private def value(token: Token, tag: Option[cfg.Tag]): AST.Value =
    token.kind match {
      case Tag(name) =>
        if (tag.isDefined) record(SecondTag(token.location))
        value(next(ValueMode), tag.orElse(Some(cfg.Tag(name, token.location))))
      case Secret => secret(token, tag)
      case Scalar(parts, quoted, formatting) =>
        val value = scalar(token, parts, quoted, tag)
        formatting.fold(value)(AST.FormattedBlock(value, _))
      case Spread(reference) =>
        ended()
        AST.Contents(AST.Injected.Referring(reference), tag, token.location)
      case LeftBrace => block(token, tag)
      case LeftBracket =>
        enter(token)
        val elements = new SequenceElements
        new Items(ValueMode, Some(Closing(RightBracket, token.location)), documented = true, None, elements).read()
        ended()
        AST.Sequence(elements.read.result(), tag, token.location)
      case Directive(name) =>
        val (read, marked) = call(token, name)
        if (marked) AST.Contents(AST.Injected.Calling(read), tag, token.location) else AST.DirectiveValue(read, tag)
      case Name(_, _) => fail(token, BacktickedValue(token.location))
      // inside `[…]` indentation means nothing, and a value goes on its tag's line
      case Newline if layouts.headOption.flatten.isEmpty =>
        val after = skipNewlines(ValueMode)
        after.kind match {
          case Scalar(_, _, _) | LeftBrace | LeftBracket | Tag(_) | Directive(_) | Name(_, _) =>
            fail(after, ValueOnNextLine(after.location))
          // a separator, a closing bracket, the end or a doc comment, where skipping stops or which it drops
          case _ => fail(after, MissingValue(token.location, described(token.kind)))
        }
      case Newline => indented(token, tag).result()
      case DocComment(_) => fail(token, MisplacedDocComment(token.location))
      case _ => fail(token, MissingValue(token.location, described(token.kind)))
    }

  /** The value after `mark`, a `!`, with the tag written before it, its every scalar secret: anything but a bare value,
    * a second `!` or a tag.
    */
  private def secret(mark: Token, tag: Option[cfg.Tag]): AST.Value = {
    // what it marks is read as a secret, its errors naming none of its text
    lexer.masking += 1
    // a block below ends where a later line starts, and has no tail
    var below = false
    try {
      val token = next(ValueMode)
      below = token.kind == Newline
      token.kind match {
        case Secret => fail(token, SecondSecret(token.location))
        case Tag(_) => fail(token, SecretBeforeTag(token.location))
        case Scalar(parts, false, _) if !parts.exists(Token.substitutes) =>
          fail(token, SecretBareValue(mark.location, described(token.kind)))
        case _ => AST.Secret(value(token, tag))
      }
    } finally unmasked(below)
  }

  /** What a `!` marks has been read, or is broken: the rest of its line is hidden, where a quote not escaped in a
    * secret leaves the rest of it, unless it stands in a block `below`.
    */
  private def unmasked(below: Boolean): Unit = {
    lexer.masking -= 1
    if (!below) lexer.hideTail()
  }

  /** What the token read last is, for an error: its text hidden inside a value marked secret, or after it on its line.
    */
  private def described(kind: Kind): String = if (lexer.hides) Token.masked(kind) else Token.describe(kind)

  /** The text of the token read last, for an error, hidden as [[described]] hides it. */
  private def shown(parts: Vector[Part], quoted: Boolean): String =
    if (lexer.hides) Message.Hidden else written(parts, quoted)

  /** A scalar: a substitution when it is one unquoted `\$path` and nothing else, a concatenation when it holds a
    * substitution or a call otherwise, `null` when it is that word unquoted.
    */
  private def scalar(token: Token, parts: Vector[Part], quoted: Boolean, tag: Option[cfg.Tag]): AST.Value = {
    unquoted = !quoted
    substituted = parts.exists(Token.substitutes)
    parts match {
      case Vector(Reference(path, optional, _)) if !quoted => AST.Substitution(path, optional, tag, token.location)
      case _ if substituted => AST.Concatenation(parts, tag, token.location)
      case _ =>
        val value = text(parts)
        if (!quoted && value == "null") AST.Null(tag, token.location) else AST.Scalar(value, tag, token.location)
    }
  }

  /** Sets the column a block opened below the value about to be read goes deeper than: that of the block it stands in,
    * or of the line, `column`, if that goes deeper still.
    */
  private def below(column: Int): Unit =
    deeper = layouts.headOption.flatten.fold(column)(region => math.max(region.width, column))

  /** The block below `newline`, which ends the line of a `:`, a tag or a `- `, indented deeper than [[deeper]], with
    * `tag` written before it; with no line deeper, an error. The caller reads it, so that this method's frame is gone
    * by then: a value nested in a value recurses through the reading.
    */
  private def indented(newline: Token, tag: Option[cfg.Tag]): Content = {
    val threshold = deeper
    val mark = lexer.mark()
    // the first token of the block, and where its line starts: at the doc comment that starts it, if one does
    @tailrec def first(comment: Option[SourceLocation]): (Token, SourceLocation) = {
      val token = lexer.next(KeyMode)
      token.kind match {
        case Newline => first(None)
        case DocComment(_) => first(comment.orElse(Some(token.location)))
        case _ => (token, comment.getOrElse(token.location))
      }
    }
    val (after, start) = first(None)
    // a fatal error ahead ends the source, and is all that is reported
    if (after.kind == End && lexer.halted) fail(after, NothingIndented(newline.location))
    rewind(mark)
    after.kind match {
      case End => fail(newline, NothingIndented(newline.location))
      case RightBrace | RightBracket | RightParen if closes(after) => fail(newline, NothingIndented(newline.location))
      case _ if start.column <= threshold => fail(newline, NothingIndented(newline.location))
      case _ => new Content(start, tag, start.column)
    }
  }

  /** A block opened by indentation, its first token, or the doc comment before it on its line, at `at`, the lines of
    * its block starting at its column: a map, a sequence of `- ` elements, or one value, which takes `tag` too. A line
    * with no `- ` is a field's place: a substitution or a call alone there injects when marked with a `*`, and two or
    * more lines of values make a map when any is a substitution or a call. The first item on its line goes below to a
    * block deeper than `first`, as it would after a `- `.
    */
  private final class Content(at: SourceLocation, tag: Option[cfg.Tag], first: Int) extends Item {
    // the state of the block is kept in fields, not in locals: a value nested in a value recurses through `apply` and
    // `result`, and the smaller their frames, the less stack each level costs
    private val elements = Vector.newBuilder[AST.Element]
    private val fields = Vector.newBuilder[AST.Statement]
    // a value with its doc comment, where that stands, and its first token
    private val values = Vector.newBuilder[(AST.Value, Option[(String, SourceLocation)], Token)]
    private var kind: BlockKind = Unknown
    private var counted = false
    private var read = 0
    // whether a value read so far is a substitution or a call, which a second makes a fields' place
    private var injecting = false
    // a map or a sequence is a level, which a block turns out to be once
    private def opens(token: Token): Unit = {
      enter(token)
      levels += 1
      counted = true
    }
    // a value alone on its line among fields: an injection, marked, with no tag before it
    private def field(value: AST.Value, doc: Option[String], at: Token): Unit = placed(value, doc, at, secret = false)
    private def placed(value: AST.Value, doc: Option[String], at: Token, secret: Boolean): Unit =
      value match {
        case AST.Contents(_, Some(_), _) => record(TaggedInjection(at.location))
        case AST.Contents(AST.Injected.Referring(r), _, _) =>
          fields += AST.InjectionStatement(r.path, r.optional, r.location, doc, secret)
          ()
        case AST.Contents(AST.Injected.Calling(call), _, _) =>
          fields += AST.DirectiveStatement(call, doc, secret)
          ()
        case AST.Secret(marked) => placed(marked, doc, at, secret = true)
        case _: AST.Substitution | _: AST.DirectiveValue => record(UnmarkedInjection(at.location))
        case _ => record(ValueAmongFields(at.location))
      }
    // a value alone on its line among `- ` elements, which start with one
    private def element(at: Token): Unit = record(UndashedElement(at.location))
    // the block turns out to be `to`, the values read before placed in it
    private def becomes(token: Token, to: BlockKind)(place: (AST.Value, Option[String], Token) => Unit): Unit =
      if (kind != to) {
        opens(token)
        kind = to
        values.result().foreach { case (value, doc, at) => place(value, doc.map(_._1), at) }
        values.clear()
      }

    def apply(token: Token, doc: Option[String]): Unit = {
      val doced = docAt
      val threshold = if (read == 0) first else at.column
      read += 1
      token.kind match {
        case Dash if kind == Fields => fail(token, MixedBlock(token.location))
        case Dash =>
          becomes(token, Elements)((_, _, at) => element(at))
          elements += dashed(token, doc)
          ()
        case Name(name, _) if lexer.fieldAhead() =>
          if (kind == Elements) fail(token, MixedBlock(token.location))
          becomes(token, Fields)(field)
          // the field read here, not through `statement`: a value nested in a value recurses through this
          fields += keys(AST.Key(name, token.location), Nil, doc)
          ()
        case _ =>
          val start = itemMark
          // tags or a `!` alone on their line, their value in a block below: a block in a block, which counts as a
          // level
          var below = false
          if (tagged(token)) {
            val ahead = lexer.mark()
            val after = next(KeyMode)
            if (after.kind.isInstanceOf[Name] && lexer.fieldAhead()) fail(after, TagBeforeField(token.location))
            below = after.kind == Newline
            rewind(ahead)
          }
          rewind(start)
          deeper = threshold
          val first = next(ValueMode)
          if (below) {
            enter(first)
            levels += 1
          }
          val value =
            try Parser.this.value(first, None)
            finally if (below) levels -= 1
          kind match {
            case Fields => field(value, doc, first)
            case Elements => element(first)
            case _ =>
              kind = Values
              values += ((value, doc.zip(doced), first))
              if (injects(value)) injecting = true
              // two or more, a substitution or a call among them: lines with no `- `, which are fields' places, the
              // block a map, and a level from here, counted as one a field opens is
              if (read > 1 && injecting) becomes(first, Fields)(field)
          }
      }
    }

    def result(): AST.Value = {
      try new Items(KeyMode, None, documented = true, Some(new Region(at.column, indented = true)), this).read()
      finally if (counted) levels -= 1
      ended()
      kind match {
        case Elements => AST.Sequence(elements.result(), tag, at)
        case Fields => AST.Block(fields.result(), tag, at)
        case _ =>
          val all = values.result()
          all match {
            case (value, doc, start) +: rest =>
              // the tag after the key and one before the value are two on one value
              if (tag.isDefined && value.tag.isDefined) record(SecondTag(start.location))
              doc.foreach { case (_, at) => record(MisplacedDocComment(at)) }
              rest.foreach { case (_, _, at) => record(SecondValue(at.location)) }
              lone(value, tag)
            // every item broken, and reported
            case _ => AST.Block(Vector.empty, tag, at)
          }
      }

    }
  }

  /** Whether `value` is a substitution or a call, marked or not, which alone on its line stands in a field's place. */
  private def injects(value: AST.Value): Boolean =
    value match {
      case _: AST.Contents | _: AST.Substitution | _: AST.DirectiveValue => true
      case AST.Secret(marked) => injects(marked)
      case _ => false
    }

  /** Whether `token` is a tag or a `!`; the tags and marks from it on are read past, however many, with no recursion.
    */
  private def tagged(token: Token): Boolean =
    token.kind match {
      case Tag(_) | Secret =>
        pastTags()
        true
      case _ => false
    }

  /** Reads past the tags and marks ahead, up to the first token that is neither. */
  @tailrec private def pastTags(): Unit = {
    val mark = lexer.mark()
    next(KeyMode).kind match {
      case Tag(_) | Secret => pastTags()
      case _ => rewind(mark)
    }
  }

  /** One value alone in a block opened by indentation, which takes the `tag` written before the block when it has none
    * of its own, a second being reported before: a substitution or a call alone after a key or a `- ` is its value,
    * whole.
    */
  private def lone(value: AST.Value, tag: Option[cfg.Tag]): AST.Value =
    value match {
      case v: AST.DirectiveValue => v.copy(tag = v.tag.orElse(tag))
      case v: AST.Scalar => v.copy(tag = v.tag.orElse(tag))
      case v: AST.Null => v.copy(tag = v.tag.orElse(tag))
      case v: AST.Block => v.copy(tag = v.tag.orElse(tag))
      case v: AST.Sequence => v.copy(tag = v.tag.orElse(tag))
      case v: AST.Substitution => v.copy(tag = v.tag.orElse(tag))
      case v: AST.Contents => v.copy(tag = v.tag.orElse(tag))
      case v: AST.Concatenation => v.copy(tag = v.tag.orElse(tag))
      case AST.FormattedBlock(inner, formatting) => AST.FormattedBlock(lone(inner, tag), formatting)
      case AST.Secret(marked) => AST.Secret(lone(marked, tag))
    }

  /** An element after its `- `, `dash`: a value on the dash's line, the lines of a block it opens aligned under its
    * first token, or below it, deeper than the dash.
    */
  private def dashed(dash: Token, doc: Option[String]): AST.Element = {
    val mark = lexer.mark()
    val first = next(KeyMode)
    deeper = dash.location.column
    first.kind match {
      case Newline => listed(indented(first, None).result(), doc)
      case End | Comma | RightBrace | RightBracket | RightParen if closes(first) =>
        fail(first, MissingValue(first.location, described(first.kind)))
      case _ =>
        rewind(mark)
        listed(new Content(first.location, None, dash.location.column).result(), doc)
    }
  }

  /** Whether `token`, a closing bracket read in key mode, closes one: a `)` does only among a call's arguments, and
    * elsewhere is text, which starts a value as it does in value mode.
    */
  private def closes(token: Token): Boolean = token.kind != RightParen || lexer.inArguments

  private def block(open: Token, tag: Option[cfg.Tag]): AST.Block = {
    enter(open)
    val statements = new Statements
    new Items(
      KeyMode, Some(Closing(RightBrace, open.location)), documented = true, Some(new Region(-1, indented = false)),
      statements).read()
    ended()
    AST.Block(statements.read.result(), tag, open.location)
  }

  /** After a container or a directive, a word that follows is no second word of a scalar. */
  private def ended(): Unit = {
    unquoted = false
    substituted = false
  }

  /** An element in `[…]`, where a substitution or a call is an injection of what it finds or gives. */
  private def sequenceElement(first: Token, doc: Option[String]): AST.Element = listed(value(first, None), doc)

  /** An element read as `value`: one, or marked with a `*` the elements of a sequence, which have no place for a tag
    * written before it.
    */
  private def listed(value: AST.Value, doc: Option[String]): AST.Element =
    value match {
      case AST.Secret(contents: AST.Contents) =>
        val element = listed(contents, doc)
        element.copy(value = AST.Secret(element.value))
      case AST.Contents(_, Some(_), location) =>
        record(TaggedInjection(location))
        throw Dropped
      case AST.Contents(AST.Injected.Referring(r), _, _) =>
        AST.Element(AST.Substitution(r.path, r.optional, None, r.location), doc, AST.Put.Elements)
      case AST.Contents(AST.Injected.Calling(call), _, _) =>
        AST.Element(AST.DirectiveValue(call, None), doc, AST.Put.Elements)
      case _ => AST.Element(value, doc)
    }

  /** The fields of a block, collected as they are read. */
  private final class Statements extends Item {
    val read: collection.mutable.Builder[AST.Statement, Vector[AST.Statement]] = Vector.newBuilder

    def apply(first: Token, doc: Option[String]): Unit = {
      // a field read here, not through `statement`: a value nested in a value recurses through this
      read +=
        (first.kind match {
          case Name(name, _) => keys(AST.Key(name, first.location), Nil, doc)
          case _ => statement(first, doc)
        })
      ()
    }
  }

  /** The elements of a sequence in `[…]`, collected as they are read. */
  private final class SequenceElements extends Item {
    val read: collection.mutable.Builder[AST.Element, Vector[AST.Element]] = Vector.newBuilder

    def apply(first: Token, doc: Option[String]): Unit = {
      read += sequenceElement(first, doc)
      ()
    }
  }

  /** A directive from its `#name` token, the last one read: with its arguments when a `(` touches the name, with none
    * when nothing does — a `(` apart from the name, on its line or a later one, is an error.
    *
    * A call with any error in it, its name's or its arguments', is read to its end and then left out, its item with it:
    * a handler must not run on arguments that are not what was meant.
    */
  private def call(directive: Token, name: String): (AST.Call, Boolean) = {
    val before = reportedBefore
    val read =
      // a `*` touching the name marks a call with no arguments
      if (lexer.marker()) None
      else {
        val mark = lexer.mark()
        val token = next(KeyMode)
        token.kind match {
          case LeftParen if !token.spaced =>
            enter(token)
            Some(arguments(token))
          case LeftParen => fail(token, DetachedArguments(token.location))
          case Newline =>
            val after = skipNewlines(KeyMode)
            if (after.kind == LeftParen) fail(after, DetachedArguments(after.location))
            rewind(mark)
            Some(Vector.empty)
          case _ =>
            rewind(mark)
            Some(Vector.empty)
        }
      }
    // a `*` touching the `)` marks a call with arguments
    val marked = read.isEmpty || lexer.marker()
    ended()
    if (lexer.errorCount > before) throw Dropped
    (AST.Call(name, read.getOrElse(Vector.empty), directive.location), marked)
  }

  /** The arguments after `open`, positional ones first and no name twice. Each one out of place is reported as it is
    * read, so that an error further on that ends the source does not hide it.
    */
  private def arguments(open: Token): Vector[AST.Argument] = {
    var named = Set.empty[String]
    val arguments = Vector.newBuilder[AST.Argument]
    new Items(
      KeyMode,
      Some(Closing(RightParen, open.location)),
      documented = false,
      None,
      new Item {
        def apply(first: Token, doc: Option[String]): Unit = {
          val read = argument(first)
          read.name match {
            case Some(name) =>
              if (named(name)) record(DuplicateArgument(read.location, name), lexer.errorCount)
              named += name
            case None => if (named.nonEmpty) record(PositionalAfterNamed(read.location), lexer.errorCount)
          }
          arguments += read
          ()
        }
      }
    ).read()
    arguments.result()
  }

  /** `name: value`, `name { … }`, or a value alone, any a field can have; `name = value` is an error that says to write
    * `:`, and so is a `*` at the top, an argument having nothing to inject into.
    */
  private def argument(first: Token): AST.Argument =
    first.kind match {
      case Name(name, quoted) =>
        val mark = lexer.mark()
        val token = next(KeyMode)
        token.kind match {
          case Colon => AST.Argument(Some(name), whole(value(next(ValueMode), None)), first.location)
          case LeftBrace => AST.Argument(Some(name), block(token, None), first.location)
          case Equals => fail(token, EqualsInArgument(token.location))
          case _ =>
            rewind(mark)
            if (quoted) fail(first, BacktickedValue(first.location))
            positional()
        }
      // what value mode would read as text
      case Equals | Colon | Replace => fail(first, ExpectedArgument(first.location, described(first.kind)))
      case _ => positional()
    }

  /** A value alone, read again from the start of its item in value mode: key mode reads a word as a name. */
  private def positional(): AST.Argument = {
    rewind(itemMark)
    val token = next(ValueMode)
    token.kind match {
      case Dash => fail(token, ExpectedArgument(token.location, described(token.kind)))
      case _ => AST.Argument(None, whole(value(token, None)), token.location)
    }
  }

  /** An argument's value, which a `*` cannot mark, after a `!` either: it is reported, and the call left out. */
  private def whole(value: AST.Value): AST.Value =
    value match {
      case AST.Contents(_, _, location) =>
        record(InjectedArgument(location))
        throw Dropped
      case AST.Secret(AST.Contents(_, _, location)) =>
        record(InjectedArgument(location))
        throw Dropped
      case _ => value
    }

  /** A call in quotes, `{#name}` or `{#name(…)}`, read from its `#` up to the `}` that closes it or the `;` of a
    * formatter, at `location`, its `{`, reading stopping before either; or the errors that it cannot be read with,
    * reading stopping where they were found, and `false` when it ran on past the end of the string, so that nothing it
    * read can be trusted.
    */
  def quoted(location: SourceLocation): Either[(List[PsiError], Boolean), AST.Call] =
    try {
      val token = next(KeyMode)
      token.kind match {
        case Directive(name) if lexer.errorCount == 0 =>
          val (call, marked) = this.call(token, name)
          if (marked) record(if (lexer.ahead(';')) FormattedInjection(location) else MarkedInString(location))
          else
            lexer.arrowAhead match {
              case Some(arrow) => record(ArrowBeforeFormatter(arrow))
              case None => if (!lexer.ahead('}') && !lexer.ahead(';')) record(InvalidCall(lexer.here))
            }
          if (lexer.errorCount == 0) Right(call.copy(location = location)) else Left((lexer.errors, true))
        // a name missing or never closed, which the lexer has reported
        case _ => Left((lexer.errors, true))
      }
    } catch {
      case Broken(error, reported, _) =>
        lexer.settle(reported, error)
        Left((lexer.errors, true))
      case Dropped => Left((lexer.errors, true))
      // a bracket left open or closing another one, or a fatal error of the lexer: the call ran past the end of the
      // string, which is where it went wrong; or it went too deep, which ends the call, not the source
      case Halt(error, _) =>
        val cause = error.getOrElse(lexer.errors.last) match {
          case DepthExceeded(at, limit, _) => DepthExceeded(at, limit, fatal = false)
          case other => InvalidCall(other.location)
        }
        Left((List(cause), false))
    }

  private def text(parts: Vector[Part]): String = parts.collect { case Text(value) => value }.mkString
}

private[psi] object Parser {

  /** `source` parsed, standing `base` levels deep, where a directive placed it, its tree limited to `limit` levels in
    * all.
    */
  def parse(
      source: Source,

      base: Int,
      limit: Int,
      transformers: Transformers): Result[AST.Document] =
    new Parser(new Lexer(source, transformers, limit), base, limit).document()

  /** The lines of a block, which start at `width`, unknown in a `{…}` until a line starts in it; `indented` for a block
    * opened by indentation, which a line further left ends.
    */
  private final class Region(var width: Int, val indented: Boolean)

  /** What a block opened by indentation turns out to hold, as its items are read. */
  private sealed trait BlockKind
  private case object Unknown extends BlockKind
  private case object Elements extends BlockKind
  private case object Fields extends BlockKind
  private case object Values extends BlockKind

  /** Reads one item of a container from its first token, with the doc comment before it: a class rather than a
    * function, which takes the stack a frame more for each item nested in another, and a few with its adapters.
    */
  private abstract class Item {
    def apply(first: Token, doc: Option[String]): Unit
  }

  /** The bracket that closes a container, and where the one that opened it stands. */
  private final case class Closing(kind: Kind, opening: SourceLocation)

  /** An item broken at `error`, found at `at`, or at what the lexer reported when there is none, with how many of the
    * lexer's errors stand before it: the item is skipped from `at` on.
    */
  private final case class Broken(error: Option[PsiError], reported: Int, at: Token) extends ControlThrowable

  /** The end of the source before its end: at `error`, if any but the lexer's fatal one, with how many of the lexer's
    * errors stand before it.
    */
  private final case class Halt(error: Option[PsiError], reported: Int) extends ControlThrowable

  /** An item read to its end that is left out, its errors already reported. */
  private case object Dropped extends ControlThrowable
}
