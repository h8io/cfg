package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

/** A token of a source.
  *
  * @param startsLine
  *   whether no other token stands before it on its line; with its column, what the indentation syntax counts
  * @param spaced
  *   whether whitespace or a comment stands right before it, which the dots of a key may not have around them
  */
private[psi] final case class Token(kind: Token.Kind, location: SourceLocation, startsLine: Boolean, spaced: Boolean)

private[psi] object Token {
  sealed trait Kind

  case object LeftBrace extends Kind
  case object RightBrace extends Kind
  case object LeftBracket extends Kind
  case object RightBracket extends Kind
  case object LeftParen extends Kind
  case object RightParen extends Kind
  case object Comma extends Kind
  case object Dot extends Kind
  case object Colon extends Kind

  /** `:=` */
  case object Replace extends Kind

  /** `- `, the marker of a sequence's element in the indented syntax: a `-` and whitespace or the end of its line, at
    * the start of a line or right after another marker.
    */
  case object Dash extends Kind
  case object Equals extends Kind
  case object Newline extends Kind

  /** The end of the source, or of what could be read of it after a fatal error. */
  case object End extends Kind

  /** A doc comment, with the text between its delimiters as written. */
  final case class DocComment(text: String) extends Kind

  /** A name in key position: a bare key, or any name in backticks, unescaped. */
  final case class Name(value: String, quoted: Boolean) extends Kind

  /** `@name`, in either mode: a tag before a key is an error the parser explains */
  final case class Tag(name: String) extends Kind

  /** `#name`, before its arguments */
  final case class Directive(name: String) extends Kind

  /** `\$path*` or `\$?path*`, unquoted and alone: an injection, the substitution marked with a `*`. */
  final case class Spread(reference: Reference) extends Kind

  /** A scalar in value position, as text and the substitutions and calls inside it, in order: unquoted, or `quoted` in
    * any of `"…"`, `"""…"""`, `'…'` and `'''…'''`, its escapes interpreted and the layout of a block applied.
    * Consecutive text is one part; `""` has no parts. `markers` are the loader's markers on a block, to run over its
    * value.
    */
  final case class Scalar(parts: Vector[Part], quoted: Boolean, markers: Vector[MarkerParser.MarkerCall] = Vector.empty)
      extends Kind

  sealed trait Part

  final case class Text(value: String) extends Part

  /** `\$path`, or `{\$path}` in quotes, `\$?path` or `{\$?path}` when `optional`, found at `location`. */
  final case class Reference(path: Id.Branch, optional: Boolean, location: SourceLocation) extends Part

  /** `{\$path; name(…)}`, in quotes: a reference, and the formatter called on what it finds, bound to its arguments. */
  final case class Formatted(reference: Reference, formatting: Formatting) extends Part

  /** `{#name(…)}` in quotes, a call whose result is part of the string, or `{#name(…); f(…)}`, what it gives formatted
    * by `formatting`: not expanded yet, or late.
    */
  final case class Calling(call: AST.Call, formatting: Option[Formatting] = None) extends Part

  /** What a call in quotes with a formatter gave once expanded, `value`, still to be resolved and formatted by
    * `formatting`.
    */
  final case class Gave(call: AST.Call, value: AST.Value, formatting: Formatting) extends Part

  /** What a call in quotes gave once expanded, a scalar's `value`, at `location`, behind the call. */
  final case class Called(value: String, location: DirectiveLocation) extends Part

  /** A formatter bound to its arguments: its `name`, the `call` as written after the `;` and the whitespace after it,
    * and the `location` of its name.
    */
  sealed trait Formatting {
    def name: String
    def call: String
    def location: SourceLocation
  }

  /** The built-in `join(separator)`. */
  final case class Join(separator: String, call: String, location: SourceLocation) extends Formatting {
    def name: String = "join"
  }

  /** A loader's formatter, `format` the function its handler gave for its arguments. */
  final case class Handled(
      name: String,
      call: String,
      location: SourceLocation,
      format: Node.Some => Either[FormatterError, String])
      extends Formatting

  /** Whether `part` is a substitution, formatted or not, or a call: what makes a scalar a concatenation. */
  def substitutes(part: Part): Boolean =
    part match {
      case _: Reference | _: Formatted | _: Calling | _: Called | _: Gave => true
      case Text(_) => false
    }

  /** What the parser asks the lexer for: the same characters mean different things on either side of `:`. */
  sealed trait Mode
  case object KeyMode extends Mode
  case object ValueMode extends Mode

  /** What a token is, for a message saying what was found where something else was expected. */
  def describe(kind: Kind): String =
    kind match {
      case LeftBrace => "'{'"
      case RightBrace => "'}'"
      case LeftBracket => "'['"
      case RightBracket => "']'"
      case LeftParen => "'('"
      case RightParen => "')'"
      case Comma => "','"
      case Dot => "'.'"
      case Colon => "':'"
      case Replace => "':='"
      case Dash => "'- '"
      case Equals => "'='"
      case Newline => "a line break"
      case End => "the end of the source"
      case DocComment(_) => "a doc comment"
      case Name(value, quoted) => Message.quote(if (quoted) Id.Key(value, Id.Root).path else value)
      case Tag(name) => Message.quote("@" + named(name))
      case Directive(name) => Message.quote("#" + named(name))
      case Spread(reference) => Message.quote(written(Vector(reference), quoted = false) + "*")
      case Scalar(parts, quoted, _) =>
        val text = written(parts, quoted)
        if (quoted) "a quoted string " + Message.cut("\"" + text + "\"") else Message.quote(text)
    }

  /** A tag's or a directive's name as written after its sign, in backticks when it is not bare; nothing when it is
    * missing, the lexer having reported a `#` or an `@` with no name after it.
    */
  private def named(name: String): String = if (name.isEmpty) "" else Id.Key(name, Id.Root).path

  /** A scalar's parts as text, a substitution as `\$path` outside quotes and `{\$path}` in them, a call as
    * `{#name(…)}`.
    */
  /** A call in quotes as written, its arguments elided, and its formatter as written. */
  private def calling(call: AST.Call, formatting: Option[Formatting]): String =
    "{#" + named(call.name) + (if (call.arguments.isEmpty) "" else "(…)") + formatting.fold("")("; " + _.call) + "}"

  def written(parts: Vector[Part], quoted: Boolean): String =
    parts.iterator.map {
      case Text(value) => value
      case Reference(path, optional, _) =>
        val reference = "$" + (if (optional) "?" else "") + Message.path(path)
        if (quoted) "{" + reference + "}" else reference
      case Formatted(Reference(path, optional, _), formatting) =>
        "{$" + (if (optional) "?" else "") + Message.path(path) + "; " + formatting.call + "}"
      case Calling(call, formatting) => calling(call, formatting)
      case Gave(call, _, formatting) => calling(call, Some(formatting))
      case Called(value, _) => value
    }.mkString
}
