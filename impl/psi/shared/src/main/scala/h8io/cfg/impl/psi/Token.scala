package h8io.cfg.impl.psi

import h8io.cfg.Id
import h8io.reflect.Type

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

  /** `!`, touching the value it marks secret, or ending its line before the block below it. */
  case object Secret extends Kind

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
    * Consecutive text is one part; `""` has no parts. `formatting` is a block's formatter, to run over its value.
    */
  final case class Scalar(parts: Vector[Part], quoted: Boolean, formatting: Option[Formatting] = None) extends Kind

  sealed trait Part

  final case class Text(value: String) extends Part

  /** `\$path`, or `{\$path}` in quotes, `\$?path` or `{\$?path}` when `optional`, found at `location`. */
  final case class Reference(path: Path, optional: Boolean, location: SourceLocation) extends Part

  /** `{\$path; name(…)}`, in quotes: a reference, and the formatter called on what it finds, bound to its arguments.
    */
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
  final case class Called(value: String, location: DirectiveLocation, secret: Boolean = false) extends Part

  /** A formatter bound to its arguments: its `links`, a chain of transformers, the default decoder put before them,
    * where they do not start from a node, and the default encoder after them, where they do not end in a string.
    */
  final case class Formatting(decoder: Option[Coding], links: ::[Link], encoder: Option[Coding]) {

    /** As written after the path: `; `, then the links, each next after a ` ~> `. */
    def written: String = links.iterator.map(_.call).mkString("; ", " ~> ", "")
  }

  /** A default decoder or encoder put at an end of a chain: the type it decodes or encodes, and its function. */
  final case class Coding(tpe: Type[?], function: Transformers.Function)

  /** A link of a chain bound to its arguments: its `name`, the `call` as written, and the `location` of its name. */
  sealed trait Link {
    def name: String
    def call: String
    def location: SourceLocation
  }

  /** The built-in `join(separator)`. */
  final case class Join(separator: String, call: String, location: SourceLocation) extends Link {
    def name: String = "join"
  }

  /** A loader's transformer, `function` what its handler gave for its arguments. */
  final case class Handled(name: String, call: String, location: SourceLocation, function: Transformers.Function)
      extends Link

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
      case Secret => "'!'"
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

  /** What a token is, as [[describe]] says, inside a value marked secret or after it on its line: the text of a scalar
    * and any name hidden, a name there being as good a piece of the secret.
    */
  def masked(kind: Kind): String =
    kind match {
      case Scalar(_, true, _) => "a quoted string \"" + Message.Hidden + "\""
      case Scalar(_, false, _) | Name(_, _) | Spread(_) => Message.quote(Message.Hidden)
      case Tag(_) => Message.quote("@" + Message.Hidden)
      case Directive(_) => Message.quote("#" + Message.Hidden)
      case other => describe(other)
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
    "{#" + named(call.name) + (if (call.arguments.isEmpty) "" else "(…)") + formatting.fold("")(_.written) + "}"

  def written(parts: Vector[Part], quoted: Boolean): String =
    parts.iterator.map {
      case Text(value) => value
      case Reference(path, optional, _) =>
        val reference = "$" + (if (optional) "?" else "") + path.written
        if (quoted) "{" + reference + "}" else reference
      case Formatted(Reference(path, optional, _), formatting) =>
        "{$" + (if (optional) "?" else "") + path.written + formatting.written + "}"
      case Calling(call, formatting) => calling(call, formatting)
      case Gave(call, _, formatting) => calling(call, Some(formatting))
      case Called(value, _, _) => value
    }.mkString
}
