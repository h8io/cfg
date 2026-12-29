package h8io.cfg.impl.psi

import h8io.cfg.Tag

/** The syntax tree of one source: fields in source order with their operators, nothing merged yet. */
private[psi] object AST {

  /** A whole source: the fields of its top-level block. */
  final case class Document(statements: Vector[Statement])

  /** What a block holds: a field or a directive. */
  sealed trait Statement

  /** `a.b.c: value`, `a.b.c := value` or `a.b.c { … }`, the last a `:` with a block for its value.
    *
    * @param keys
    *   the keys of a dotted key, outermost first; the operator applies to the last one
    * @param doc
    *   the doc comment before the field, as written between its delimiters
    */
  final case class Field(keys: ::[Key], operator: Operator, value: Value, doc: Option[String]) extends Statement

  /** A field, expanded, whose call gave nothing: it sets nothing, but does what a field with an optional substitution
    * that finds nothing does, its `:=` dropping what stands at its key, and the keys before its last each a map.
    *
    * @param location
    *   where its value stood
    * @param secret
    *   whether its value was marked
    */
  final case class Absent(keys: ::[Key], operator: Operator, location: PsiLocation, secret: Boolean) extends Statement

  final case class Key(name: String, location: SourceLocation)

  /** A directive in statement position, `#name(…)*`, which is to produce a map merged into the block where it stands.
    *
    * @param doc
    *   the doc comment before it, as written between its delimiters
    */
  final case class DirectiveStatement(call: Call, doc: Option[String], secret: Boolean = false) extends Statement

  /** An injection, `\$path*` alone among the fields of a block: the fields of the map at `path`, merged there as if
    * written there.
    */
  final case class InjectionStatement(
      path: Path,
      optional: Boolean,
      location: SourceLocation,
      doc: Option[String],
      secret: Boolean = false)
      extends Statement

  /** `#name(arguments)`, or `#name` alone with none, at `location`, the `#`; `bound` once expanded to a late call,
    * which it is when an argument holds a substitution, at any depth, or a late call: a call left standing in an
    * expanded tree is late, and made once substitutions are resolved.
    */
  final case class Call(
      name: String,
      arguments: Vector[Argument],
      location: SourceLocation,
      bound: Option[Bound] = None)

  /** An argument, `name: value` or positional with no name, its value any a field can have.
    *
    * @param location
    *   where the argument starts, its name or its value
    */
  final case class Argument(name: Option[String], value: Value, location: SourceLocation)

  /** A late call's arguments bound to the parameters of `directive`, in the order the parameters are declared, and
    * `stack`, the sources that led to the call, the one it stands in first, which a source it parses is checked against
    * for a cycle.
    */
  final case class Bound(
      directive: Directive,
      arguments: Vector[(Parameter, Argument)],
      stack: List[Source],
      marked: Boolean)

  sealed trait Operator

  object Operator {

    /** `:`, and the block form `key { … }`: maps merge. */
    case object Merge extends Operator

    /** `:=`: the value replaces whatever the key held. */
    case object Replace extends Operator
  }

  /** A value with the tag written before it; its location is where the value itself starts, past its tag. */
  sealed trait Value {
    def tag: Option[Tag]
    def location: PsiLocation
  }

  /** A scalar, quoted or not, its escapes read and its layout applied. */
  final case class Scalar(value: String, tag: Option[Tag], location: PsiLocation) extends Value

  /** A value written after a `!`, whose every scalar is secret, at any depth. */
  final case class Secret(value: Value) extends Value {
    def tag: Option[Tag] = value.tag
    def location: PsiLocation = value.location
  }

  /** `null`, unquoted. */
  final case class Null(tag: Option[Tag], location: PsiLocation) extends Value

  /** `{ … }` in value position. */
  final case class Block(statements: Vector[Statement], tag: Option[Tag], location: PsiLocation) extends Value

  /** `[ … ]`. */
  final case class Sequence(elements: Vector[Element], tag: Option[Tag], location: PsiLocation) extends Value

  /** `\$path` or `\$?path` unquoted and alone: the node it refers to, grafted whole, as a field's value or as an
    * element of a sequence.
    */
  final case class Substitution(path: Path, optional: Boolean, tag: Option[Tag], location: SourceLocation) extends Value

  /** An injection after a key, `a: \$b*` or `a: #d(…)*`: a node of what it finds or gives, a map holding its fields or
    * a sequence holding its elements, with the tag written before it and none of the found node's own.
    */
  final case class Contents(item: Injected, tag: Option[Tag], location: SourceLocation) extends Value

  /** What an injection after a key injects. */
  sealed trait Injected

  object Injected {

    /** A call, not expanded yet, or late. */
    final case class Calling(call: Call) extends Injected

    /** What a call gave once expanded, as it would stand as a value: kept until substitutions are resolved, as what a
      * substitution finds is.
      */
    final case class Given(call: Call, value: Value) extends Injected

    /** A substitution. */
    final case class Referring(reference: Token.Reference) extends Injected
  }

  /** A scalar with substitutions or calls inside it, unquoted, `jdbc:\$host/db`, or quoted, even around one alone, such
    * as `"{\$a}"`: always a scalar.
    *
    * @param parts
    *   text, substitutions and calls in the order written, as the lexer read them, a call as what it gave once expanded
    */
  final case class Concatenation(parts: Vector[Token.Part], tag: Option[Tag], location: SourceLocation) extends Value

  /** A block, a scalar or a concatenation, with the formatter to run over its value once its substitutions are
    * resolved.
    */
  final case class FormattedBlock(value: Value, formatting: Token.Formatting) extends Value {
    def tag: Option[Tag] = value.tag
    def location: PsiLocation = value.location
  }

  /** A directive in value position, which is to produce a node; the tag replaces that node's. */
  final case class DirectiveValue(call: Call, tag: Option[Tag]) extends Value {
    def location: SourceLocation = call.location
  }

  /** How an element that is a substitution or a call stands among the elements of a sequence. */
  sealed trait Put

  object Put {

    /** As one element: after a `- ` or in `[…]`, unmarked. */
    case object Whole extends Put

    /** Marked with a `*`, after a `- ` or in `[…]`, an injection: the elements of a sequence, which it must be. */
    case object Elements extends Put
  }

  /** An element of a sequence, with the doc comment before it; `put` says how it stands there when it is a substitution
    * or a call, and means nothing for any other value.
    */
  final case class Element(value: Value, doc: Option[String], put: Put = Put.Whole)
}
