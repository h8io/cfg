package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

/** A directive's handler, registered with a loader under a name through [[PsiBuilder.withDirective]]. The name is the
  * loader's to give, not the handler's: its own messages do not name it, the report putting the name it was called by
  * in front.
  *
  * A call `#name(…)` is expanded while its source is read, before any merging, or, when a substitution stands among its
  * arguments, once substitutions are resolved: its arguments, any value a field can have, are laid out over the
  * [[parameters]] — positional ones in order, then named ones — and the handler is called only when every argument goes
  * to a parameter, none twice, and every required one is given; the framework reports anything else. What an argument
  * holds the handler reads, and reports what it cannot take; [[Directive.text]] reads one it takes as text.
  */
trait Directive {

  /** The parameters, in the order positional arguments go to them. */
  def parameters: Seq[Parameter]

  /** Expands a call.
    *
    * @param arguments
    *   the arguments by parameter, in the order the parameters are declared, each the node it is: a scalar, its text as
    *   written, `null`, a map or a sequence
    * @return
    *   an error, reported as the directive's failure at the call; [[Fragment.None]], nothing, which adds no field in
    *   statement position and drops the field or element in value position; or a fragment, which must be a map in
    *   statement position
    */
  def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment]
}

object Directive {

  /** The text of argument `name` among `arguments`, none when it is not given; an error when it is `null`, a map or a
    * sequence, which a handler that takes text cannot read.
    */
  def text(arguments: Node.IMap[Id.Root], name: String): Either[ArgumentNotScalar, Option[String]] =
    arguments(name) match {
      case Node.IScalar(_, _, value, _) => Right(Some(value))
      case _: Node.INone[?] => Right(None)
      case _: Node.INull[?] => Left(ArgumentNotScalar(name, "null"))
      case _: Node.IMap[?] => Left(ArgumentNotScalar(name, "a map"))
      case _: Node.ISeq[?] => Left(ArgumentNotScalar(name, "a sequence"))
    }
}

/** An argument a handler takes as text given something else: `found` says what, `null`, a map or a sequence. */
final case class ArgumentNotScalar(argument: String, found: String) extends DirectiveError {
  def message: String = "argument " + Message.quote(argument) + " takes a scalar, not " + found
}

/** Why a [[Directive]] could not be expanded; a handler's own errors extend it. */
trait DirectiveError {
  def message: String

  /** What to do about it, shown under the message; none unless the handler gives one. */
  def hint: Option[String] = None
}

/** What a [[Directive]] is given besides its arguments. */
trait DirectiveContext extends DirectiveContextPlatform {

  /** Where the call stands: its `#`. */
  def location: SourceLocation

  /** The name of the source the call stands in, as locations name it: its URL as given, or the name a source given as
    * text was parsed with.
    */
  def source: String

  /** Parses a source held as `text`, named `name` in locations and known by its name for cycles. */
  def parse(name: String, text: String): Fragment
}
