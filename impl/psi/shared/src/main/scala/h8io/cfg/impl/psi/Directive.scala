package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

/** A directive's handler, registered with a loader under a name through [[PsiBuilder.withDirective]]. The name is the
  * loader's to give, not the handler's: its own messages do not name it, the report putting the name it was called by
  * in front.
  *
  * A call `#name(…)` is expanded while its source is read, before any merging: its arguments, literals only, are laid
  * out over the [[parameters]] — positional ones in order, then named ones — and the handler is called only when every
  * argument goes to a parameter, none twice, and every required one is given; the framework reports anything else.
  */
trait Directive {

  /** The parameters, in the order positional arguments go to them. */
  def parameters: Seq[Parameter]

  /** Expands a call.
    *
    * @param arguments
    *   the arguments by parameter, in the order the parameters are declared; every value a scalar string
    * @return
    *   an error, reported as the directive's failure at the call; [[Fragment.None]], nothing, which adds no field in
    *   statement position and drops the field or element in value position; or a fragment, which must be a map in
    *   statement position
    */
  def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment]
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
