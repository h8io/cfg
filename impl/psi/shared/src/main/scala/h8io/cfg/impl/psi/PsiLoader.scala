package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

/** A Psi loader with the directives and transformers it was built with; [[Psi]] is the one with nothing added.
  */
final class PsiLoader private[psi] (settings: Settings, transformers: Transformers) extends PsiLoaderPlatform {
  import settings.{characterLimit, depthLimit, nodeLimit, readBytes, readTime}

  private val directives: Map[String, Directive] = settings.directives.toMap

  /** Whether a source may make the loader read: not once `disableReading` turned it off. */
  private def reading: Boolean = settings.reading

  /** The disabled names, with those of the built-in directives that read when reading is turned off. */
  private val disabled: Set[String] =
    settings.disabled.toSet ++ (if (reading) Nil else PsiLoader.ReadingDirectives)

  /** The directives of one load, the built-in ones among them: `#prop` reading the system properties as they are now,
    * and `#now` the clock, once.
    */
  private def handlers: Map[String, Directive] = {
    val prop = new Launch.Prop(settings.properties.getOrElse(sys.props.toMap))
    val env = new Launch.Env(settings.environment.getOrElse(sys.env))
    directives ++ platformDirectives(settings.platform) ++ Seq[(String, Directive)](prop.name -> prop, env.name -> env)
  }

  /** Loads a source held as `text`, named `name` in locations. */
  def parse(name: String, text: String): Either[PsiErrors, Node.IMap[Id.Root]] =
    load(Right(Source(name, text)) :: Nil, limits())

  /** The limits of one load, from this loader's, nothing taken yet. */
  private[psi] def limits(): Limits =
    new Limits(depthLimit, nodeLimit, characterLimit, new ReadBudget(readBytes, readTime))

  /** The errors in the syntax of a source held as `text`, named `name` in locations: what lexing and parsing find in
    * it, with this loader's transformers and depth limit, in the order of their lines and columns. Nothing is read, no
    * directive runs and no substitution is resolved, so the errors those would find are not among them: a check of a
    * source as it is being written, for an editor, which [[parse]] completes. Each transformer is called with its
    * arguments, as reading a source calls it, so that what it refuses is among them, and the types of each formatter's
    * chain are checked.
    */
  def check(name: String, text: String): List[PsiError] =
    PsiLoader
      .distinct(Parser.parse(Source(name, text), 0, depthLimit, transformers).errors)
      .sortBy(_.location.order(name :: Nil))

  private[psi] def load(
      sources: Seq[Either[PsiError, Source]],
      limits: Limits): Either[PsiErrors, Node.IMap[Id.Root]] = {
    val handlers = this.handlers
    val parsed = Result.sequence(sources.map {
      case Right(source) =>
        Expand(source, handlers, disabled, reading, transformers, limits).map {
          case (document, included) =>
            Some((document, source.name, included))
        }
      case Left(error) => Result.failed(None, error)
    })
    for {
      // the read that went past the budget, its source and every read after it dropped
      documents <- parsed.copy(errors = PsiLoader.distinct(parsed.errors) ++ limits.read.error ++ limits.error).toEither
      root <- (documents.flatten.toList match {
        case (document, name, included) :: rest =>
          val located = rest.map { case (document, name, _) => (document, SourceLocation(name, 1, 1)) }
          val calls =
            new Expand.Calls(handlers, disabled, reading, transformers, limits)
          val tree = Merge(::((document, SourceLocation(name, 1, 1)), located))
          val (merged, late) = Resolve.within(tree.value, limits, calls)
          // merging and resolving go by key, not by source: the errors are put back in the order of the sources,
          // those directives parsed right after the one that parsed them, and those late calls parsed last
          val sources = (name :: included) ++ rest.flatMap { case (_, name, included) => name :: included } ++ late
          // a late call's read past the read limit is the load's error, as any read's is
          val errors = PsiLoader.distinct(tree.errors ++ merged.errors) ++ limits.read.error
          Result(MapImpl(Id.Root, merged.value), errors.sortBy(_.location.order(sources)))
        case Nil => Result.pure(MapImpl(Id.Root, Tree.Map.empty(None, NoSourceLocation)))
      }).toEither
    } yield root
  }
}

private[psi] object PsiLoader {

  /** How deep a loaded tree, and the resolution of its substitutions, may go unless the builder says otherwise.
    */
  def DefaultDepthLimit: Int = 128

  /** The names of the built-in directives, which no handler may take. */
  val BuiltInDirectives: Seq[String] = Seq("include", "text", "base64", "prop", "env", "now")

  /** The names of the built-in directives that read, which `disableReading` disables. */
  val ReadingDirectives: Seq[String] = Seq("include", "text", "base64")

  /** The names of the built-in transformers, which no handler may take. */
  val BuiltInTransformers: Seq[String] = Seq("join")

  /** How many nodes resolving the substitutions may copy into the tree by grafts unless the builder says otherwise.
    */
  def DefaultNodeLimit: Int = 1000000

  /** How many characters the scalars built by concatenations may hold together unless the builder says otherwise.
    */
  def DefaultCharacterLimit: Int = 10000000

  /** `errors` with each reported once: a fragment used more than once, or one source parsed by two, reports the same
    * errors.
    */
  def distinct(errors: List[PsiError]): List[PsiError] = errors.distinctBy(key)

  /** What tells `error` from another: the error itself, but for the exception one carries, which equals none but itself
    * while each parse of a source that cannot be read throws one of its own; it is told apart by its class and message.
    * Not the message of the error: that shortens what it quotes, and two errors told apart only past the cut would be
    * one.
    */
  private def key(error: PsiError): Any =
    error match {
      case SourceUnreadable(source, cause) => (Unreadable, source, cause.toString)
      case DirectiveFailed(at, name, IncludeUnreadable(target, cause)) => (Unreadable, at, name, target, cause.toString)
      case _ => error
    }

  /** Marks a key built from an error that cannot be read, so that it equals no error. */
  private case object Unreadable
}
