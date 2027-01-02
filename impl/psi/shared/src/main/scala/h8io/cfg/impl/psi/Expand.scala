package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node, Tag}

import scala.collection.{immutable, mutable}
import scala.util.control.ControlThrowable

/** Parses a source and expands its directives, the sources they parse included, depth-first.
  *
  * A call is expanded only when its directive is registered and not disabled and its arguments go to its parameters;
  * any failure is reported at the call, which then contributes nothing, and expansion goes on. The calls in its
  * arguments are expanded first. A call with a substitution among its arguments, at any depth, or a late call there, is
  * late: it is left standing, its arguments bound, and expanded once substitutions are resolved ([[Expand.Calls]]).
  * Every source being expanded is on a stack, known by its key: parsing one already there is a cycle, and a late call
  * keeps the stack it stood on.
  *
  * A source a handler parses is expanded on its own, and its errors travel with the fragment, reported where the
  * fragment is used: a fragment is a value a handler may keep and give back again, in this load or a later one.
  */
private[psi] final class Expand private (
    directives: Map[String, Directive],
    disabled: Set[String],
    reading: Boolean,
    transformers: Transformers,
    limits: Limits) {
  import Expand.*

  /** How deep the trees go, and resolution. */
  private def limit: Int = limits.depth

  private val errors = mutable.ListBuffer.empty[PsiError]

  /** The names of the sources whose fragments were used, in the order parsed, nested ones after theirs. */
  private val included = mutable.ListBuffer.empty[String]

  // how many values marked secret the expansion stands in, one inside another: a call there is given a secret
  private var masking = 0

  /** `expand` run inside a value marked secret. */
  private def masked[A](expand: => A): A = {
    masking += 1
    try expand
    finally masking -= 1
  }

  private def report(error: PsiError): Unit = {
    errors += error
    ()
  }

  /** `source` parsed and expanded `base` levels deep, standing on `stack`, the sources that parsed it, the latest
    * first.
    */
  private def document(source: Source, stack: List[Source], base: Int): AST.Document = {
    val parsed = Parser.parse(source, base, limit, transformers)
    errors ++= parsed.errors
    AST.Document(statements(parsed.value.statements, source :: stack, base))
  }

  /** `statements` expanded, standing `depth` levels deep. */
  private def statements(statements: Vector[AST.Statement], stack: List[Source], depth: Int): Vector[AST.Statement] =
    statements.flatMap {
      case kept @ (_: AST.InjectionStatement | _: AST.Absent) => Vector(kept)
      case field: AST.Field =>
        val before = errors.size
        value(field.value, stack, depth + field.keys.size - 1) match {
          case Some(value) => Some(field.copy(value = value))
          // a call that gave nothing, and did not fail
          case None if errors.size == before =>
            Some(AST.Absent(
              field.keys, field.operator, field.value.location, secret = field.value.isInstanceOf[AST.Secret]))
          case None => None
        }
      // a source parsed among fields stands a level below the call, as one in a value does: it opens none in the tree,
      // but its parse takes a level's stack, which a chain of them would otherwise add on top of the limit
      case AST.DirectiveStatement(call, doc, secret) =>
        def expand: Vector[AST.Statement] =
          expanded(call, stack, depth + 1)(
            late => Vector(AST.DirectiveStatement(late, doc, secret)),
            (fragment, tainted) => fields(call, fragment, depth, secret || tainted),
            Vector.empty[AST.Statement])
        if (secret) masked(expand) else expand
    }

  /** `value` expanded, with `depth` levels around it. */
  private def value(value: AST.Value, stack: List[Source], depth: Int): Option[AST.Value] =
    value match {
      case AST.Secret(marked) => masked(this.value(marked, stack, depth)).map(AST.Secret(_))
      case block: AST.Block => Some(block.copy(statements = statements(block.statements, stack, depth + 1)))
      case sequence: AST.Sequence =>
        val elements = sequence.elements.flatMap { e =>
          (e.value, e.put) match {
            case (AST.DirectiveValue(call, _), AST.Put.Elements) =>
              expanded(call, stack, depth + 2)(
                late => Vector(e.copy(value = AST.DirectiveValue(late, None))),
                injected(call, _, depth + 1, _).map(v => e.copy(value = v)),
                Vector.empty[AST.Element])
            case (AST.Secret(AST.DirectiveValue(call, _)), AST.Put.Elements) =>
              masked(
                expanded(call, stack, depth + 2)(
                  late => Vector(e.copy(value = AST.Secret(AST.DirectiveValue(late, None)))),
                  (fragment, _) => injected(call, fragment, depth + 1, secret = true).map(v => e.copy(value = v)),
                  Vector.empty[AST.Element]
                ))
            case (other, _) => this.value(other, stack, depth + 1).toVector.map(v => e.copy(value = v))
          }
        }
        Some(sequence.copy(elements = elements))
      case AST.DirectiveValue(call, tag) =>
        expanded(call, stack, depth + 1)(
          late => Some(AST.DirectiveValue(late, tag)), placed(call, tag, _, depth, _), None)
      // what a call gives is kept, to be put once substitutions are resolved, as what a substitution finds is
      case AST.Contents(AST.Injected.Calling(call), tag, location) =>
        expanded(call, stack, depth + 1)(
          late => Some(AST.Contents(AST.Injected.Calling(late), tag, location)),
          placed(call, None, _, depth, _).map(gave => AST.Contents(AST.Injected.Given(call, gave), tag, location)),
          None
        )
      case concatenation: AST.Concatenation =>
        val expanded = concatenation.copy(parts = concatenation.parts.flatMap(part(_, stack, depth + 1)))
        // a string with a secret a call gave in it is one, as the call alone would be
        Some(if (expanded.parts.exists(secret)) AST.Secret(expanded) else expanded)
      case AST.FormattedBlock(inner, formatting) =>
        this.value(inner, stack, depth).map {
          case AST.Secret(marked) => AST.Secret(AST.FormattedBlock(marked, formatting))
          case value => AST.FormattedBlock(value, formatting)
        }
      case _ => Some(value)
    }

  /** A part of a string, a call in quotes expanded, `depth` levels deep: the text it gave, or none when it gave nothing
    * or failed.
    */
  private def part(part: Token.Part, stack: List[Source], depth: Int): Option[Token.Part] =
    part match {
      case Token.Calling(call, None) =>
        expanded(call, stack, depth)(late => Some(Token.Calling(late)), text(call, _, _), None)
      // formatted once resolved, as what a substitution finds is
      case Token.Calling(call, Some(formatting)) =>
        expanded(call, stack, depth)(
          late => Some(Token.Calling(late, Some(formatting))),
          placed(call, None, _, depth + 1, _).map(Token.Gave(call, _, formatting)),
          None)
      case _ => Some(part)
    }

  /** The text of a fragment a call in quotes gave, which must be a scalar, `secret` when it is or an argument held one.
    */
  private def text(call: AST.Call, fragment: Fragment.Some, secret: Boolean): Option[Token.Called] =
    fragment match {
      case Fragment.Built(scalar @ Node.IScalar(_, _, value, location)) =>
        val hidden = secret || scalar.isInstanceOf[Node.IScalar.Secret[?]]
        val origin = if (secret) HiddenOrigin else location
        Some(Token.Called(value, DirectiveLocation(call.location, call.name, origin), hidden))
      case Fragment.Parsed(_, _, errors, sources) =>
        this.errors ++= errors
        included ++= sources
        report(DirectiveNotScalar(call.location, call.name))
        None
      case Fragment.Built(_) =>
        report(DirectiveNotScalar(call.location, call.name))
        None
    }

  /** The fields of a fragment in statement position `depth` levels deep, which must be a map and fit there; each marked
    * secret when `secret`.
    */
  private def fields(call: AST.Call, fragment: Fragment.Some, depth: Int, secret: Boolean): Vector[AST.Statement] = {
    val statements = fragment match {
      case parsed @ Fragment.Parsed(document, _, errors, sources) =>
        this.errors ++= errors
        included ++= sources
        if (fits(call, depth + levels(document.statements)) && fitting(call)(limits.use(parsed)).nonEmpty)
          document.statements
        else Vector.empty
      case Fragment.Built(map: Node.IMap[?]) =>
        fitting(call)(this.statements(call, map, depth, secret)).getOrElse(Vector.empty)
      case Fragment.Built(_) =>
        report(DirectiveNotMap(call.location, call.name))
        Vector.empty
    }
    if (secret) statements.map(Merge.secret) else statements
  }

  /** A fragment in value position with `depth` levels around it, with the tag written before the call in place of its
    * own, marked secret when `secret`; none when it does not fit there.
    */
  private def placed(call: AST.Call, tag: Option[Tag], fragment: Fragment.Some, depth: Int, secret: Boolean)
      : Option[AST.Value] = {
    val value = fragment match {
      case parsed @ Fragment.Parsed(document, root, errors, sources) =>
        this.errors ++= errors
        included ++= sources
        if (fits(call, depth + 1 + levels(document.statements)) && fitting(call)(limits.use(parsed)).nonEmpty)
          Some(AST.Block(document.statements, tag, root))
        else None
      case Fragment.Built(node) => fitting(call)(built(call, node, tag, depth, secret))
    }
    if (secret) value.map(AST.Secret(_)) else value
  }

  /** A fragment injected among the elements of a sequence, `depth` levels deep: the elements of a sequence, in its
    * place, each marked secret when `secret`; anything else is an error.
    */
  private def injected(call: AST.Call, fragment: Fragment.Some, depth: Int, secret: Boolean): Vector[AST.Value] =
    fragment match {
      case Fragment.Built(seq: Node.ISeq[?]) =>
        val elements =
          fitting(call)(seq.iterator.map(built(call, _, None, depth, secret)).toVector).getOrElse(Vector.empty)
        if (secret) elements.map(AST.Secret(_)) else elements
      // a source parsed is a map
      case _ =>
        report(DirectiveNotSequence(call.location, call.name))
        Vector.empty
    }

  /** Whether a fragment reaching `depth` levels fits under the limit; reported at the call when it does not. */
  private def fits(call: AST.Call, depth: Int): Boolean =
    depth <= limit || {
      report(DepthExceeded(call.location, limit, fatal = false))
      false
    }

  /** `build`, or none when what it builds goes past the depth limit, which is reported at the call, or past the node
    * limit, the load's error at the first call to go past it.
    */
  private def fitting[A](call: AST.Call)(build: => A): Option[A] =
    try Some(build)
    catch {
      case TooDeep =>
        report(DepthExceeded(call.location, limit, fatal = false))
        None
      // the load's error, not the fragment's, so that a handler that drops the fragment does not drop it
      case Limits.TooLarge =>
        if (limits.error.isEmpty) limits.error = Some(FragmentTooLarge(call.location, call.name, limits.nodeLimit))
        None
    }

  /** The fields of `map` standing `depth` levels deep. */
  private def statements(call: AST.Call, map: Node.IMap[?], depth: Int, hidden: Boolean): Vector[AST.Statement] =
    map.iterator.map { child =>
      val value = built(call, child, None, depth, hidden)
      AST.Field(::(AST.Key(child.id.key, call.location), Nil), AST.Operator.Merge, value, None)
    }.toVector

  /** `node` as a value of the syntax tree with `depth` levels around it, its location and its own tag's kept as origins
    * behind the call; a container past the limit throws [[TooDeep]].
    */
  private def built(call: AST.Call, node: Node.ISome[Id], tag: Option[Tag], depth: Int, hidden: Boolean)
      : AST.Value = {
    // counted before it is built, so that an alias in YAML used over and over cannot take the heap
    limits.count()
    def origin(location: h8io.cfg.Location): h8io.cfg.Location = if (hidden) HiddenOrigin else location
    val location = DirectiveLocation(call.location, call.name, origin(node.location))
    val tagged = tag.orElse(node.tag.map(own =>
      own.copy(location = DirectiveLocation(call.location, call.name, origin(own.location)))))
    node match {
      case secret: Node.IScalar.Secret[?] => AST.Secret(AST.Scalar(secret.value, tagged, location))
      case Node.IScalar(_, _, value, _) => AST.Scalar(value, tagged, location)
      case Node.INull(_, _, _) => AST.Null(tagged, location)
      case map: Node.IMap[?] =>
        if (depth >= limit) throw TooDeep
        AST.Block(statements(call, map, depth + 1, hidden), tagged, location)
      case seq: Node.ISeq[?] =>
        if (depth >= limit) throw TooDeep
        val elements = seq.iterator.map(e => AST.Element(built(call, e, None, depth + 1, hidden), None)).toVector
        AST.Sequence(elements, tagged, location)
    }
  }

  /** What `call` comes to, standing on `stack`, a source it parses `base` levels deep: `late` of the call left
    * standing, its arguments bound, when it is late, `early` of the fragment it gave, and whether an argument held a
    * secret, when it gave one, `none` when it gave nothing or failed.
    */
  private def expanded[A](call: AST.Call, stack: List[Source], base: Int)(
      late: AST.Call => A,
      early: (Fragment.Some, Boolean) => A,
      none: => A): A =
    if (disabled(call.name)) {
      report(DisabledDirective(call.location, call.name))
      none
    } else
      directives.get(call.name) match {
        case Some(directive) =>
          bound(call, directive.parameters, stack, base) match {
            case Some(arguments) if arguments.exists(argument => substitutes(argument._2.value)) =>
              late(call.copy(bound = Some(AST.Bound(directive, arguments, stack, marked = masking > 0))))
            case Some(arguments) =>
              handed(call, arguments).fold(none) { handed =>
                val secret = masking > 0 || Expand.holds(handed)
                // what it gives in a source a secret named names no origin either, the source's name hidden
                invoke(call, directive, handed, stack, base, secret).fold(none)(early(_, secret || stack.head.hidden))
              }
            case None => none
          }
        case None =>
          report(UnknownDirective(call.location, call.name))
          none
      }

  /** The fragment `directive` gives for `call` with `arguments`, [[Fragment.None]] when it gives nothing or fails;
    * `secret` when it is given a secret, or stands in a value marked secret, which its errors may then quote. Its
    * errors are hidden then, and in a source a secret named too, early or late: what it read there is named by the
    * secret.
    */
  private def invoke(
      call: AST.Call,
      directive: Directive,
      arguments: Node.IMap[Id.Root],
      stack: List[Source],
      base: Int,
      secret: Boolean): Fragment = {
    // in a source a secret named, its error may quote that name, in what it read from there
    val hidden = secret || stack.head.hidden
    directive(arguments, new Context(call, stack, base, hidden)) match {
      // its error may quote an argument
      case Left(_) if hidden =>
        report(FailedOnSecret(call.location, Message.directive(call.name)))
        Fragment.None
      case Left(error) =>
        report(DirectiveFailed(call.location, call.name, error))
        Fragment.None
      // what it parsed may be what it was given, named by it as well
      case Right(parsed @ Fragment.Parsed(_, _, _ :: _, _)) if hidden =>
        parsed.copy(errors = FailedOnSecret(call.location, Message.directive(call.name)) :: Nil)
      case Right(fragment) => fragment
    }
  }

  /** The arguments of `call` by parameter — positional ones in order, then named ones — the calls in them expanded;
    * none when one goes to no parameter, or to one already given, or a required one is missing, every such argument
    * reported, or when a call in one fails. A call in an argument that gives nothing leaves the argument out. A
    * required one whose value is an optional substitution may turn out missing, which only resolving it tells.
    */
  private def bound(call: AST.Call, parameters: Seq[Parameter], stack: List[Source], base: Int)
      : Option[Vector[(Parameter, AST.Argument)]] = {
    val names = parameters.map(_.name).toVector
    val taken = mutable.Map.empty[String, AST.Argument]
    val wrong = call.arguments.zipWithIndex.map {
      case (argument @ AST.Argument(None, _, at), index) =>
        if (index < names.length) bind(taken, names(index), argument)
        else fail(ExtraArgument(at))
      case (argument @ AST.Argument(Some(name), _, at), _) =>
        if (!names.contains(name)) fail(UnknownArgument(at, name))
        else if (taken.contains(name)) fail(DuplicateArgument(at, name))
        else bind(taken, name, argument)
    }
    val before = errors.size
    val expanded = parameters.toVector.flatMap { parameter =>
      taken.get(parameter.name).flatMap(argument =>
        value(argument.value, stack, base).map(value => parameter -> argument.copy(value = value)))
    }
    parameters.foreach { parameter =>
      if (parameter.required && !expanded.exists(_._1 == parameter))
        report(MissingArgument(call.location, parameter.name))
    }
    if (wrong.contains(false) || errors.size > before) None else Some(expanded)
  }

  private def bind(taken: mutable.Map[String, AST.Argument], name: String, argument: AST.Argument): Boolean = {
    taken(name) = argument
    true
  }

  private def fail(error: PsiError): Boolean = {
    report(error)
    false
  }

  /** The arguments of an early call as its handler gets them: merged and resolved, their blocks formatted. */
  private def handed(call: AST.Call, arguments: Vector[(Parameter, AST.Argument)]): Option[Node.IMap[Id.Root]] = {
    val merging = new Merge
    val entries = arguments.map { case (parameter, argument) =>
      val value = merging.tree(argument.value)
      // inside a value marked secret an argument is one, what a formatter in it is given and fails with too
      parameter.name -> (if (masking > 0) Merge.hidden(value) else value)
    }
    val calls = new Calls(directives, disabled, reading, transformers, limits)
    val (resolved, _) =
      Resolve.within(Tree.Map(entries.map(_._1), immutable.Map(entries*), None, call.location), limits, calls)
    errors ++= merging.errors.toList ++ resolved.errors
    if (resolved.errors.isEmpty) Some(MapImpl(Id.Root, resolved.value)) else None
  }

  /** The context of `call`, `secret` when what it was given held a secret or the source it stands in is hidden: a
    * source it reads is then named [[Message.Hidden]], its name being free to hold what it was given.
    */
  private final class Context(call: AST.Call, stack: List[Source], base: Int, secret: Boolean)
      extends DirectiveContext with ContextPlatform {
    def location: SourceLocation = call.location

    def source: String = stack.head.name

    protected def current: Source = stack.head

    protected def budget: ReadBudget = limits.read

    protected def reads: Boolean = reading

    def parse(name: String, text: String): Fragment = nested(Source(name, text))

    protected def named(name: String): String = if (secret) Message.Hidden else name

    protected def nested(read: Source): Fragment = {
      val source = if (secret) read.hiding else read
      val root = SourceLocation(source.name, 1, 1)
      if (stack.exists(_.key == source.key)) {
        val chain = (source :: stack).reverse.map(_.name)
        Fragment.Parsed(
          AST.Document(Vector.empty), root, DirectiveCycle(call.location, ::(chain.head, chain.tail)) :: Nil, Nil)
      } else if (stack.length >= MaxDepth)
        Fragment.Parsed(AST.Document(Vector.empty), root, DirectiveTooDeep(call.location, MaxDepth) :: Nil, Nil)
      else {
        val expand = new Expand(directives, disabled, reading, transformers, limits)
        val document = expand.document(source, stack, base)
        limits.made(Fragment.Parsed(document, root, expand.errors.toList, source.name :: expand.included.toList))
      }
    }
  }
}

private[psi] object Expand {

  /** Whether `value`, its calls expanded, holds a substitution or a late call, at any depth: what makes a call whose
    * argument it is late.
    */
  private def substitutes(value: AST.Value): Boolean =
    value match {
      // a call left standing once expanded is late
      case _: AST.Substitution | _: AST.DirectiveValue => true
      case AST.Contents(AST.Injected.Given(_, gave), _, _) => substitutes(gave)
      case _: AST.Contents => true
      case AST.Concatenation(parts, _, _) => parts.exists {
          case _: Token.Reference | _: Token.Formatted | _: Token.Calling => true
          case Token.Gave(_, value, _) => substitutes(value)
          case _ => false
        }
      case AST.FormattedBlock(inner, _) => substitutes(inner)
      case AST.Secret(marked) => substitutes(marked)
      case AST.Block(statements, _, _) => statements.exists {
          case field: AST.Field => substitutes(field.value)
          case _: AST.Absent => false
          case _ => true
        }
      case AST.Sequence(elements, _, _) => elements.exists(element => substitutes(element.value))
      case _ => false
    }

  /** Makes the late calls of a load once substitutions are resolved, with the handlers, transformers and limits the
    * load expanded its sources with: each call's handler given its arguments resolved, what it gives put in the
    * position the call stands in, and the errors found on the way, and the sources it parsed, given back with it.
    */
  final class Calls(
      directives: Map[String, Directive],
      disabled: Set[String],
      reading: Boolean,
      transformers: Transformers,
      limits: Limits) {

    // `paths` gives what of a value given goes up past the root, which an early call's is checked for with its source
    private def made[A](late: AST.Call, arguments: Node.IMap[Id.Root], base: Int)(
        put: (Expand, Fragment.Some, Boolean) => A,
        none: A)(paths: A => Vector[PsiError]): Made[A] = {
      val expand = new Expand(directives, disabled, reading, transformers, limits)
      // a late call is bound
      val bound = late.bound.get
      val secret = bound.marked || holds(arguments)
      val fragment = expand.invoke(late, bound.directive, arguments, bound.stack, base, secret)
      val value = fragment.fold(none)(put(expand, _, secret || bound.stack.head.hidden))
      Made(value, expand.errors.toList ++ paths(value), expand.included.toList)
    }

    /** What `late` gives in value position, `depth` levels around it, with `tag` in place of its own; a relative path
      * in it may go `level` containers up.
      */
    def value(late: AST.Call, arguments: Node.IMap[Id.Root], tag: Option[Tag], depth: Int, level: Int)
        : Made[Option[AST.Value]] =
      made(late, arguments, depth + 1)(_.placed(late, tag, _, depth, _), Option.empty[AST.Value])(
        _.toVector.flatMap(pastRoot(_, level)))

    /** What `late` gives among the fields of a block `depth` levels deep, which itself stands in `level` containers. */
    def fields(late: AST.Call, arguments: Node.IMap[Id.Root], depth: Int, level: Int): Made[Vector[AST.Statement]] =
      made(late, arguments, depth + 1)(_.fields(late, _, depth, _), Vector.empty[AST.Statement])(pastRoot(_, level))

    /** What `late` gives injected among the elements of a sequence, which stand `depth` levels deep: nodes of a
      * handler, with no path in them.
      */
    def elements(late: AST.Call, arguments: Node.IMap[Id.Root], depth: Int): Made[Vector[AST.Value]] =
      made(late, arguments, depth + 1)(_.injected(late, _, depth, _), Vector.empty[AST.Value])(_ => Vector.empty)

    /** What `late` gives in quotes, standing `depth` levels deep. */
    def text(late: AST.Call, arguments: Node.IMap[Id.Root], depth: Int): Made[Option[Token.Called]] =
      made(late, arguments, depth)(_.text(late, _, _), Option.empty[Token.Called])(_ => Vector.empty)
  }

  object Calls {

    /** Makes no late call: for a tree that holds none. */
    def none(limits: Limits): Calls = new Calls(Map.empty, Set.empty, reading = false, Transformers.builtIn, limits)
  }

  /** What a late call gave, `value`, with the errors found making it and the names of the sources it parsed. */
  final case class Made[A](value: A, errors: List[PsiError], included: List[String])

  /** Whether a part of a string, expanded, holds a secret a call gave. */
  private def secret(part: Token.Part): Boolean =
    part match {
      case Token.Called(_, _, secret) => secret
      case Token.Gave(_, value, _) => Merge.secretAt(value).isDefined
      case _ => false
    }

  /** How many sources deep directives may parse, a backstop for a key that changes on every step. */
  def MaxDepth: Int = 64

  /** Whether `node` holds a secret scalar, at any depth: what makes all a call gives secret, when it is an argument. */
  private[psi] def holds(node: Node.ISome[?]): Boolean =
    node match {
      case _: Node.IScalar.Secret[?] => true
      case map: Node.IMap[?] => map.iterator.exists(holds)
      case seq: Node.ISeq[?] => seq.iterator.exists(holds)
      case _ => false
    }

  /** A node a handler built that goes past the depth limit. */
  private case object TooDeep extends ControlThrowable

  /** How many nodes `statements` hold, a dotted key's keys after the first each a map. */
  private[psi] def size(statements: Vector[AST.Statement]): Long =
    statements.iterator.map {
      case field: AST.Field => field.keys.size - 1 + size(field.value)
      case absent: AST.Absent => (absent.keys.size - 1).toLong
      case AST.DirectiveStatement(late, _, _) => size(late)
      case _: AST.InjectionStatement => 1L
    }.sum

  /** How many nodes `late`, a late call, holds: one where it stands, and those of its arguments, resolved for it. */
  private def size(late: AST.Call): Long =
    1 + late.bound.iterator.flatMap(_.arguments).map { case (_, argument) => size(argument.value) }.sum

  /** How many nodes `value` holds, itself among them. */
  private def size(value: AST.Value): Long =
    value match {
      case AST.Block(statements, _, _) => 1 + size(statements)
      case AST.Sequence(elements, _, _) => 1 + elements.iterator.map(element => size(element.value)).sum
      // what a call gave, whose root the node it makes stands for
      case AST.Contents(AST.Injected.Given(_, gave), _, _) => size(gave)
      case AST.Contents(AST.Injected.Calling(late), _, _) => size(late)
      case AST.DirectiveValue(late, _) => size(late)
      // a scalar, and what its late calls and its formatters are given
      case AST.Concatenation(parts, _, _) =>
        1 + parts.iterator.map {
          case Token.Calling(late, _) => size(late)
          case Token.Gave(_, gave, _) => size(gave)
          case _ => 0L
        }.sum
      case AST.FormattedBlock(inner, _) => size(inner)
      case AST.Secret(marked) => size(marked)
      case _: AST.Scalar | _: AST.Null | _: AST.Substitution | _: AST.Contents => 1
    }

  /** How many levels `statements` open below where they stand, a dotted key's keys after the first counted. */
  private def levels(statements: Vector[AST.Statement]): Int =
    statements.iterator.map {
      case field: AST.Field => field.keys.size - 1 + height(field.value)
      case absent: AST.Absent => absent.keys.size - 1
      case AST.DirectiveStatement(late, _, _) => height(late)
      // what it finds is checked where it is put
      case _: AST.InjectionStatement => 0
    }.foldLeft(0)(math.max)

  /** How many levels `late`, a late call, takes: its parentheses, and what its arguments open inside them. */
  private def height(late: AST.Call): Int =
    1 + late.bound.iterator.flatMap(_.arguments).map { case (_, argument) => height(argument.value) }
      .foldLeft(0)(math.max)

  /** How many levels `value` opens. */
  private def height(value: AST.Value): Int =
    value match {
      case AST.Block(statements, _, _) => 1 + levels(statements)
      case AST.Sequence(elements, _, _) => 1 + elements.iterator.map(e => height(e.value)).foldLeft(0)(math.max)
      // what a call gave, a map or a sequence, stands where the node it makes does
      case AST.Contents(AST.Injected.Given(_, gave), _, _) => math.max(1, height(gave))
      case AST.Contents(AST.Injected.Calling(late), _, _) => height(late)
      case _: AST.Contents => 1
      case AST.DirectiveValue(late, _) => height(late)
      // a scalar, but what its late calls are given, and what its formatters are, is resolved below it
      case AST.Concatenation(parts, _, _) =>
        parts.iterator.map {
          case Token.Calling(late, _) => height(late)
          case Token.Gave(_, gave, _) => height(gave)
          case _ => 0
        }.foldLeft(0)(math.max)
      case AST.FormattedBlock(inner, _) => height(inner)
      case AST.Secret(marked) => height(marked)
      case _: AST.Scalar | _: AST.Null | _: AST.Substitution => 0
    }

  /** The relative paths among `statements`, standing in a block `level` levels below the root, the sources included in
    * it among them, that go up past the root. What a late call gives is known only once it is made, and checked then.
    */
  private def pastRoot(statements: Vector[AST.Statement], level: Int): Vector[PsiError] =
    statements.flatMap {
      case field: AST.Field => pastRoot(field.value, level + field.keys.size)
      case _: AST.Absent => Vector.empty
      // it stands in the block, as a field's value would stand below it
      case injection: AST.InjectionStatement => pastRoot(injection.path, injection.location, level + 1)
      case AST.DirectiveStatement(late, _, _) => arguments(late, level + 1)
    }

  /** The relative paths in `value`, `position` levels below the root, that go up past it. */
  private def pastRoot(value: AST.Value, position: Int): Vector[PsiError] =
    value match {
      case AST.Substitution(path, _, _, at) => pastRoot(path, at, position)
      case AST.Block(statements, _, _) => pastRoot(statements, position)
      case AST.Sequence(elements, _, _) => elements.flatMap(element => pastRoot(element.value, position + 1))
      case AST.Contents(AST.Injected.Referring(reference), _, _) =>
        pastRoot(reference.path, reference.location, position)
      case AST.Contents(AST.Injected.Calling(late), _, _) => arguments(late, position)
      // what a call gave stands where the call does
      case AST.Contents(AST.Injected.Given(_, gave), _, _) => pastRoot(gave, position)
      case AST.Concatenation(parts, _, _) =>
        parts.flatMap {
          case Token.Reference(path, _, at) => pastRoot(path, at, position)
          case Token.Formatted(Token.Reference(path, _, at), _) => pastRoot(path, at, position)
          case Token.Calling(late, _) => arguments(late, position)
          case Token.Gave(_, gave, _) => pastRoot(gave, position)
          case _: Token.Text | _: Token.Called => Vector.empty
        }
      case AST.FormattedBlock(inner, _) => pastRoot(inner, position)
      case AST.Secret(marked) => pastRoot(marked, position)
      case AST.DirectiveValue(late, _) => arguments(late, position)
      case _: AST.Scalar | _: AST.Null => Vector.empty
    }

  /** `path` at `at`, standing `position` levels below the root, if it goes up past it: its first dot is the level above
    * the position, and each further dot one more.
    */
  private def pastRoot(path: Path, at: SourceLocation, position: Int): Vector[PsiError] =
    if (position < path.up) Vector(PastRoot(at, path.written)) else Vector.empty

  /** The relative paths among the arguments of a late call standing `position` levels below the root, where they stand
    * too, that go up past it.
    */
  private def arguments(late: AST.Call, position: Int): Vector[PsiError] =
    late.bound.toVector.flatMap(_.arguments.flatMap { case (_, argument) => pastRoot(argument.value, position) })

  /** `source` parsed and its directives expanded, with every error found in it and in the sources it parsed, and the
    * names of those sources, in the order parsed. The errors go by source, in that order, and then by line and column.
    */
  def apply(
      source: Source,
      directives: Map[String, Directive],
      disabled: Set[String],
      reading: Boolean,
      transformers: Transformers,
      limits: Limits): Result[(AST.Document, List[String])] = {
    val expand = new Expand(directives, disabled, reading, transformers, limits)
    val document = expand.document(source, Nil, 0)
    expand.errors ++= pastRoot(document.statements, 0)
    val included = expand.included.toList
    // the lexer reports what is wrong inside a token as it reads it, and the parser what is wrong with the token once
    // read, so in the order found an error inside a value would come before one at its start
    val sources = source.name :: included
    Result((document, included), expand.errors.toList.sortBy(_.location.order(sources)))
  }
}
