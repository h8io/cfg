package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Nodes.wrap
import h8io.cfg.{Id, Node, Tag}

import scala.annotation.tailrec
import scala.collection.mutable

/** Resolves the substitutions of a merged tree, its values already overridden at launch, giving a tree with none left.
  *
  * A path is looked up in the tree alone. A substitution on the way is resolved first, to look into what it grafts; the
  * node found is resolved whole before it is grafted. Each substitution of the tree is resolved once, by its position,
  * and the position is marked while it is being resolved: reaching it again is a cycle, reported by the reference that
  * reached it.
  *
  * Errors are root causes only: a node that depends on a failed one fails silently, and so does every container holding
  * it — the result is then discarded anyway.
  *
  * Resolution goes at most `limit` steps deep, each a level descended or a substitution followed, and a value is
  * grafted only where it fits under `limit` levels. A substitution already resolved counts as deep as resolving it
  * went, so that what goes past the limit does not depend on the order the tree is resolved in.
  *
  * What resolution adds to the tree is limited too, by `limits`, which the whole load shares: the nodes grafts copy and
  * late calls bring, counted with those the sources' calls brought, and the characters of the scalars concatenations
  * build, those of every early call's arguments included, each counted before it is built. Past either, the load fails:
  * the first to go past is reported, and nothing is built after it.
  *
  * A late call is resolved as a substitution standing where it stands would be: its arguments first, resolved where the
  * call stands, then its handler, through `calls`, and what it gives put in its place, its own substitutions and late
  * calls resolved with the rest.
  */
private[psi] final class Resolve(
    root: Tree.Map,
    limits: Limits,
    calls: Expand.Calls) {
  import Resolve.*

  /** How deep resolution goes. */
  private def limit: Int = limits.depth

  private val errors = mutable.ListBuffer.empty[PsiError]

  /** How many steps deep resolution is: levels descended below the root and substitutions followed. */
  private var steps = 0

  /** The substitutions being followed, innermost first. */
  private var following: List[Following] = Nil

  /** The deepest `steps` has gone since the resolution being measured began, a memoized one counted as deep as
    * resolving it went.
    */
  private var deepest = 0

  /** By position, a substitution resolved, with how many steps deeper than where it began resolving it went; `None`
    * while it is being resolved.
    */
  private val resolved = mutable.Map.empty[Id, Option[(Resolution, Int)]]

  /** The positions `once` has begun resolving since a group of abandoned fields began, when one is being resolved. */
  private var marked: Option[mutable.ListBuffer[Id]] = None

  /** The names of the sources late calls parsed, in the order parsed. */
  private val included = mutable.ListBuffer.empty[String]

  /** Whether either has gone past its limit, after which nothing more is built. */
  private var exhausted = false

  /** Merges what injections bring into the maps they stand in, as it would have been merged had it been written there.
    */
  private val merging = new Merge

  /** By position, the fields written after an injection that failed, merged into nothing, those between two injections
    * apart, in the order written: resolved once the map has failed, for their own errors alone.
    */
  private val abandoned = mutable.Map.empty[Id, List[Tree.Map]]

  /** By position, the arguments of late calls and what calls in strings gave, which stand in no tree, so that a
    * relative path below them finds them.
    */
  private val standing = mutable.Map.empty[Id, Tree.Value]

  /** By the position of a late call's arguments, the container the call stands in, where they stand too. */
  private val calledFrom = mutable.Map.empty[Id, Option[Id]]

  // each late call by its identity, not its location: two sources may share a name, as the hidden ones all do
  private val numbered = new java.util.IdentityHashMap[AST.Call, Integer]

  /** The positions of what calls in strings gave, below the strings. */
  private val formattedAt = mutable.Set.empty[Id]

  /** By position, the walk of the last sequence looked into there by index ([[indexed]]). */
  private val walks = mutable.Map.empty[Id, Walk]

  /** What a value written after a `!` at each position resolved to, with it hidden, so that a lookup through it, which
    * resolves it again to the same node, does not hide it again.
    */
  private val hidden = mutable.Map.empty[Id, (Tree.Value, Tree.Value)]

  /** Whether the cycle the innermost substitution being followed is about to report was found walking a sequence to its
    * end for an index from the end, which [[reference]] reports as such and clears.
    */
  private var cycleFromEnd = false

  def tree: Result[Tree.Map] = {
    // every path goes through the root: an injection there would refer to the tree it is building, and so would a late
    // call, which gives its fields only once substitutions are resolved
    errors ++= root.steps.collect {
      case Tree.Step.Injection(_, _, at, _) => InjectionAtRoot(at)
      case Tree.Step.Call(late, _) => LateCallAtRoot(late.location, late.name)
    }
    val resolved = if (root.steps.isEmpty) map(Id.Root, root).toOption else None
    Result(resolved.getOrElse(root), errors.toList ++ merging.errors)
  }

  /** The value at `id` resolved: `Right(None)` when it is an optional substitution with nothing to graft. */
  private def resolve(id: Id, value: Tree.Value): Resolution =
    value match {
      case _: Tree.Scalar | _: Tree.Null => Right(Some(value))
      case map: Tree.Map if map.steps.nonEmpty => step(finished(id, completed(id, map)))
      case map: Tree.Map => step(this.map(id, map).map(Some(_)))
      case sequence: Tree.Sequence => step(this.sequence(id, sequence).map(Some(_)))
      case injection: Tree.Injection =>
        once(id, Some(new Following(injection.location, injection.path)))(injected(id, injection))
      // merged once, its children resolved apart, after it, so that one may refer to another
      case contents: Tree.Contents => after(id, gathered(id, contents))
      case called: Tree.Called => after(id, calling(id, called))
      case Tree.CalledElements(late, secret) =>
        // its elements stand where it does, below the sequence it stands in
        once(id, None)(call(id, around(id), late)(_.elements(late, _, depth(id) - 1)).map { elements =>
          val sequence = Tree.Sequence(elements.map(merging.tree), None, late.location)
          Some(if (secret) Merge.hidden(sequence) else sequence)
        })
      // what it marks resolved, then hidden, once for what it resolved to: a lookup through it takes the same
      case Tree.Secret(marked) =>
        resolve(id, marked).map(_.map { found =>
          hidden.get(id).filter(_._1 eq found).fold {
            val secret = Merge.hidden(found)
            hidden(id) = (found, secret)
            secret
          }(_._2)
        })
      case layers: Tree.Layers => after(id, stacked(id, layers))
      // inside the layers it stands below, resolved once with them: what needs `once` of its own is resolved without
      case Tree.Kept(kept) =>
        kept match {
          case concatenation: Tree.Concatenation => this.concatenation(id, concatenation).map(Some(_))
          case Tree.FormattedBlock(value, formatting) => block(id, value, formatting)
          // its elements resolved after the layers, as a sequence the layers give
          case sequence: Tree.Sequence => Right(Some(sequence))
          case other => resolve(id, other)
        }
      case Tree.Substitution(path, optional, tag, at) =>
        once(id, Some(new Following(at, path)))(
          reference(path, optional, at, around(id)).flatMap(
            _.fold[Resolution](Right(None))(grafted(id, _, at, path, tag))))
      case concatenation: Tree.Concatenation =>
        once(id, first(concatenation))(this.concatenation(id, concatenation).map(Some(_)))
      case Tree.FormattedBlock(value, formatting) =>
        // resolved inside `once`, so that a cycle through the block is caught and the block resolved only once
        once(id, Some(value).collect { case concatenation: Tree.Concatenation => concatenation }.flatMap(first))(
          block(id, value, formatting))
    }

  /** A block's `value`, a scalar or a concatenation, with its `formatting` run over it: given the node the block stands
    * for at `id`, its text and its tag, what it gives is the block's text. A failure of the decoder is reported at the
    * first link's name, and a `join` at the end counts the text it builds before it builds it, failing past the limit
    * at its name.
    */
  private def block(id: Id, value: Tree.Value, formatting: Token.Formatting): Resolution = {
    val text = value match {
      case concatenation: Tree.Concatenation => this.concatenation(id, concatenation)
      case scalar: Tree.Scalar => Right(scalar)
      // the parser gives a formatter to quoted blocks only, which are scalars or concatenations
      case other => throw new IllegalStateException("A formatter on a non-scalar at " + other.location.description)
    }
    text.flatMap { scalar =>
      format(
        formatting, scalar, id, formatting.links.head.location, formatting.links.last.location, marked = false).map {
        case (formatted, _, secret) => Some(scalar.copy(value = formatted, secret = secret))
      }
    }
  }

  private def map(id: Id, map: Tree.Map): Either[Failure, Tree.Map] = {
    val entries = map.fields.map { case (key, value) => key -> resolve(Id.Key(key, id), value) }
    failure(entries.map(_._2)).toLeft {
      val present = entries.collect { case (key, Right(Some(value))) => key -> value }
      map.copy(keys = present.map(_._1), entries = present.toMap, vacant = Set.empty)
    }
  }

  private def sequence(id: Id, sequence: Tree.Sequence): Either[Failure, Tree.Sequence] = {
    val elements = sequence.elements.zipWithIndex.map { case (value, i) => value -> resolve(Id.Index(i, id), value) }
    failure(elements.map(_._2)).toLeft(sequence.copy(elements = elements.flatMap {
      // an injection puts the elements of a sequence it found, and a late call marked with a `*` those it gave
      case (_: Tree.Injection | _: Tree.CalledElements, Right(Some(found: Tree.Sequence))) => found.elements
      case (_, Right(Some(value))) => Vector(value)
      case _ => Vector.empty
    }))
  }

  /** `map`, which has steps, completed once: each injection resolved and merged in turn with what is written after it,
    * as if what it found were written there. Its children are resolved apart, after it, so that one may refer to
    * another; only what an injection refers to through the map itself leads back to it.
    *
    * An injection that fails fails the map. What follows it is resolved all the same, so that it reports its own
    * errors, but nothing more is merged into the map: what the failed one would have brought is unknown, and a conflict
    * with what follows it would be no root cause. The injections after it are resolved into nothing, and the fields
    * between two of them are merged into nothing and kept in `abandoned`, to be resolved once the map has failed, as
    * its children would be: what an injection between them would have brought is no more known.
    */
  private def completed(id: Id, map: Tree.Map): Either[Failure, Tree.Map] =
    once(id, map.steps.collectFirst { case Tree.Step.Injection(path, _, at, _) => new Following(at, path) })(
      complete(id, map).map(Some(_))
      // a completion always gives a map
    ).map(_.get.asInstanceOf[Tree.Map])

  /** `map` at `id` completed, as [[completed]] does, not marked as being resolved: its caller marks it. A late call
    * among its fields puts what it gives in its place, its fields merged in turn as if written there, its injections
    * and late calls steps of their own.
    */
  private def complete(id: Id, map: Tree.Map): Either[Failure, Tree.Map] = {
    val failures = mutable.ListBuffer.empty[Either[Failure, Unit]]
    val nothing = Tree.Map.empty(None, map.location)
    var rest = List.empty[Tree.Map]
    @tailrec def loop(current: Tree.Map, steps: List[Tree.Step]): Tree.Map =
      steps match {
        case Nil => current
        case Tree.Step.Injection(path, optional, at, secret) :: more =>
          // after a failure, into nothing, for its own errors alone
          val into = if (failures.isEmpty) current else Tree.Map.empty(None, at)
          val next = fields(id, into, path, optional, at, secret) match {
            case Right(merged) if failures.isEmpty => merged
            case Right(_) => current
            case Left(failure) =>
              failures += Left(failure)
              current
          }
          // the fields after it, once one has failed, apart from those before it
          if (failures.nonEmpty) rest = nothing :: rest
          loop(next, more)
        case Tree.Step.Call(late, secret) :: more =>
          // made after a failure too, for its own errors alone
          val made = call(id, Some(id), late)(_.fields(late, _, depth(id), level(id)))
          made.left.foreach(failure => failures += Left(failure))
          made match {
            case Right(statements) if failures.isEmpty =>
              val marked = if (secret) statements.map(Merge.secret) else statements
              loop(current, Merge.steps(marked).toList ++ more)
            case _ =>
              rest = nothing :: rest
              loop(current, more)
          }
        case Tree.Step.Statements(statements) :: more if failures.nonEmpty =>
          rest = merging.block(rest.head, statements) :: rest.tail
          loop(current, more)
        case _ :: more if failures.nonEmpty => loop(current, more)
        case Tree.Step.Statements(statements) :: more => loop(merging.block(current, statements), more)
        case Tree.Step.Graft(content) :: more => loop(over(current, content), more)
      }
    val done = loop(map.copy(steps = Vector.empty), map.steps.toList)
    if (failures.nonEmpty) abandoned(id) = rest.reverse
    failure(failures.toList).toLeft(done)
  }

  /** The map at `id` once `completion` has completed it, its children resolved; failed, with the fields kept apart in
    * `abandoned` resolved for their own errors.
    */
  private def finished(id: Id, completion: Either[Failure, Tree.Map]): Resolution =
    completion match {
      case Right(done) => this.map(id, done).map(Some(_))
      case Left(failure) =>
        abandoned.remove(id).foreach(_.foreach(fields => apart(id, fields)))
        Left(failure)
    }

  /** Abandoned `fields` of the map at `id` resolved for their own errors, apart from the other groups: they stand at
    * the same positions, so what a group before resolved below `id` is forgotten after it, rather than taken for
    * theirs. What it resolved elsewhere stays, not to be counted again.
    */
  private def apart(id: Id, fields: Tree.Map): Unit = {
    val outer = marked
    val begun = mutable.ListBuffer.empty[Id]
    marked = Some(begun)
    try {
      val _ = this.map(id, fields)
    } finally marked = outer
    val (forgotten, kept) = begun.partition(below(_, id))
    resolved --= forgotten
    outer.foreach(_ ++= kept)
  }

  /** The map `current` with the fields of the map at `path` merged into it, hidden when `secret`; unchanged when an
    * optional injection finds nothing.
    */
  private def fields(
      id: Id,
      current: Tree.Map,
      path: Path,
      optional: Boolean,
      at: SourceLocation,
      secret: Boolean): Either[Failure, Tree.Map] =
    // it stands among the fields of the map
    reference(path, optional, at, Some(id)).flatMap(_.fold[Either[Failure, Tree.Map]](Right(current)) {
      case found: Tree.Map => into(id, current, if (secret) Merge.hidden(found) else found, at, path)
      case other => failed(InjectionNotMap(at, path.written, other.location))
    })

  /** The map `current` at `id` with the fields of `found`, the map at `path`, merged into it, as an injection at `at`
    * merges them.
    */
  private def into(id: Id, current: Tree.Map, found: Tree.Map, at: SourceLocation, path: Path)
      : Either[Failure, Tree.Map] =
    // its fields stand where the map's do
    if (depth(id) - 1 + height(found) > limit) failed(DepthExceeded(at, limit, fatal = false))
    else
      grow(size(found) - 1, 0, ResolutionTooLarge(at, path.written, limits.nodeLimit))
        // a map grafted is a map
        .map(_ => over(current, graft(found, at, path, None).asInstanceOf[Tree.Map]))

  /** The elements of `found`, the sequence at `path`, injected at `at` where `around` levels stand around them. */
  private def elements(around: Int, found: Tree.Sequence, at: SourceLocation, path: Path)
      : Either[Failure, Vector[Tree.Value]] =
    if (around - 1 + height(found) > limit) failed(DepthExceeded(at, limit, fatal = false))
    else
      grow(size(found) - 1, 0, ResolutionTooLarge(at, path.written, limits.nodeLimit))
        // a sequence grafted is a sequence
        .map(_ => graft(found, at, path, None).asInstanceOf[Tree.Sequence].elements)

  /** What an injection after a key at `id` gives, as [[read]] reads it, once: a map or a sequence with its children not
    * resolved yet.
    */
  private def gathered(id: Id, contents: Tree.Contents): Resolution =
    once(id, Some(contents.item).collect { case AST.Injected.Referring(r) => new Following(r.location, r.path) })(
      read(id, contents).flatMap {
        case None => Right(None)
        case Some(Left(map)) => complete(id, map).map(Some(_))
        case Some(Right(sequence)) => Right(Some(sequence))
      })

  /** What `merged` gave at `id`, an injection after a key or layers, with its children resolved: apart from the merge,
    * after it, so that a child may refer to another, as a map's with injections do. A failed map's abandoned fields are
    * resolved for their own errors.
    */
  private def after(id: Id, merged: Resolution): Resolution =
    merged match {
      case Right(Some(map: Tree.Map)) => step(finished(id, Right(map)))
      case Right(Some(sequence: Tree.Sequence)) => step(this.sequence(id, sequence).map(Some(_)))
      case Left(failure) => finished(id, Left(failure))
      case other => other
    }

  /** An injection after a key at `id` read as a map or a sequence, still to be resolved: a map holding the fields of
    * the map found or given, or a sequence holding the elements of the sequence, with the tag written before it and
    * none of the found node's own; none when an optional one finds nothing, or a late call gives nothing. Anything else
    * is an error.
    */
  private def read(id: Id, contents: Tree.Contents): Either[Failure, Option[Either[Tree.Map, Tree.Sequence]]] = {
    val Tree.Contents(item, tag, location) = contents
    item match {
      case AST.Injected.Given(call, gave) => container(call, gave, tag, location).map(Some(_))
      case AST.Injected.Calling(late) =>
        call(id, around(id), late)(_.value(late, _, None, depth(id) - 1, level(id))).flatMap {
          case Some(gave) => container(late, gave, tag, location).map(Some(_))
          case None => Right(None)
        }
      case AST.Injected.Referring(r) =>
        // put again a level below where it stands, so it keeps where it starts from
        val path = r.path.copy(from = Some(anchor(r.path, around(id))))
        reference(r.path, r.optional, r.location, around(id)).flatMap {
          case None => Right(None)
          case Some(_: Tree.Map) =>
            val injection = AST.InjectionStatement(path, r.optional, r.location, None)
            Right(Some(Left(merging.block(Tree.Map.empty(tag, location), Vector(injection)))))
          case Some(_: Tree.Sequence) =>
            val injection = AST.Substitution(path, r.optional, None, r.location)
            Right(Some(Right(merging.sequence(Vector(AST.Element(injection, None, AST.Put.Elements)), tag, location))))
          case Some(other) => failed(InjectionNotContainer(r.location, r.path.written, other.location))
        }
    }
  }

  /** What `call` gave injected after a key, a map or a sequence still to be resolved with `tag`; anything else is an
    * error. The fields of a map are kept as written, so that a `:=` among them replaces what stands before it.
    */
  private def container(call: AST.Call, gave: AST.Value, tag: Option[Tag], location: SourceLocation)
      : Either[Failure, Either[Tree.Map, Tree.Sequence]] =
    gave match {
      case AST.Block(statements, _, _) =>
        Right(Left(Tree.Map.empty(tag, location).copy(steps = Merge.steps(statements))))
      case AST.Sequence(elements, _, _) => Right(Right(merging.sequence(elements, tag, location)))
      // what a call one of whose arguments held a secret gave
      case AST.Secret(marked @ (_: AST.Block | _: AST.Sequence)) => container(call, Merge.pushed(marked), tag, location)
      case _ => failed(DirectiveNotContainer(call.location, call.name))
    }

  /** What a late call alone at `id` gives, once: a map completed or a sequence, with its children not resolved yet, or
    * anything else as it is, holding nothing to resolve; none when it gives nothing.
    */
  private def calling(id: Id, called: Tree.Called): Resolution =
    once(id, None)(gave(id, called))

  /** What a late call alone at `id` gives, as [[calling]] says, not marked as being resolved: its caller marks it. */
  private def gave(id: Id, called: Tree.Called): Resolution = {
    val Tree.Called(late, tag) = called
    call(id, around(id), late)(_.value(late, _, tag, depth(id) - 1, level(id))).flatMap {
      case Some(value) =>
        merging.tree(value) match {
          case map: Tree.Map => complete(id, map).map(Some(_))
          case other => Right(Some(other))
        }
      case None => Right(None)
    }
  }

  /** What a late call at `id` gives, to be merged over what stands before it: the fields of a map as written, not
    * merged into one yet, so that a `:=` among them replaces what stands there, as it does in what an early call gives.
    */
  private def written(id: Id, called: Tree.Called): Resolution = {
    val Tree.Called(late, tag) = called
    @tailrec def layer(value: AST.Value): Tree.Value =
      value match {
        case AST.Block(statements, tag, location) =>
          Tree.Map.empty(tag, location).copy(steps = Merge.steps(statements))
        // what a call one of whose arguments held a secret gave
        case AST.Secret(marked: AST.Block) => layer(Merge.pushed(marked))
        case other => merging.tree(other)
      }
    call(id, around(id), late)(_.value(late, _, tag, depth(id) - 1, level(id))).map(_.map(layer))
  }

  /** A late call standing at `id`, `make` putting what it gives where it stands: its arguments resolved first, where it
    * stands, then its handler given them. Its errors, and those of what it gives, fail it, as do the node limit gone
    * past while what it gives is put in place, and a required argument an optional substitution left out.
    */
  private def call[A](id: Id, container: Option[Id], late: AST.Call)(
      make: (Expand.Calls, Node.IMap[Id.Root]) => Expand.Made[A]): Either[Failure, A] =
    arguments(id, container, late).flatMap { arguments =>
      val before = limits.error
      val made = make(calls, arguments)
      errors ++= made.errors
      included ++= made.included
      if (limits.error.isDefined && before.isEmpty) {
        exhausted = true
        errors ++= limits.error
      }
      if (made.errors.nonEmpty || limits.error.isDefined) Left(Failed) else Right(made.value)
    }

  /** The arguments of `late` at `id` resolved, by parameter, as its handler gets them: each where the call stands, in
    * `container`, in a position of its own, so that two calls merged at one key do not take each other's.
    */
  private def arguments(id: Id, container: Option[Id], late: AST.Call): Either[Failure, Node.IMap[Id.Root]] = {
    val at = Id.Key(Arguments + numbered.computeIfAbsent(late, _ => Integer.valueOf(numbered.size)).toString, id)
    calledFrom(at) = container
    val bound = late.bound.getOrElse(
      throw new IllegalStateException("#" + late.name + " at " + late.location.description + " was never expanded"))
    val resolved = bound.arguments.map { case (parameter, argument) =>
      val position = Id.Key(parameter.name, at)
      val written = merging.tree(argument.value)
      // inside a value marked secret an argument is one, what a formatter in it is given and fails with too
      val value = if (bound.marked) Merge.hidden(written) else written
      standing(position) = value
      parameter -> resolve(position, value)
    }
    failure(resolved.map(_._2)).toLeft(()).flatMap { _ =>
      val present = resolved.collect { case (parameter, Right(Some(value))) => parameter.name -> value }
      val missing = bound.arguments.collect {
        case (parameter, _) if parameter.required && !present.exists(_._1 == parameter.name) =>
          MissingArgument(late.location, parameter.name)
      }
      errors ++= missing
      if (missing.isEmpty) Right(MapImpl(Id.Root, Tree.Map(present.map(_._1), present.toMap, None, late.location)))
      else Left(Failed)
    }
  }

  /** `value`, found by `\$path` at `at`, grafted at `id` with the tag written before it in place of its own. */
  private def grafted(id: Id, value: Tree.Value, at: SourceLocation, path: Path, tag: Option[Tag]): Resolution =
    placed(id, value, at, path, tag).map(Some(_))

  /** `value` grafted at `id`, as [[grafted]] does. */
  private def placed(id: Id, value: Tree.Value, at: SourceLocation, path: Path, tag: Option[Tag])
      : Either[Failure, Tree.Value] =
    // the levels around the substitution, and those its value opens
    if (depth(id) - 1 + height(value) > limit) failed(DepthExceeded(at, limit, fatal = false))
    else grow(size(value), 0, ResolutionTooLarge(at, path.written, limits.nodeLimit)).map(_ =>
      graft(value, at, path, tag))

  /** What an injection among elements finds: a sequence, whose elements are to stand in its place; none when an
    * optional one finds nothing. Anything else is an error.
    */
  private def injected(id: Id, injection: Tree.Injection): Resolution = {
    val Tree.Injection(path, optional, at, secret) = injection
    reference(path, optional, at, around(id)).flatMap(_.fold[Resolution](Right(None)) {
      case found: Tree.Sequence =>
        // its elements stand where the injection does, below the sequence it stands in
        elements(depth(id) - 1, found, at, path).map { e =>
          val put = found.copy(elements = e)
          Some(if (secret) Merge.hidden(put) else put)
        }
      case found => failed(InjectionNotSequence(at, path.written, found.location))
    })
  }

  /** `current` with the fields of `content` merged into it as `:` merges them: maps merge, anything else replaces, and
    * where either may turn out a map or not, they are kept as layers, merged so once resolved.
    */
  private def over(current: Tree.Map, content: Tree.Map): Tree.Map =
    content.fields.foldLeft(current) { case (map, (key, value)) =>
      map.updated(key, map.entries.get(key).fold(value)(combined(_, value)))
    }

  private def combined(earlier: Tree.Value, value: Tree.Value): Tree.Value =
    (earlier, value) match {
      case (map: Tree.Map, content: Tree.Map) => joined(map, content)
      case (earlier: Tree.Layer, value: Tree.Layer) => Tree.Layers(earlier, value)
      case _ =>
        Merge.secretAt(earlier).foreach(overridden(_, value))
        value
    }

  /** `content` merged over `map` with `:`, its tag if written, `map`'s otherwise: after the injections of `map`, when
    * it has any, and with those of `content` after it.
    */
  private def joined(map: Tree.Map, content: Tree.Map): Tree.Map = {
    val written = content.copy(steps = Vector.empty)
    val tagged = map.copy(tag = content.tag.orElse(map.tag), location = Merge.again(content.location, map.location))
    if (map.steps.isEmpty) over(tagged, written).copy(steps = content.steps)
    else tagged.copy(steps = tagged.steps ++ (Tree.Step.Graft(written) +: content.steps))
  }

  /** What layers merged with `:` at `id` end up as. They are read from the last back to the first that is no map, which
    * the maps after it replace, or which stands alone when none comes after it; the maps after it are then merged in
    * turn as written, those a substitution finds with their tag. A layer that finds nothing puts nothing, and what
    * stands before the first that is no map is not resolved, as what a value replaces is not.
    */
  /** What `layers` at `id` merge to, once: a map or a sequence with its children not resolved yet, or anything else
    * resolved.
    */
  private def stacked(id: Id, layers: Tree.Layers): Resolution =
    once(
      id,
      layers.layers.collectFirst { case Tree.Substitution(path, _, _, at) => new Following(at, path) }
    )(layered(id, layers))

  private def layered(id: Id, layers: Tree.Layers): Resolution = {
    // the first that is no map from the last back, if any, to resolve when nothing comes after it, and the maps after
    // it; what the first of `rest` gives hidden when it is `marked`
    @tailrec
    def back(rest: List[Tree.Layer], maps: List[Tree.Map], marked: Boolean)
        : Either[Failure, (Option[Stop], List[Tree.Map])] = {
      def map(found: Tree.Map): Tree.Map = if (marked) Merge.hidden(found) else found
      // what a layer that is no map gives, and what it puts out of the way, below it and itself
      def stop(layer: Tree.Layer, earlier: List[Tree.Layer])(found: => Resolution): Option[Stop] = {
        val before = earlier.iterator.flatMap(Merge.secretAt(_: Tree.Value)).nextOption()
        val own = if (marked) Some(layer.location) else Merge.secretAt(layer)
        Some(new Stop(() => if (marked) found.map(_.map(Merge.hidden)) else found, marked, own.orElse(before), before))
      }
      rest match {
        case Nil => Right((None, maps))
        case Tree.Secret(layer) :: earlier => back(layer :: earlier, maps, marked = true)
        case (found: Tree.Map) :: earlier => back(earlier, map(found) :: maps, marked = false)
        case Tree.Substitution(path, optional, tag, at) :: earlier =>
          reference(path, optional, at, around(id)) match {
            case Right(None) => back(earlier, maps, marked = false)
            case Right(Some(found: Tree.Map)) =>
              placed(id, found, at, path, tag) match {
                // a map grafted is a map
                case Right(grafted) => back(earlier, map(grafted.asInstanceOf[Tree.Map]) :: maps, marked = false)
                case Left(failure) => Left(failure)
              }
            case Right(Some(found)) =>
              Right((stop(rest.head, earlier)(placed(id, found, at, path, tag).map(Some(_))), maps))
            case Left(failure) => Left(failure)
          }
        case (contents: Tree.Contents) :: earlier =>
          read(id, contents) match {
            case Right(None) => back(earlier, maps, marked = false)
            case Right(Some(Left(found))) => back(earlier, map(found) :: maps, marked = false)
            case Right(Some(Right(sequence))) => Right((stop(contents, earlier)(Right(Some(sequence))), maps))
            case Left(failure) => Left(failure)
          }
        case (called: Tree.Called) :: earlier =>
          written(id, called) match {
            case Right(None) => back(earlier, maps, marked = false)
            case Right(Some(found: Tree.Map)) => back(earlier, map(found) :: maps, marked = false)
            case Right(other) => Right((stop(called, earlier)(Right(other)), maps))
            case Left(failure) => Left(failure)
          }
        // layers merged into a map in their turn, as they would have been at this key
        case Tree.Layers(inner) :: earlier => back(inner.reverse.toList ++ earlier, maps, marked = false)
        // the first, no map, below layers that all found nothing or maps
        case (kept: Tree.Kept) :: _ => Right((stop(kept, Nil)(resolve(id, kept)), maps))
      }
    }
    back(layers.layers.reverse.toList, Nil, marked = false).flatMap {
      case (None, Nil) => Right(None)
      // what stands alone replaces the layers below it, a secret among them only when marked, as written
      case (Some(stop), Nil) =>
        stop.found().map { found =>
          if (!stop.marked) found.filterNot(_.isInstanceOf[Tree.Null]).foreach(value =>
            stop.before.foreach(secret => errors += SecretOverridden(Merge.site(value.location), secret)))
          found
        }
      // the first map replaces what stands below it, and the maps merge key by key
      case (stop, first :: rest) =>
        stop.flatMap(_.secret).foreach(overridden(_, first))
        complete(id, rest.foldLeft(first)(joined)).map(Some(_))
    }
  }

  /** Reports `value`, replacing a secret at `secret`, when it does not keep it one. */
  private def overridden(secret: PsiLocation, value: Tree.Value): Unit =
    if (!Merge.hides(value)) errors += SecretOverridden(Merge.site(value.location), secret)

  /** The node at `id`, resolved once: a later use takes what the first gave, as many steps deep as it went, and fails
    * where resolving it again would go past the limit, as `step` does; with no substitution being followed, at `site`,
    * the node's own first reference.
    */
  private def once(id: Id, site: Option[Following])(resolution: => Resolution): Resolution =
    resolved.get(id) match {
      case Some(Some((done, height))) if done.isLeft || steps + height <= limit =>
        deepest = math.max(deepest, steps + height)
        done
      case Some(Some(_)) => tooDeep(following.headOption.orElse(site))
      case Some(None) => Left(Cycle)
      case None =>
        resolved(id) = None
        marked.foreach(_ += id)
        val outer = deepest
        deepest = steps
        val done = resolution
        resolved(id) = Some((done, deepest - steps))
        deepest = math.max(outer, deepest)
        done
    }

  /** `resolution`, a step deeper; past the limit the innermost substitution being followed fails. The tree's own levels
    * being within the limit, there is one whenever it is gone past.
    */
  private def step(resolution: => Resolution): Resolution =
    if (steps >= limit) tooDeep(following.headOption)
    else {
      steps += 1
      deepest = math.max(deepest, steps)
      try resolution
      finally steps -= 1
    }

  /** A failure past the limit, reported at `site` once however many of its branches go past. */
  private def tooDeep(site: Option[Following]): Resolution = {
    site.filterNot(_.reported).foreach { site =>
      site.reported = true
      errors += ResolutionTooDeep(site.at, site.path.written, limit)
    }
    Left(Failed)
  }

  /** `\$path` or `\$?path` at `at`, standing in `container`: the node it refers to, resolved, or `None` for an optional
    * one with none.
    */
  private def reference(path: Path, optional: Boolean, at: SourceLocation, container: Option[Id]): Resolution =
    aimed(path, optional, at, container).map(_.map(_._2))

  /** What [[reference]] gives, with the path it led to: written from the root, a relative one rebased where it starts,
    * unless that is among a call's arguments or what a call in a string gave, which no path from the root reaches.
    */
  private def aimed(path: Path, optional: Boolean, at: SourceLocation, container: Option[Id])
      : Either[Failure, Option[(Id.Branch, Tree.Value)]] = {
    val from = anchor(path, container)
    val led = Option.when(path.up > 0 && !segments(from).exists(synthetic))(rebased(from, path.branch))
    following = new Following(at, path) :: following
    try
      step(lookup(from, path.branch)) match {
        case Left(Cycle) if cycleFromEnd =>
          cycleFromEnd = false
          failed(CycleFromEnd(at, path.written, led.map(_.path)))
        case Left(Cycle) => failed(SubstitutionCycle(at, path.written, led.map(_.path)))
        case Right(None) if !optional => failed(UnresolvedSubstitution(at, path.written, led.map(_.path)))
        case other => other.map(_.map(led.getOrElse(path.branch) -> _))
      }
    finally following = following.tail
  }

  /** Where `path` starts, standing in `container`: the root for an absolute one, and for a relative one the container,
    * or the one around it for each dot after the first. None goes up past the root: expansion has refused those, in
    * what a late call gives too.
    */
  private def anchor(path: Path, container: Option[Id]): Id =
    path.from.getOrElse(if (path.up == 0) Id.Root else climbed(container.get, path.up - 1))

  @tailrec private def climbed(container: Id, levels: Int): Id =
    if (levels == 0) container else climbed(around(container).get, levels - 1)

  /** The container a value at `position` stands in: the one above it, but for an argument of a late call, which stands
    * where the call does, and what a call in a string gave, which stands where the string does; `None` at the root.
    */
  @tailrec private def around(position: Id): Option[Id] =
    position match {
      case Id.Key(_, arguments) if calledFrom.contains(arguments) => calledFrom(arguments)
      case Id.Key(_, string) if formattedAt.contains(position) => around(string)
      case branch: Id.Branch => Some(branch.parent)
      case _: Id.Root => None
    }

  /** How many containers a value at `position` stands in, as a relative path climbs them: as many dots as it may have.
    */
  @tailrec private def level(position: Id, below: Int = 0): Int =
    around(position) match {
      case Some(container) => level(container, below + 1)
      case None => below
    }

  /** Whether `segment` is where the arguments of a call or what it gave stand, which no path from the root reaches. */
  private def synthetic(segment: Id.Branch): Boolean = calledFrom.contains(segment) || formattedAt.contains(segment)

  /** How many levels deep `id` stands: a segment each, but where the arguments of a late call stand, which is no level
    * of its own, its arguments being one level below the call as an early call's are.
    */
  private def depth(id: Id): Int = segments(id).count(segment => !calledFrom.contains(segment))

  private def failed[A](error: PsiError): Either[Failure, A] = {
    errors += error
    Left(Failed)
  }

  /** The node at `branch` below `from`, resolved. The way to `from` is a way down the tree as it stands, a container
    * that is no tree's but a call's argument or what it gave found where it was put, and an index on it a position
    * there rather than the element it ends up.
    */
  private def lookup(from: Id, branch: Id.Branch): Resolution = {
    val (start, value) = origin(from)
    val way = Resolve.segments(from).drop(Resolve.segments(start).size)
    find(start, value, way ++ Resolve.segments(branch), way.size)
  }

  /** The deepest of `id` and the positions above it that holds a value of its own: a call's argument, what a call in a
    * string gave, or the root.
    */
  @tailrec private def origin(id: Id): (Id, Tree.Value) =
    standing.get(id) match {
      case Some(value) => id -> value
      case None =>
        id match {
          case branch: Id.Branch => origin(branch.parent)
          case _: Id.Root => id -> root
        }
    }

  /** The node at `segments` below `value` at `id`, resolved; looked up a segment at a time, not by recursion. The first
    * `positional` segments go down the tree as it stands, an index a position there.
    */
  @tailrec private def find(id: Id, value: Tree.Value, segments: List[Id.Branch], positional: Int): Resolution =
    (segments, value) match {
      case (Nil, _) => resolve(id, value)
      case (_, Tree.Secret(marked)) => hiding(id, marked, segments, positional)
      case (next :: rest, _) =>
        val here = value match {
          case _: Tree.Substitution | _: Tree.Concatenation | _: Tree.FormattedBlock => resolve(id, value)
          // what they merge to, its children looked into one at a time
          case contents: Tree.Contents => gathered(id, contents)
          case called: Tree.Called => calling(id, called)
          case layers: Tree.Layers => stacked(id, layers)
          // what an injection brings in among fields is known only once it is resolved
          case map: Tree.Map if map.steps.nonEmpty => completed(id, map).map(Some(_))
          case _ => Right(Some(value))
        }
        here.flatMap(
          _.fold[Either[Failure, Option[(Id, Tree.Value)]]](Right(None))(child(id, _, next, positional > 0))) match {
          case Right(Some((childId, child))) => find(childId, child, rest, positional - 1)
          case Right(None) => Right(None)
          case Left(failure) => Left(failure)
        }
    }

  /** What [[find]] finds below `marked` at `id`, which a `!` marks, hidden: looked into a segment at a time, as what is
    * not marked is, so that one part of it may refer to another.
    */
  private def hiding(id: Id, marked: Tree.Layer, segments: List[Id.Branch], positional: Int): Resolution =
    find(id, marked, segments, positional).map(_.map(Merge.hidden(_: Tree.Value)))

  /** The child of `container` at `id` that `segment` names, with its position in the tree. An injection or an optional
    * substitution before it in a sequence is resolved, to know how many elements it puts, and an injection that puts
    * several gives its own position to each.
    */
  private def child(id: Id, container: Tree.Value, segment: Id.Branch, positional: Boolean)
      : Either[Failure, Option[(Id, Tree.Value)]] =
    (container, segment) match {
      case (map: Tree.Map, Id.Key(key, _)) =>
        map.entries.get(key) match {
          case Some(value) => Right(Some(Id.Key(key, id) -> value))
          case None => Right(None)
        }
      case (sequence: Tree.Sequence, Id.Index(index, _)) if positional =>
        Right(sequence.elements.lift(index).map(Id.Index(index, id) -> _))
      case (sequence: Tree.Sequence, Id.Index(index, _)) => indexed(id, sequence, index)
      case _ => Right(None)
    }

  /** The element of `sequence` at `id` that `index` names. An injection or an optional substitution before it is
    * resolved, to know how many elements it puts, and an injection that puts several gives its own position to each.
    *
    * Walking from the first element on every lookup took time linear in the index, and a sequence looked into at every
    * index quadratic: the walk is kept, what it found and how deep resolving what went before each went, and a lookup
    * takes it up where the last one stopped. One that finds its element already found counts as deep as walking to it
    * would, and fails where that would go past the limit, at the first element resolved before it that resolving again
    * goes past, as the walk would. A lookup into another sequence at `id`, which an injection after a key gives anew
    * each time, starts the walk anew.
    */
  private def indexed(id: Id, sequence: Tree.Sequence, index: Int): Either[Failure, Option[(Id, Tree.Value)]] = {
    val walk = walks.get(id).filter(_.sequence eq sequence).getOrElse {
      val walk = new Walk(sequence)
      walks(id) = walk
      walk
    }
    // an index from the end walks to the end, and counts as deep as that
    val height = if (index >= 0 && index < walk.found.size) walk.heights(index) else walk.height
    if (height >= 0 && steps + height > limit) {
      // resolved before, and so once more past the limit, the failure reported as resolving it again reports it
      val (first, _) = walk.resolved.find { case (_, height) => steps + height > limit }.get
      Left(resolve(Id.Index(first, id), sequence.elements(first)).swap.toOption.get)
    } else {
      deepest = math.max(deepest, steps + height)
      if (index >= 0) extended(id, walk, index)
      else
        extended(id, walk, Int.MaxValue) match {
          case Left(Cycle) =>
            // an element after the one it names leads back to it, or it is itself one of them
            cycleFromEnd = true
            Left(Cycle)
          case Left(failure) => Left(failure)
          case Right(_) =>
            val position = walk.found.size + index
            Right(if (position >= 0) Some(walk.found(position)) else None)
        }
    }
  }

  /** The element at `index` of `walk`'s sequence, at `id`, walking it on from where it stopped as far as `index`. */
  @tailrec private def extended(id: Id, walk: Walk, index: Int): Either[Failure, Option[(Id, Tree.Value)]] =
    if (index < walk.found.size) Right(Some(walk.found(index)))
    else if (walk.scanned == walk.sequence.elements.size) Right(None)
    else {
      val position = Id.Index(walk.scanned, id)
      walk.sequence.elements(walk.scanned) match {
        // what may put other than one element: an injection, an optional substitution and a late call, which may put
        // none, and a late call marked with a `*`
        case value @ (_: Tree.Injection | Tree.Substitution(_, true, _, _) | _: Tree.Called | _: Tree.CalledElements |
            Tree.Secret(Tree.Substitution(_, true, _, _) | _: Tree.Called)) =>
          val outer = deepest
          deepest = steps
          val resolution = resolve(position, value)
          val height = deepest - steps
          deepest = math.max(outer, deepest)
          walk.resolved += walk.scanned -> height
          resolution match {
            case Right(found) =>
              // a lookup made while resolving it never walks past it: it would resolve it again, a cycle
              walk.add(
                position,
                value match {
                  // the elements of the sequence it found, or nothing for an optional one finding nothing
                  case _: Tree.Injection | _: Tree.CalledElements =>
                    found.collect { case put: Tree.Sequence => put.elements }.getOrElse(Vector.empty)
                  // one that finds nothing puts no element
                  case _ => found.toVector
                },
                height
              )
              extended(id, walk, index)
            case Left(failure) => Left(failure)
          }
        case value =>
          walk.add(position, Vector(value), -1)
          extended(id, walk, index)
      }
    }

  /** A scalar of text, substitutions, each referring to a scalar or formatting what it refers to, and what calls gave;
    * an optional substitution with nothing to refer to is empty. Each part is counted against the limit as it is found,
    * a `join` at the end of a formatter before it builds its text, so that no more than the limit is ever held.
    */
  private def concatenation(id: Id, concatenation: Tree.Concatenation): Either[Failure, Tree.Scalar] = {
    val at = concatenation.location
    val parts = concatenation.parts.map[Either[Failure, Part]] { part =>
      val found: Either[Failure, Found] = part match {
        case Token.Text(text) => Right(Found(text, counted = false, None, secret = false))
        case Token.Called(text, location, secret) => Right(Found(text, counted = false, Some(location), secret))
        // a late call: nothing reads as the empty string
        case Token.Calling(late, None) =>
          call(id, around(id), late)(_.text(late, _, depth(id))).map(_.fold(Found.Nothing)(called =>
            Found(called.value, counted = false, Some(called.location), called.secret)))
        case part: Token.Reference =>
          val (path, optional, location) = (part.path, part.optional, part.location)
          reference(path, optional, location, around(id)).flatMap {
            case Some(Tree.Scalar(text, _, origin, secret)) =>
              Right(Found(text, counted = false, Some(ReferenceLocation(location, path.written, origin)), secret))
            case Some(other) => failed(NonScalarInConcatenation(location, path.written, other.location))
            case None => Right(Found.Nothing)
          }
        case Token.Formatted(Token.Reference(path, optional, location), formatting) =>
          aimed(path, optional, location, around(id)).flatMap {
            case Some((target, found)) =>
              format(formatting, found, target, location, at, concatenation.secret).map {
                case (text, counted, secret) =>
                  Found(text, counted, Some(ReferenceLocation(location, path.written, found.location)), secret)
              }
            case None => Right(Found.Nothing)
          }
        case Token.Calling(late, Some(formatting)) =>
          call(id, around(id), late)(_.value(late, _, None, depth(id), level(id)))
            .flatMap(formatted(id, late, _, formatting, at, concatenation.secret))
        case Token.Gave(call, value, formatting) =>
          formatted(id, call, Some(value), formatting, at, concatenation.secret)
      }
      found.flatMap { found =>
        (if (found.counted) Right(()) else grow(0, found.text.length, ConcatenationTooLong(at, limits.characterLimit)))
          .map(_ => Part(found.text, found.location, found.secret))
      }
    }
    failure(parts).toLeft(parts.collect { case Right(part) => part }).map { parts =>
      val location = parts.flatMap(_.location).toList match {
        case Nil => at
        case first :: rest => ConcatenationLocation(at, ::(first, rest))
      }
      val secret = concatenation.secret || parts.exists(_.secret)
      Tree.Scalar(parts.map(_.text).mkString, concatenation.tag, location, secret)
    }
  }

  /** What `call` in a string at `id` gave, `value`, resolved below it and formatted by `formatting`, a `join` at its
    * end failing past the limit at `at`, inside a value `marked` secret or not; nothing, which calls no formatter, the
    * empty string. Whether its text is counted already comes with it.
    */
  private def formatted(
      id: Id,
      call: AST.Call,
      value: Option[AST.Value],
      formatting: Token.Formatting,
      at: SourceLocation,
      marked: Boolean): Either[Failure, Found] =
    value.fold[Either[Failure, Found]](Right(Found.Nothing)) { value =>
      // what a call gives is a block, a sequence or a node built, never a substitution that could find nothing
      val position = Id.Key(Gave + call.location.toString, id)
      val tree = merging.tree(value)
      standing(position) = tree
      formattedAt += position
      resolve(position, tree).map(_.get).flatMap { found =>
        format(formatting, found, Id.Root, call.location, at, marked).map { case (text, counted, secret) =>
          Found(text, counted, Some(DirectiveLocation(call.location, call.name, found.location)), secret)
        }
      }
    }

  /** The text `formatting` gives for `found`, the node at `id`, which the substitution or the call at `at` found,
    * whether it is counted against the limit already, and whether it is a secret: when `found` held one, a node a link
    * gave did, or the formatter stands in a value `marked` secret, whose arguments are then secret too. Each link is
    * given what the one before gave, the default decoder put before them and the default encoder after them if any. A
    * `join` at the end counts its text before it builds it, failing past the limit at `tooLong`; any other text is the
    * caller's to count. A failure of a link is reported at its name, of the decoder at `at`, and of the encoder at the
    * last link's name, none of them with its error once a secret has been seen, which it may quote; the types were
    * checked along the chain when it was read.
    */
  private def format(
      formatting: Token.Formatting,
      found: Tree.Value,
      id: Id,
      at: SourceLocation,
      tooLong: SourceLocation,
      marked: Boolean): Either[Failure, (String, Boolean, Boolean)] = {
    val node = wrap(id, found)
    val secret = marked || holds(found)
    val decoded = formatting.decoder.fold[Either[Failure, Any]](Right(node)) { case Token.Coding(tpe, decode) =>
      decode(node).fold(
        error =>
          failed(
            if (secret) FailedOnSecret(at, "the default decoder of " + tpe.toString)
            else DecoderFailed(at, tpe.toString, found.location, error)),
        Right(_))
    }
    // what a link gives, and whether a secret has been seen by then
    def chain(links: List[Token.Link]): Either[Failure, (Any, Boolean)] =
      links.foldLeft(decoded.map(_ -> secret)) { (before, link) =>
        before.flatMap { case (value, seen) =>
          transformed(link, seen)(value).map(gave => gave -> (seen || Resolve.holds(gave)))
        }
      }
    val links = formatting.links
    links.last match {
      case join: Token.Join =>
        chain(links.init).flatMap { case (value, seen) =>
          joined(join, value, tooLong, seen).map(text => (text, true, seen))
        }
      case last =>
        chain(links).flatMap { case (value, seen) =>
          formatting.encoder match {
            case Some(Token.Coding(tpe, encode)) =>
              encode(value).fold(
                error =>
                  failed(
                    if (seen) FailedOnSecret(last.location, "the default encoder of " + tpe.toString)
                    else EncoderFailed(last.location, tpe.toString, error)),
                text => Right((text.asInstanceOf[String], false, seen))
              )
            case None => Right((value.asInstanceOf[String], false, seen))
          }
        }
    }
  }

  /** What `link` gives for `value`, its failure reported at its name; a `join` before the end of a chain counts the
    * text it builds against the limit before it builds it, and past the limit fails at its name.
    */
  private def transformed(link: Token.Link, secret: Boolean)(value: Any): Either[Failure, Any] =
    link match {
      case join: Token.Join => joined(join, value, join.location, secret)
      case Token.Handled(name, _, location, function) =>
        function(value).fold(error => failed(transformerFailed(location, name, error, secret)), Right(_))
    }

  /** A transformer's failure at `location`, its error not shown when what it was given held a secret or it stands in a
    * value marked secret.
    */
  private def transformerFailed(location: SourceLocation, name: String, error: TransformerError, secret: Boolean)
      : PsiError =
    if (secret) FailedOnSecret(location, "transformer " + Message.quote(name))
    else TransformerFailed(location, name, error)

  /** What `join` gives for `value`, a node, its length counted against the limit before it is built, and past the limit
    * failing at `tooLong`; its failure reported at its name.
    */
  private def joined(join: Token.Join, value: Any, tooLong: SourceLocation, secret: Boolean): Either[Failure, String] =
    BuiltIn
      .measured(join.separator, value.asInstanceOf[Node.Some])
      .fold(
        error => failed(transformerFailed(join.location, join.name, error, secret)),
        joining =>
          grow(0, joining.length, ConcatenationTooLong(tooLong, limits.characterLimit)).map(_ => joining.text)
      )

  /** Counts `nodes` and `characters` more added to the tree, before they are built; past either limit the load fails,
    * with `error` the first time and silently after, nothing more being built.
    */
  private def grow(nodes: Long, characters: Long, error: => PsiError): Either[Failure, Unit] =
    if (exhausted) Left(Failed)
    else if (limits.nodes + nodes > limits.nodeLimit || limits.characters + characters > limits.characterLimit) {
      exhausted = true
      failed(error)
    } else {
      limits.nodes += nodes
      limits.characters += characters
      Right(())
    }
}

private[psi] object Resolve {

  /** Whether what a link of a formatter gave is a node holding a secret. */
  private def holds(gave: Any): Boolean =
    gave match {
      case node: Node.ISome[?] => Expand.holds(node)
      case _ => false
    }

  /** Whether `at` is a position below `id`. */
  @tailrec private def below(at: Id, id: Id): Boolean =
    at match {
      case branch: Id.Branch => branch.parent == id || below(branch.parent, id)
      case _ => false
    }

  /** A walk of `sequence` by index: the elements found so far, each with its position, `scanned` the elements of the
    * sequence walked past, and `height` how many steps deeper than the walk resolving them went, -1 for none resolved;
    * `heights` holds that height as it was when each element found was, and `resolved` each element resolved, by index,
    * with how many steps deeper resolving it went.
    */
  private final class Walk(val sequence: Tree.Sequence) {
    val found: mutable.ArrayBuffer[(Id, Tree.Value)] = mutable.ArrayBuffer.empty
    val heights: mutable.ArrayBuffer[Int] = mutable.ArrayBuffer.empty
    val resolved: mutable.ArrayBuffer[(Int, Int)] = mutable.ArrayBuffer.empty
    var scanned = 0
    var height: Int = -1

    /** Walks past the element at `position`, which put `elements`, resolving it `height` steps deep, -1 for none. */
    def add(position: Id, elements: Vector[Tree.Value], height: Int): Unit = {
      this.height = math.max(this.height, height)
      elements.foreach { element =>
        found += position -> element
        heights += this.height
      }
      scanned += 1
    }
  }

  /** Why a node did not resolve: it failed, its error already reported, or it is part of a cycle not reported yet. */
  sealed trait Failure

  case object Failed extends Failure

  case object Cycle extends Failure

  type Resolution = Either[Failure, Option[Tree.Value]]

  /** A part of a string found: its text, whether it is counted against the limit already, where it comes from, and
    * whether it is secret, which makes the whole string secret.
    */
  private final case class Found(text: String, counted: Boolean, location: Option[PsiLocation], secret: Boolean)

  private object Found {

    /** What finds nothing gives: the empty string. */
    val Nothing: Found = Found("", counted = false, None, secret = false)
  }

  /** What a layer that is no map gives, `found`, whether it is `marked` secret, and the secrets it puts out of the way:
    * the first held by it or the layers below it, `secret`, and by those below it alone, `before`.
    */
  private final class Stop(
      val found: () => Resolution,
      val marked: Boolean,
      val secret: Option[PsiLocation],
      val before: Option[PsiLocation])

  /** A part of a string, counted. */
  private final case class Part(text: String, location: Option[PsiLocation], secret: Boolean)

  /** Whether `value`, resolved, holds a secret scalar, at any depth. */
  private def holds(value: Tree.Value): Boolean =
    value match {
      case scalar: Tree.Scalar => scalar.secret
      case map: Tree.Map => map.entries.valuesIterator.exists(holds)
      case sequence: Tree.Sequence => sequence.elements.exists(holds)
      case _ => false
    }

  /** A substitution being followed, written at `at`, and whether it has been reported for going too deep. */
  private final class Following(val at: SourceLocation, val path: Path) {
    var reported = false
  }

  /** The first reference of `concatenation`, where it is reported going past the limit with no substitution followed.
    */
  private def first(concatenation: Tree.Concatenation): Option[Following] =
    concatenation.parts.collectFirst {
      case Token.Reference(path, _, at) => new Following(at, path)
      case Token.Formatted(Token.Reference(path, _, at), _) => new Following(at, path)
    }

  /** Where the arguments of a late call stand, below the call, where no path goes: a source can write such a key too,
    * so a position is told by having been registered, never by its key.
    */
  private def Arguments: String = "\u0000#"

  /** Where what a call in a string with a formatter gave stands, below the string, as [[Arguments]] does. */
  private def Gave: String = "\u0000{#"

  /** `branch` below `from`. */
  private def rebased(from: Id, branch: Id.Branch): Id.Branch =
    segments(branch).foldLeft[Id](from) {
      case (parent, Id.Key(key, _)) => Id.Key(key, parent)
      case (parent, Id.Index(index, _)) => Id.Index(index, parent)
    }
      // a branch has a segment at least
      .asInstanceOf[Id.Branch]

  def apply(
      root: Tree.Map,
      limit: Int = PsiLoader.DefaultDepthLimit,
      nodeLimit: Int = PsiLoader.DefaultNodeLimit,
      characterLimit: Int = PsiLoader.DefaultCharacterLimit): Result[Tree.Map] = {
    val limits =
      new Limits(limit, nodeLimit, characterLimit, new ReadBudget(0, scala.concurrent.duration.Duration.Zero))
    within(root, limits, Expand.Calls.none(limits))._1
  }

  /** `root` resolved, with `limits` counting what it adds, and its late calls made by `calls`; with the names of the
    * sources they parsed, in the order parsed.
    */
  def within(root: Tree.Map, limits: Limits, calls: Expand.Calls)
      : (Result[Tree.Map], List[String]) = {
    val resolve = new Resolve(root, limits, calls)
    (resolve.tree, resolve.included.toList)
  }

  /** How many nodes `value` holds, itself among them. */
  private def size(value: Tree.Value): Long =
    value match {
      case map: Tree.Map => map.entries.valuesIterator.foldLeft(1L)(_ + size(_))
      case sequence: Tree.Sequence => sequence.elements.foldLeft(1L)(_ + size(_))
      case _ => 1L
    }

  /** How many levels `value` opens. */
  private def height(value: Tree.Value): Int =
    value match {
      case map: Tree.Map => 1 + map.entries.valuesIterator.map(height).foldLeft(0)(math.max)
      case sequence: Tree.Sequence => 1 + sequence.elements.iterator.map(height).foldLeft(0)(math.max)
      case _ => 0
    }

  /** The failure of a container: a cycle if any of its children is in one, to be reported by the reference closing it.
    */
  private def failure(children: Seq[Either[Failure, Any]]): Option[Failure] = {
    val failures = children.collect { case Left(failure) => failure }
    if (failures.contains(Cycle)) Some(Cycle) else failures.headOption
  }

  private def segments(id: Id): List[Id.Branch] = {
    @tailrec def loop(id: Id, segments: List[Id.Branch]): List[Id.Branch] =
      id match {
        case branch: Id.Branch => loop(branch.parent, branch :: segments)
        case _: Id.Root => segments
      }
    loop(id, Nil)
  }

  /** `value` grafted at `at` by `\$path`, with the tag written before it in place of its own: every node of it keeps
    * its origin under a reference to the path it was taken by.
    */
  private[psi] def graft(value: Tree.Value, at: SourceLocation, path: Path, tag: Option[Tag]): Tree.Value = {
    val dots = "." * path.up
    def moved(value: Tree.Value, id: Id.Branch, tag: Option[Tag]): Tree.Value = {
      val location = ReferenceLocation(at, dots + id.path, value.location)
      value match {
        case scalar: Tree.Scalar => scalar.copy(tag = tag.orElse(scalar.tag), location = location)
        case node: Tree.Null => node.copy(tag = tag.orElse(node.tag), location = location)
        case sequence: Tree.Sequence =>
          val elements = sequence.elements.zipWithIndex.map { case (e, i) => moved(e, Id.Index(i, id), None) }
          sequence.copy(elements = elements, tag = tag.orElse(sequence.tag), location = location)
        case map: Tree.Map =>
          val entries = map.entries.map { case (key, child) => key -> moved(child, Id.Key(key, id), None) }
          map.copy(entries = entries, tag = tag.orElse(map.tag), location = location)
        // a node is resolved whole before it is grafted
        case _: Tree.Substitution | _: Tree.Concatenation | _: Tree.FormattedBlock | _: Tree.Injection | _: Tree.Contents |
            _: Tree.Layers | _: Tree.Kept | _: Tree.Called | _: Tree.CalledElements | _: Tree.Secret =>
          throw new IllegalStateException("An unresolved substitution at " + value.location.description + " grafted")
      }
    }
    moved(value, path.branch, tag)
  }
}
