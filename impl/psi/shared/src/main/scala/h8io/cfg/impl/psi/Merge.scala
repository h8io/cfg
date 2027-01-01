package h8io.cfg.impl.psi

import h8io.cfg.Tag

import scala.annotation.tailrec
import scala.collection.mutable

/** Merges the syntax trees of the sources into one tree, in order: deep merge, the last one wins.
  *
  * Duplicate keys in a block, dotted keys and the sources passed to the loader are one rule: every field is merged in
  * turn into the map built so far, a block into the map at its key, so a `:=` anywhere, in a later source included,
  * replaces whatever its key held before. `a.b.c: v` is `a { b { c: v } }`, each block standing at its key.
  *
  * Directives are expanded before merging: one left in a syntax tree is a bug of the loader. Merging finds one error of
  * its own, a secret replaced by a value not marked secret, as far as what is written tells; where it cannot tell maps
  * from anything else yet, it keeps what it merges for resolution, which checks the rest.
  */
private[psi] final class Merge {

  /** The secrets replaced by values not marked secret, as found. */
  private[psi] val errors = mutable.ListBuffer.empty[PsiError]

  /** The sources in order, each with where its root stands. */
  def sources(documents: ::[(AST.Document, SourceLocation)]): Result[Tree.Map] = {
    val (first, site) = documents.head
    val root = documents.tail.foldLeft(block(Tree.Map.empty(None, site), first.statements)) {
      case (root, (document, site)) =>
        block(root.copy(location = Merge.again(site, root.location)), document.statements)
    }
    Result(root, errors.toList)
  }

  /** Merges the statements of a block into `map`, in order: from an injection on, they are kept as its steps, merged
    * once the injection is resolved.
    */
  private[psi] def block(map: Tree.Map, statements: Vector[AST.Statement]): Tree.Map =
    statements.foldLeft(map) {
      case (map, statement) if map.steps.nonEmpty => map.copy(steps = Merge.step(map.steps, statement))
      case (map, AST.Field(keys, operator, value, _)) => field(map, keys, operator, value)
      case (map, field: AST.Absent) => absent(map, field)
      case (map, AST.InjectionStatement(path, optional, location, _, secret)) =>
        map.copy(steps = Vector(Tree.Step.Injection(path, optional, location, secret)))
      case (map, AST.DirectiveStatement(call, _, secret)) =>
        map.copy(steps = Vector(Tree.Step.Call(late(call), secret)))
    }

  /** `keys: value`, the operator applying to the last key, every key before it a block at its key. */
  private def field(map: Tree.Map, keys: ::[AST.Key], operator: AST.Operator, value: AST.Value): Tree.Map =
    keys.tail match {
      case Nil => put(map, keys.head.name, operator, value)
      case rest @ ::(_, _) =>
        val nested = AST.Field(rest, operator, value, None)
        put(map, keys.head.name, AST.Operator.Merge, AST.Block(Vector(nested), None, keys.head.location))
    }

  /** A field whose call gave nothing, merged as one with an optional substitution that finds nothing. */
  private def absent(map: Tree.Map, field: AST.Absent): Tree.Map = {
    val AST.Absent(keys, operator, location, secret) = field
    keys.tail match {
      case rest @ ::(_, _) =>
        val nested = field.copy(keys = rest)
        put(map, keys.head.name, AST.Operator.Merge, AST.Block(Vector(nested), None, keys.head.location))
      case Nil if operator == AST.Operator.Merge && map.entries.contains(keys.head.name) => map
      case Nil =>
        if (!secret) map.entries.get(keys.head.name).foreach(replaced(_, location))
        map.vacated(keys.head.name)
    }
  }

  private def put(map: Tree.Map, key: String, operator: AST.Operator, value: AST.Value): Tree.Map =
    (operator, map.entries.get(key)) match {
      case (AST.Operator.Merge, Some(earlier)) => map.updated(key, merged(earlier, value))
      case (_, Some(earlier)) =>
        replaced(earlier, value)
        map.updated(key, tree(value))
      case _ => map.updated(key, tree(value))
    }

  /** `value` merged with a `:` over `earlier`: maps merge, the later tag if written and the earlier otherwise, and
    * anything else replaces what was there, with only its own tag. Where either may turn out a map or not, a
    * substitution or an injection after a key, and the other may be a map, both are kept as layers, merged so once
    * resolved.
    */
  private def merged(earlier: Tree.Value, value: AST.Value, marked: Boolean = false): Tree.Value =
    (earlier, value) match {
      case (earlier, AST.Secret(inner)) =>
        Merge.pushed(inner) match {
          case AST.Secret(leaf) => Merge.secretly(merged(earlier, leaf, marked = true))
          case pushed => merged(earlier, pushed, marked = true)
        }
      case (map: Tree.Map, AST.Block(statements, tag, location)) =>
        block(map.copy(tag = tag.orElse(map.tag), location = Merge.again(location, map.location)), statements)
      case (earlier: Tree.Layer, AST.Substitution(path, optional, tag, location)) =>
        Tree.Layers(earlier, Tree.Substitution(path, optional, tag, location))
      case (earlier: Tree.Layer, contents: AST.Contents) => Tree.Layers(earlier, this.contents(contents))
      case (earlier: Tree.Layer, AST.DirectiveValue(call, tag)) => Tree.Layers(earlier, Tree.Called(late(call), tag))
      // what finds nothing puts nothing, and what stands before it, no map, stands then; a late call may give nothing
      case (earlier, AST.Substitution(path, true, tag, location)) =>
        Tree.Layers(Tree.Kept(earlier), Tree.Substitution(path, optional = true, tag, location))
      case (earlier, contents @ AST.Contents(AST.Injected.Referring(reference), _, _)) if reference.optional =>
        Tree.Layers(Tree.Kept(earlier), this.contents(contents))
      case (earlier, contents @ AST.Contents(_: AST.Injected.Calling, _, _)) =>
        Tree.Layers(Tree.Kept(earlier), this.contents(contents))
      case (earlier, AST.DirectiveValue(call, tag)) => Tree.Layers(Tree.Kept(earlier), Tree.Called(late(call), tag))
      // kept as written, so that a `:=` in it replaces what the earlier finds, once it is found
      case (Merge.Unknown(earlier), AST.Block(statements, tag, location)) =>
        Tree.Layers(earlier, Tree.Map.empty(tag, location).copy(steps = Merge.steps(statements)))
      case _ =>
        if (!marked) replaced(earlier, value)
        tree(value)
    }

  /** Reports `earlier`, replaced outright by `value`, when it held a secret and `value` is neither marked nor `null`.
    */
  private def replaced(earlier: Tree.Value, value: AST.Value): Unit =
    value match {
      case _: AST.Secret | _: AST.Null => ()
      case _ => replaced(earlier, value.location)
    }

  private def replaced(earlier: Tree.Value, location: PsiLocation): Unit =
    Merge.secretAt(earlier).foreach(secret => errors += SecretOverridden(Merge.site(location), secret))

  /** A value with nothing before it to merge with. */
  private[psi] def tree(value: AST.Value): Tree.Value =
    value match {
      case AST.Secret(marked) =>
        Merge.pushed(marked) match {
          case AST.Secret(leaf) => Merge.secretly(tree(leaf))
          case pushed => tree(pushed)
        }
      case AST.Scalar(text, tag, location) => Tree.Scalar(text, tag, location)
      case AST.Null(tag, location) => Tree.Null(tag, location)
      case AST.Block(statements, tag, location) => block(Tree.Map.empty(tag, location), statements)
      case AST.Sequence(elements, tag, location) => sequence(elements, tag, location)
      case AST.Substitution(path, optional, tag, location) => Tree.Substitution(path, optional, tag, location)
      case contents: AST.Contents => this.contents(contents)
      case AST.Concatenation(parts, tag, location) => Tree.Concatenation(parts, tag, location)
      case AST.FormattedBlock(value, formatting) => Tree.FormattedBlock(tree(value), formatting)
      case AST.DirectiveValue(call, tag) => Tree.Called(late(call), tag)
    }

  private def contents(contents: AST.Contents): Tree.Contents =
    contents.item match {
      case AST.Injected.Calling(call) =>
        Tree.Contents(AST.Injected.Calling(late(call)), contents.tag, contents.location)
      case item => Tree.Contents(item, contents.tag, contents.location)
    }

  /** A sequence of `elements`, with nothing before it to merge with. */
  private[psi] def sequence(elements: Vector[AST.Element], tag: Option[Tag], location: PsiLocation): Tree.Sequence =
    Tree.Sequence(elements.map(element), tag, location)

  /** An element of a sequence, where a substitution may be an injection. */
  private def element(element: AST.Element): Tree.Value =
    (element.value, element.put) match {
      case (AST.Secret(AST.Substitution(path, optional, _, location)), AST.Put.Elements) =>
        Tree.Injection(path, optional, location, secret = true)
      case (AST.Secret(AST.DirectiveValue(call, _)), AST.Put.Elements) => Tree.CalledElements(late(call), secret = true)
      case (AST.Substitution(path, optional, _, location), AST.Put.Elements) => Tree.Injection(path, optional, location)
      case (AST.DirectiveValue(call, _), AST.Put.Elements) => Tree.CalledElements(late(call))
      case (value, _) => tree(value)
    }

  /** A call left standing once expanded, which is late; one never expanded is a bug of the loader. */
  private def late(call: AST.Call): AST.Call =
    if (call.bound.isDefined) call
    else throw new IllegalStateException("#" + call.name + " at " + call.location.description + " was never expanded")
}

private[psi] object Merge {

  /** A value that may turn out a map or not, known only once resolved. */
  private object Unknown {
    def unapply(value: Tree.Value): Option[Tree.Layer] =
      value match {
        case _: Tree.Map => None
        case layer: Tree.Layer => Some(layer)
        case _ => None
      }
  }

  /** `statements` kept as steps, merged in order once what they merge over is known. */
  private[psi] def steps(statements: Vector[AST.Statement]): Vector[Tree.Step] =
    statements.foldLeft(Vector.empty[Tree.Step]) {
      case (steps, statement) if steps.nonEmpty => step(steps, statement)
      case (_, AST.InjectionStatement(path, optional, location, _, secret)) =>
        Vector(Tree.Step.Injection(path, optional, location, secret))
      case (_, AST.DirectiveStatement(call, _, secret)) => Vector(Tree.Step.Call(call, secret))
      case (_, statement) => Vector(Tree.Step.Statements(Vector(statement)))
    }

  /** `steps` with `statement` after them: an injection a step of its own, any other statement among those after the
    * last.
    */
  private def step(steps: Vector[Tree.Step], statement: AST.Statement): Vector[Tree.Step] =
    (statement, steps.last) match {
      case (AST.InjectionStatement(path, optional, location, _, secret), _) =>
        steps :+ Tree.Step.Injection(path, optional, location, secret)
      case (AST.DirectiveStatement(call, _, secret), _) => steps :+ Tree.Step.Call(call, secret)
      case (_, Tree.Step.Statements(statements)) => steps.init :+ Tree.Step.Statements(statements :+ statement)
      case _ => steps :+ Tree.Step.Statements(Vector(statement))
    }

  /** `marked`, written after a `!`, with the mark pushed down to its scalars: a block whose fields are each marked, its
    * injections and late calls among them; a sequence whose elements are; `null`, which hides nothing, as it is; and
    * what is known only once resolved, or a scalar, marked itself.
    */
  private[psi] def pushed(marked: AST.Value): AST.Value =
    marked match {
      case block: AST.Block => block.copy(statements = block.statements.map(secret))
      case sequence: AST.Sequence =>
        sequence.copy(elements = sequence.elements.map(e => e.copy(value = again(e.value))))
      case nul: AST.Null => nul
      // marked twice, as what a call after a `!` gives is
      case AST.Secret(inner) => pushed(inner)
      case leaf => AST.Secret(leaf)
    }

  /** `value` marked, once: one marked already stays as it is, an injection `!$a*` among elements still one. */
  private def again(value: AST.Value): AST.Value =
    value match {
      case marked: AST.Secret => marked
      case other => AST.Secret(other)
    }

  /** A statement of a block written after a `!`, or given by a call one of whose arguments held a secret. */
  private[psi] def secret(statement: AST.Statement): AST.Statement =
    statement match {
      case field: AST.Field => field.copy(value = again(field.value))
      case absent: AST.Absent => absent.copy(secret = true)
      case injection: AST.InjectionStatement => injection.copy(secret = true)
      case call: AST.DirectiveStatement => call.copy(secret = true)
    }

  /** What a value written after a `!`, `merged`, comes to: a scalar secret, and what is known only once resolved
    * marked, the last of layers when it was merged over others.
    */
  private[psi] def secretly(merged: Tree.Value): Tree.Value =
    merged match {
      case Tree.Layers(layers) => Tree.Layers(layers.init :+ hidden(layers.last))
      case other => hidden(other)
    }

  /** `value` with every scalar it holds or will hold secret, at any depth: a scalar or a string marked, and what is
    * known only once resolved marked to be, or wrapped in a [[Tree.Secret]]; `null` as it is.
    */
  private[psi] def hidden(value: Tree.Value): Tree.Value =
    value match {
      case scalar: Tree.Scalar => scalar.copy(secret = true)
      case concatenation: Tree.Concatenation => concatenation.copy(secret = true)
      case Tree.FormattedBlock(inner, formatting) => Tree.FormattedBlock(hidden(inner), formatting)
      case sequence: Tree.Sequence => hidden(sequence)
      case injection: Tree.Injection => injection.copy(secret = true)
      case called: Tree.CalledElements => called.copy(secret = true)
      case layer: Tree.Layer => hidden(layer)
      case nul: Tree.Null => nul
    }

  /** A layer with every scalar it holds or will hold secret, as [[hidden]] says. */
  private def hidden(layer: Tree.Layer): Tree.Layer =
    layer match {
      case map: Tree.Map => hidden(map)
      case Tree.Layers(layers) => Tree.Layers(layers.map(hidden(_: Tree.Layer)))
      case Tree.Kept(kept) => Tree.Kept(hidden(kept))
      case marked: Tree.Secret => marked
      case other => Tree.Secret(other)
    }

  /** A map with every scalar it holds or will hold secret, what its steps bring among them, as [[hidden]] says. */
  private[psi] def hidden(map: Tree.Map): Tree.Map =
    map.copy(
      entries = map.entries.map { case (key, value) => key -> hidden(value) },
      steps = map.steps.map {
        case injection: Tree.Step.Injection => injection.copy(secret = true)
        case call: Tree.Step.Call => call.copy(secret = true)
        case Tree.Step.Statements(statements) => Tree.Step.Statements(statements.map(secret))
        case Tree.Step.Graft(content) => Tree.Step.Graft(hidden(content))
      }
    )

  /** A sequence with every scalar it holds or will hold secret, as [[hidden]] says. */
  private[psi] def hidden(sequence: Tree.Sequence): Tree.Sequence =
    sequence.copy(elements = sequence.elements.map(hidden(_: Tree.Value)))

  /** Where `value` holds a secret written as one, the first such place: a marked scalar or string, or what a `!` marks
    * that is known only once resolved; none for what is secret only by what a substitution or a call finds.
    */
  private[psi] def secretAt(value: Tree.Value): Option[PsiLocation] =
    value match {
      case scalar: Tree.Scalar => Option.when(scalar.secret)(scalar.location)
      case concatenation: Tree.Concatenation => Option.when(concatenation.secret)(concatenation.location)
      case Tree.FormattedBlock(inner, _) => secretAt(inner)
      case sequence: Tree.Sequence => sequence.elements.iterator.flatMap(secretAt(_: Tree.Value)).nextOption()
      case injection: Tree.Injection => Option.when(injection.secret)(injection.location)
      case called: Tree.CalledElements => Option.when(called.secret)(called.location)
      case map: Tree.Map =>
        map.fields.iterator.flatMap(field => secretAt(field._2)).nextOption().orElse(
          map.steps.iterator.flatMap {
            case injection: Tree.Step.Injection => Option.when(injection.secret)(injection.location)
            case call: Tree.Step.Call => Option.when(call.secret)(call.call.location)
            case Tree.Step.Statements(statements) => statements.iterator.flatMap(secretAt(_: AST.Statement))
            case Tree.Step.Graft(content) => secretAt(content)
          }.nextOption())
      case Tree.Layers(layers) => layers.iterator.flatMap(secretAt(_: Tree.Value)).nextOption()
      case Tree.Kept(kept) => secretAt(kept)
      case marked: Tree.Secret => Some(marked.location)
      // what a call injected after a key gave, known already
      case Tree.Contents(AST.Injected.Given(_, gave), _, _) => secretAt(gave)
      case _: Tree.Null | _: Tree.Substitution | _: Tree.Contents | _: Tree.Called => None
    }

  /** Where a statement written holds a secret written as one, as [[secretAt]] says. */
  private def secretAt(statement: AST.Statement): Option[PsiLocation] =
    statement match {
      case field: AST.Field => secretAt(field.value)
      case _: AST.Absent => None
      case injection: AST.InjectionStatement => Option.when(injection.secret)(injection.location)
      case call: AST.DirectiveStatement => Option.when(call.secret)(call.call.location)
    }

  /** Where a value written holds a secret written as one, as [[secretAt]] says. */
  private[psi] def secretAt(value: AST.Value): Option[PsiLocation] =
    value match {
      case marked: AST.Secret => Some(marked.location)
      case AST.Block(statements, _, _) => statements.iterator.flatMap(secretAt(_: AST.Statement)).nextOption()
      case AST.Sequence(elements, _, _) => elements.iterator.flatMap(e => secretAt(e.value)).nextOption()
      case AST.Contents(AST.Injected.Given(_, gave), _, _) => secretAt(gave)
      case _ => None
    }

  /** Whether `value`, standing in place of a secret, keeps it one: marked, wholly, or `null`. A map or a sequence does
    * when every value in it does.
    */
  private[psi] def hides(value: Tree.Value): Boolean =
    value match {
      case scalar: Tree.Scalar => scalar.secret
      case _: Tree.Null | _: Tree.Secret => true
      // what follows an injection, or a block over what is not known yet, written in its steps
      case map: Tree.Map => map.entries.valuesIterator.forall(hides) && map.steps.forall(hides(_: Tree.Step))
      case sequence: Tree.Sequence => sequence.elements.forall(hides)
      case other => secretAt(other).isDefined
    }

  private def hides(step: Tree.Step): Boolean =
    step match {
      case injection: Tree.Step.Injection => injection.secret
      case call: Tree.Step.Call => call.secret
      case Tree.Step.Statements(statements) => statements.forall(hides(_: AST.Statement))
      case Tree.Step.Graft(map) => hides(map)
    }

  private def hides(statement: AST.Statement): Boolean =
    statement match {
      case field: AST.Field => hides(field.value)
      // nothing to show
      case _: AST.Absent => true
      case injection: AST.InjectionStatement => injection.secret
      case call: AST.DirectiveStatement => call.secret
    }

  private def hides(value: AST.Value): Boolean =
    value match {
      case _: AST.Secret | _: AST.Null => true
      case AST.Block(statements, _, _) => statements.forall(hides(_: AST.Statement))
      case AST.Sequence(elements, _, _) => elements.forall(e => hides(e.value))
      case AST.Contents(AST.Injected.Given(_, gave), _, _) => hides(gave)
      case _ => false
    }

  /** The place in a source that `location` stands for: where a value was written, or where it was put. */
  @tailrec private[psi] def site(location: PsiLocation): SourceLocation =
    location match {
      case at: SourceLocation => at
      case ReferenceLocation(at, _, _) => at
      case ConcatenationLocation(at, _) => at
      case DirectiveLocation(at, _, _) => at
      case MergedLocation(at, _) => site(at)
      // what a value read at launch stands for is the call that read it, which is where it is put
      case NoSourceLocation | _: SystemPropertyLocation | _: EnvironmentLocation => SourceLocation("", 1, 1)
    }

  /** The location of a map written at `earlier` and again at `site`. */
  private[psi] def again(site: PsiLocation, earlier: PsiLocation): MergedLocation =
    earlier match {
      case MergedLocation(at, rest) => MergedLocation(site, ::(at, rest))
      case at => MergedLocation(site, ::(at, Nil))
    }

  def apply(documents: ::[(AST.Document, SourceLocation)]): Result[Tree.Map] = new Merge().sources(documents)
}
