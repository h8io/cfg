package h8io.cfg.impl.psi

import h8io.cfg.Tag

import scala.collection.immutable

/** A configuration tree merged from one source or several: no operators, no duplicate keys, no directives. Merged, its
  * substitutions are still unresolved; resolved, it holds none, and a grafted node carries a [[ReferenceLocation]].
  */
private[psi] object Tree {

  sealed trait Value {
    def tag: Option[Tag]
    def location: PsiLocation
  }

  /** A scalar, `secret` when the source marked it so, or it was made from a secret. */
  final case class Scalar(value: String, tag: Option[Tag], location: PsiLocation, secret: Boolean = false) extends Value

  final case class Null(tag: Option[Tag], location: PsiLocation) extends Value

  final case class Sequence(elements: Vector[Value], tag: Option[Tag], location: PsiLocation) extends Value

  /** `\$path` or `\$?path`, alone and unquoted: a graft. */
  final case class Substitution(path: Path, optional: Boolean, tag: Option[Tag], location: SourceLocation) extends Layer

  /** `\$path*` or `\$?path*` among the elements of a sequence, an injection: the elements of the sequence it finds,
    * which it must be, in its place.
    */
  final case class Injection(path: Path, optional: Boolean, location: SourceLocation, secret: Boolean = false)
      extends Value {

    /** None: the elements it puts keep their own, and nothing written before it may tag them. */
    def tag: Option[Tag] = None
  }

  /** An injection after a key, `a: \$b*` or `a: #d(…)*`: a map holding the fields of the map found or given, or a
    * sequence holding the elements of the sequence, with `tag` and none of the found node's own; nothing when an
    * optional one finds nothing.
    *
    * @param item
    *   what the call gave, the reference, or the late call
    */
  final case class Contents(item: AST.Injected, tag: Option[Tag], location: SourceLocation) extends Layer

  /** A late call alone, after a key or as an element: the node it gives, with `tag` in place of its own, nothing when
    * it gives nothing.
    */
  final case class Called(call: AST.Call, tag: Option[Tag]) extends Layer {
    def location: PsiLocation = call.location
  }

  /** A late call among the elements of a sequence marked with a `*`: the elements of the sequence it gives, which it
    * must be, in its place.
    */
  final case class CalledElements(call: AST.Call, secret: Boolean = false) extends Value {

    /** None: the elements it puts keep their own. */
    def tag: Option[Tag] = None

    def location: PsiLocation = call.location
  }

  /** A value written after a `!` known only once resolved, whether a map or not: a substitution, an injection after a
    * key, a late call. What it resolves to has every scalar secret.
    */
  final case class Secret(value: Layer) extends Layer {
    def tag: Option[Tag] = value.tag
    def location: PsiLocation = value.location
  }

  /** A value `:` merges as a layer: a map, or what may turn out a map or not once resolved. */
  sealed trait Layer extends Value

  /** What `:` merged in turn at one key, where a substitution or an injection after a key stands among them, so that
    * whether the merge is of maps is known only once they are resolved: maps merge, anything else replaces what is
    * before it. Each layer is a map, a substitution, an injection after a key, layers merged in their turn into a map,
    * or first a value that is no map kept below an optional one ([[Kept]]).
    */
  final case class Layers(layers: Vector[Layer]) extends Layer {

    /** What the layers end up as says its tag. */
    def tag: Option[Tag] = None

    def location: PsiLocation = layers.last.location
  }

  object Layers {

    /** `value` merged with `:` over `earlier`, both kept for resolution. */
    def apply(earlier: Layer, value: Layer): Layers =
      earlier match {
        case Layers(layers) => Layers(layers :+ value)
        case _ => Layers(Vector(earlier, value))
      }
  }

  /** A value that is no map, below an optional substitution or an injection after a key, merged over it: what finds
    * nothing puts nothing, and the value then stands. Only ever the first of [[Layers]].
    */
  final case class Kept(value: Value) extends Layer {
    def tag: Option[Tag] = value.tag
    def location: PsiLocation = value.location
  }

  /** A scalar with substitutions or calls inside it, each call as what it gave. */
  final case class Concatenation(
      parts: Vector[Token.Part],
      tag: Option[Tag],
      location: SourceLocation,
      secret: Boolean = false)
      extends Value

  /** A block with the formatter to run over its value, a scalar or a concatenation, once resolved. */
  final case class FormattedBlock(value: Value, formatting: Token.Formatting) extends Value {
    def tag: Option[Tag] = value.tag
    def location: PsiLocation = value.location
  }

  /** A map, its keys in the order they first appeared.
    *
    * @param location
    *   where it was defined: one place, or a [[MergedLocation]] of each block merged into it since it was last replaced
    * @param steps
    *   what was written in the map from its first injection on, to be merged into it in order once each injection is
    *   resolved; the keys and entries are the fields written before it. A map with none is complete.
    * @param vacant
    *   the keys among `keys` with no entry, each holding the place of a field whose call gave nothing, for a later one
    *   at it to take; a resolved map has none
    */
  final case class Map(
      keys: Vector[String],
      entries: immutable.Map[String, Value],
      tag: Option[Tag],
      location: PsiLocation,
      steps: Vector[Step] = Vector.empty,
      vacant: immutable.Set[String] = immutable.Set.empty)
      extends Layer {

    /** The fields, in order. */
    def fields: Vector[(String, Value)] = keys.flatMap(key => entries.get(key).map(key -> _))

    /** This map with `value` at `key`: in its place when the key is there, last when it is not. */
    def updated(key: String, value: Value): Map =
      copy(keys = placed(key), entries = entries.updated(key, value), vacant = vacant - key)

    /** This map with nothing at `key`, which keeps its place, or takes the last when it has none. */
    def vacated(key: String): Map = copy(keys = placed(key), entries = entries - key, vacant = vacant + key)

    private def placed(key: String): Vector[String] =
      if (entries.contains(key) || vacant(key)) keys else keys :+ key

    /** This map without `key`. */
    def removed(key: String): Map = copy(keys = keys.filter(_ != key), entries = entries - key)
  }

  object Map {
    def empty(tag: Option[Tag], location: PsiLocation): Map = Map(Vector.empty, immutable.Map.empty, tag, location)
  }

  /** What is merged into a map after its first injection, in order. */
  sealed trait Step

  object Step {

    /** An injection, `\$path*` among fields, of the map at `path`. */
    final case class Injection(path: Path, optional: Boolean, location: SourceLocation, secret: Boolean = false)
        extends Step

    /** Statements written after an injection, merged as they would have been. */
    final case class Statements(statements: Vector[AST.Statement]) extends Step

    /** A map an injection around this one brought in, already resolved, merged as an injection's is. */
    final case class Graft(map: Map) extends Step

    /** A late call among fields, `#d(…)*`, the fields of the map it gives merged as if written there. */
    final case class Call(call: AST.Call, secret: Boolean = false) extends Step
  }
}
