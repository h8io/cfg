package h8io.cfg.impl.psi.npm

import h8io.cfg.{INode, Id, Location, Node, Tag}
import h8io.cfg.impl.psi.*

import scala.annotation.tailrec
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** Where a node came from, as JavaScript sees it: the place it stands, when it stands in a source, and the whole
  * description, which names where a substituted value was taken from too.
  */
final class LocationJS private[npm] (location: Location) extends js.Object {
  val source: js.UndefOr[String] = LocationJS.at(location).map(_.source).orUndefined
  val line: js.UndefOr[Int] = LocationJS.at(location).map(_.line).orUndefined
  val column: js.UndefOr[Int] = LocationJS.at(location).map(_.column).orUndefined
  val description: String = location.description
}

private[npm] object LocationJS {

  /** The place in a source `location` stands at; none for a value set at launch, or given in JavaScript. */
  @tailrec def at(location: Location): Option[SourceLocation] =
    location match {
      case source: SourceLocation => Some(source)
      case ReferenceLocation(at, _, _) => Some(at)
      case ConcatenationLocation(at, _) => Some(at)
      case DirectiveLocation(at, _, _) => Some(at)
      case MergedLocation(at, _) => this.at(at)
      case _ => None
    }
}

/** A tag written on a node, as JavaScript sees it: its name and where it was written. */
final class TagJS private[npm] (tag: Tag) extends js.Object {
  val name: String = tag.name
  val location: LocationJS = new LocationJS(tag.location)
}

/** A node of a loaded tree, as JavaScript sees it. */
sealed abstract class NodeJS private[npm] (node: Node.ISome[Id]) extends js.Object {
  private[npm] final def underlying: Node.ISome[Id] = node

  def tag: js.UndefOr[TagJS] = node.tag.map(new TagJS(_)).orUndefined

  def location: LocationJS = new LocationJS(node.location)

  def path: String = Message.path(node.id)

  def toJS(): Any = Values.toJS(node)

  override def toString(): String =
    node match {
      case map: MapImpl[?] if map.id == Id.Root => Render.document(map.tree)
      case _ => Render.value(Values.tree(node))
    }
}

final class ScalarNodeJS private[npm] (node: Node.IScalar[Id]) extends NodeJS(node) {
  val kind: String = "scalar"
  def value: String = node.value
  def secret: Boolean = node.isInstanceOf[Node.ISecretScalar[?]]
}

final class NullNodeJS private[npm] (node: Node.INull[Id]) extends NodeJS(node) {
  val kind: String = "null"
}

final class MapNodeJS private[npm] (node: Node.IMap[Id]) extends NodeJS(node) {
  val kind: String = "map"
  def size: Int = node.size
  def keys(): js.Array[String] = node.iterator.map(_.id.key).toJSArray
  def get(key: Any): js.UndefOr[NodeJS] = NodeJS.found(node(Checks.string(key, "a key")))
  def entries(): js.Array[js.Tuple2[String, NodeJS]] =
    node.iterator.map(child => js.Tuple2(child.id.key, NodeJS(child))).toJSArray
}

final class SeqNodeJS private[npm] (node: Node.ISeq[Id]) extends NodeJS(node) {
  val kind: String = "seq"
  def length: Int = node.size
  def get(index: Any): js.UndefOr[NodeJS] = NodeJS.found(node(Checks.int(index, "an index")))
  def items(): js.Array[NodeJS] = node.iterator.map(NodeJS(_)).toJSArray
}

private[npm] object NodeJS {
  def apply(node: Node.ISome[Id]): NodeJS =
    node match {
      case scalar: Node.IScalar[Id] @unchecked => new ScalarNodeJS(scalar)
      case nil: Node.INull[Id] @unchecked => new NullNodeJS(nil)
      case map: Node.IMap[Id] @unchecked => new MapNodeJS(map)
      case seq: Node.ISeq[Id] @unchecked => new SeqNodeJS(seq)
    }

  def found(node: INode[Id]): js.UndefOr[NodeJS] =
    node match {
      case some: Node.ISome[Id] @unchecked => apply(some)
      case _ => js.undefined
    }
}

/** A value with a tag, as `@tag value` writes it. */
final class TaggedJS private[npm] (val tag: String, val value: Any) extends js.Object

/** A value marked secret, as `!value` writes it: its every scalar a secret. */
final class SecretJS private[npm] (val value: Any) extends js.Object

/** A source a directive parsed, opaque to JavaScript. */
final class ParsedJS private[npm] (private[npm] final val fragment: Fragment) extends js.Object
