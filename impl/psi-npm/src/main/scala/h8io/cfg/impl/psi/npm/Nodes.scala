package h8io.cfg.impl.psi.npm

import h8io.cfg.{INode, Id, Location, Node, Tag}
import h8io.cfg.impl.psi.*

import scala.annotation.tailrec
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSGlobal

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

/** A node of a loaded tree, as JavaScript sees it. The node it stands for is kept apart, in a weak map, not in a field
  * of its own: `console.log` and a debugger show an object's fields, the text of a secret among them.
  */
sealed abstract class NodeJS private[npm] () extends js.Object {

  private[npm] final def underlying: Node.ISome[Id] = NodeJS.nodes.get(this).get

  def tag: js.UndefOr[TagJS] = underlying.tag.map(new TagJS(_)).orUndefined

  def location: LocationJS = new LocationJS(underlying.location)

  def path: String = Message.path(underlying.id)

  def toJS(): Any = Values.toJS(underlying)

  override def toString(): String =
    underlying match {
      case map: MapImpl[?] if map.id == Id.Root => Render.document(map.tree)
      case _ => Render.value(Values.tree(underlying))
    }
}

final class ScalarNodeJS private[npm] () extends NodeJS {
  val kind: String = "scalar"
  private def scalar: Node.IScalar[Id] = underlying.asInstanceOf[Node.IScalar[Id]]
  def value: String = scalar.value
  def secret: Boolean = scalar.isInstanceOf[Node.IScalar.Secret[?]]
}

final class NullNodeJS private[npm] () extends NodeJS {
  val kind: String = "null"
}

final class MapNodeJS private[npm] () extends NodeJS {
  val kind: String = "map"
  private def map: Node.IMap[Id] = underlying.asInstanceOf[Node.IMap[Id]]
  def size: Int = map.size
  def keys(): js.Array[String] = map.iterator.map(_.id.key).toJSArray
  def get(key: Any): js.UndefOr[NodeJS] = NodeJS.found(map(Checks.string(key, "a key")))
  def entries(): js.Array[js.Tuple2[String, NodeJS]] =
    map.iterator.map(child => js.Tuple2(child.id.key, NodeJS(child))).toJSArray
}

final class SeqNodeJS private[npm] () extends NodeJS {
  val kind: String = "seq"
  private def seq: Node.ISeq[Id] = underlying.asInstanceOf[Node.ISeq[Id]]
  def length: Int = seq.size
  def get(index: Any): js.UndefOr[NodeJS] = NodeJS.found(seq(Checks.int(index, "an index")))
  def items(): js.Array[NodeJS] = seq.iterator.map(NodeJS(_)).toJSArray
}

private[npm] object NodeJS {

  /** The node each stands for. */
  val nodes: WeakMap[NodeJS, Node.ISome[Id]] = new WeakMap()

  def apply(node: Node.ISome[Id]): NodeJS = {
    val shown = node match {
      case _: Node.IScalar[?] => new ScalarNodeJS()
      case _: Node.INull[?] => new NullNodeJS()
      case _: Node.IMap[?] => new MapNodeJS()
      case _: Node.ISeq[?] => new SeqNodeJS()
    }
    nodes.set(shown, node)
    shown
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

/** JavaScript's `WeakMap`: what it holds goes with its key. */
@js.native
@JSGlobal("WeakMap")
private[npm] class WeakMap[K <: js.Object, V] extends js.Object {
  def get(key: K): js.UndefOr[V] = js.native
  def set(key: K, value: V): this.type = js.native
}
