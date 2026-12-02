package h8io.cfg.impl.psi.npm

import h8io.cfg.{Id, Node}
import h8io.cfg.impl.psi.*

import scala.collection.immutable
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** Trees and plain JavaScript values, each way. */
private[npm] object Values {

  /** `node` as plain JavaScript: strings, `null`, arrays and objects, its tags dropped. */
  def toJS(node: Node.ISome[Id]): Any =
    node match {
      case Node.IScalar(_, _, value, _) => value
      case _: Node.INull[?] => null
      case map: Node.IMap[Id] @unchecked =>
        val obj = js.Dictionary.empty[Any]
        map.iterator.foreach(child => set(obj, child.id.key, toJS(child)))
        obj
      case seq: Node.ISeq[Id] @unchecked => seq.iterator.map(toJS).toJSArray
    }

  /** Sets the field `key` of `obj` as `JSON.parse` does: `__proto__` assigned would set the object's prototype. */
  private def set(obj: js.Dictionary[Any], key: String, value: Any): Unit =
    if (key == "__proto__")
      js.Object.defineProperty(
        obj.asInstanceOf[js.Object],
        key,
        js.Dynamic
          .literal(value = value.asInstanceOf[js.Any], writable = true, enumerable = true, configurable = true)
          .asInstanceOf[js.PropertyDescriptor]
      ): Unit
    else obj(key) = value

  /** `node` as Psi's own tree, as a fragment and a renderer take it. */
  def tree(node: Node.ISome[Id]): Tree.Value =
    node match {
      case MapImpl(_, tree) => tree
      case SeqImpl(_, tree) => tree
      case Node.IScalar(_, tag, value, location) => Tree.Scalar(value, tag, psi(location))
      case Node.INull(_, tag, location) => Tree.Null(tag, psi(location))
      case map: Node.IMap[Id] @unchecked =>
        val entries = map.iterator.map(child => child.id.key -> tree(child)).toVector
        Tree.Map(entries.map(_._1), immutable.Map(entries*), map.tag, psi(map.location))
      case seq: Node.ISeq[Id] @unchecked => Tree.Sequence(seq.iterator.map(tree).toVector, seq.tag, psi(seq.location))
    }

  private def psi(location: h8io.cfg.Location): PsiLocation =
    location match {
      case psi: PsiLocation => psi
      case _ => NoSourceLocation
    }

  /** Thrown for a value nested deeper than `limit`, a cycle among them, which the handler that gave it fails on. */
  final class TooDeep(val limit: Int) extends RuntimeException(null, null, false, false)

  /** A value given in JavaScript as Psi's tree, at most `limit` levels deep: written in no source. Strings, numbers and
    * booleans are scalars, written as JavaScript writes them; `null` is a null; arrays are sequences, and objects of
    * their own fields maps, a field `undefined` left out; a node is itself, and a tagged value takes its tag.
    */
  def fromJS(value: Any, limit: Int): Tree.Value = {
    def convert(value: Any, depth: Int, tag: Option[String]): Tree.Value =
      if (depth > limit) throw new TooDeep(limit)
      else
        value match {
          case null => Tree.Null(tag, NoSourceLocation)
          case s: String => Tree.Scalar(s, tag, NoSourceLocation)
          case d: Double =>
            if (d.isNaN || d.isInfinite) Checks.fail(d.toString + " is no value of Psi")
            else Tree.Scalar(js.Dynamic.global.String(d).asInstanceOf[String], tag, NoSourceLocation)
          case b: Boolean => Tree.Scalar(b.toString, tag, NoSourceLocation)
          case node: NodeJS => tagged(tree(node.underlying), tag)
          // the outer tag wins, as a node's own gives way to one written before it
          case t: TaggedJS => convert(t.value, depth, tag.orElse(Some(t.tag)))
          case _: ParsedJS => Checks.fail("a parsed source is given only alone, not inside a value")
          case a: js.Array[?] =>
            Tree.Sequence(a.toVector.map(convert(_, depth + 1, None)), tag, NoSourceLocation)
          case _ if plain(value) =>
            val entries = Checks.fields(value.asInstanceOf[js.Dictionary[Any]]).map { case (key, child) =>
              key -> convert(child, depth + 1, None)
            }
            Tree.Map(entries.map(_._1).toVector, immutable.Map(entries*), tag, NoSourceLocation)
          case _ => Checks.fail(
              js.typeOf(value) + " " + js.Dynamic.global.String(value.asInstanceOf[js.Any]) + " is no value of Psi")
        }
    convert(value, 0, None)
  }

  /** Whether `value` is an object of its own fields: made by a literal, or with no prototype. */
  private def plain(value: Any): Boolean =
    js.typeOf(value) == "object" && {
      val prototype = js.Object.getPrototypeOf(value.asInstanceOf[js.Object])
      prototype == null || (prototype eq js.Dynamic.global.Object.prototype.asInstanceOf[js.Object])
    }

  private def tagged(value: Tree.Value, tag: Option[String]): Tree.Value =
    tag.fold(value) { tag =>
      value match {
        case scalar: Tree.Scalar => scalar.copy(tag = Some(tag))
        case nil: Tree.Null => nil.copy(tag = Some(tag))
        case map: Tree.Map => map.copy(tag = Some(tag))
        case seq: Tree.Sequence => seq.copy(tag = Some(tag))
        case other => other
      }
    }

  /** The arguments of a directive's call, as an object of nodes. */
  def nodes(arguments: Node.IMap[Id.Root]): js.Dictionary[Any] = {
    val obj = js.Dictionary.empty[Any]
    arguments.iterator.foreach(child => set(obj, child.id.key, NodeJS(child)))
    obj
  }

  /** The arguments of a marker's or a formatter's call, every value a scalar string, as an object of strings. */
  def arguments(arguments: Node.IMap[Id.Root]): js.Dictionary[String] = {
    val obj = js.Dictionary.empty[String]
    arguments.iterator.foreach {
      case Node.IScalar(id, _, value, _) => set(obj.asInstanceOf[js.Dictionary[Any]], id.key, value)
      case _ =>
    }
    obj
  }
}
