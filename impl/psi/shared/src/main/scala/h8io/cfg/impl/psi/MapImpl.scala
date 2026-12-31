package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Nodes.wrap
import h8io.cfg.*

/** A map of a loaded configuration: a view over its resolved tree, its keys in the order they first appeared; no case
  * class, whose fields, printed one by one past `toString`, would show the text of a secret in the tree.
  */
private[psi] final class MapImpl[+I <: Id](val id: I, val tree: Tree.Map) extends Node.IMap[I] {
  override def apply(key: String): INode[Id.Key] = {
    val childId = Id.Key(key, id)
    tree.entries.get(key).fold[INode[Id.Key]](Node.None(childId, location))(wrap(childId, _))
  }

  override def tag: Option[Tag] = tree.tag

  override def location: Location = tree.location

  override def iterator: Iterator[Node.ISome[Id.Key]] =
    tree.keys.iterator.map(key => wrap(Id.Key(key, id), tree.entries(key)))

  override def size: Int = tree.keys.size

  override def -(key: String): MapImpl[I] = if (tree.entries.contains(key)) MapImpl(id, tree.removed(key)) else this

  /** The map as Psi source: the root as a document, its fields one per line, any other map as a value. */
  override def toString: String = if (id == Id.Root) Render.document(tree) else Render.value(tree)

  override def equals(other: Any): Boolean =
    other match {
      case that: MapImpl[?] => id == that.id && tree == that.tree
      case _ => false
    }

  override def hashCode: Int = (id, tree).##
}

private[psi] object MapImpl {
  def apply[I <: Id](id: I, tree: Tree.Map): MapImpl[I] = new MapImpl(id, tree)
}
