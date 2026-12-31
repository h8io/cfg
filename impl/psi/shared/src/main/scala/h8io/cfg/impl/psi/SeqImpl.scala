package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Nodes.wrap
import h8io.cfg.*

/** A sequence of a loaded configuration: a view over its merged tree; no case class, whose fields, printed one by one
  * past `toString`, would show the text of a secret in the tree.
  */
private[psi] final class SeqImpl[+I <: Id](val id: I, val tree: Tree.Sequence) extends Node.ISeq[I] {
  override def apply(index: Int): INode[Id.Index] = {
    val childId = Id.Index(index, id)
    if (childId.fits(size)) wrap(childId, tree.elements(index)) else Node.None(childId, location)
  }

  override def tag: Option[Tag] = tree.tag

  override def iterator: Iterator[Node.ISome[Id.Index]] =
    tree.elements.iterator.zipWithIndex.map { case (value, i) => wrap(Id.Index(i, id), value) }

  override def location: Location = tree.location

  override def size: Int = tree.elements.size

  /** The sequence as Psi source, as a value. */
  override def toString: String = Render.value(tree)

  override def equals(other: Any): Boolean =
    other match {
      case that: SeqImpl[?] => id == that.id && tree == that.tree
      case _ => false
    }

  override def hashCode: Int = (id, tree).##
}

private[psi] object SeqImpl {
  def apply[I <: Id](id: I, tree: Tree.Sequence): SeqImpl[I] = new SeqImpl(id, tree)
}
