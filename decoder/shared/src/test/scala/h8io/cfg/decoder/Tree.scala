package h8io.cfg.decoder

import h8io.cfg.{INode, Id, Location, Node}

/** Trees for the tests, each node at the place named. */
object Tree {
  final case class At(description: String) extends Location

  final case class MapNode[+I <: Id](id: I, location: Location, children: List[Node.ISome[Id.Key]])
      extends Node.IMap[I] {
    def tag: Option[h8io.cfg.Tag] = None
    def iterator: Iterator[Node.ISome[Id.Key]] = children.iterator
    override def size: Int = children.size
    def apply(key: String): INode[Id.Key] =
      children.find(_.id.key == key).getOrElse(Node.INone(Id.Key(key, id), location))
    def -(key: String): MapNode[I] = copy(children = children.filterNot(_.id.key == key))
    override def toString: String = "the whole map"
  }

  /** A sequence whose elements are made anew each time they are visited, as the loaders' views make them. */
  final class SeqNode[+I <: Id](val id: I, val location: Location, override val size: Int)(
      element: Id.Index => Node.ISome[Id.Index])
      extends Node.ISeq[I] {
    def tag: Option[h8io.cfg.Tag] = None
    def iterator: Iterator[Node.ISome[Id.Index]] = Iterator.tabulate(size)(i => element(Id.Index(i, id)))
    def apply(index: Int): INode[Id.Index] = {
      val at = Id.Index(index, id)
      if (at.fits(size)) element(at) else Node.INone(at, location)
    }
  }

  val Port: Id.Key = Id.Key("port", Id.Key("database", Id.Root))

  def plain[I <: Id](id: I, value: String): Node.ISome[I] = Node.IScalar.Plain(id, None, value, At("f:3:7"))

  def secret[I <: Id](id: I, value: String): Node.ISome[I] = Node.IScalar.Secret(id, None, value, At("f:3:7"))
}
