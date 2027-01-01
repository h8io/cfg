package h8io.cfg.decoder

import h8io.cfg.{INode, Id, Location, Node, Tag}

/** A value that no log is to show: its `toString` is `***`, whatever it holds. It is no case class, so that nothing
  * printing a `Product` field by field, past `toString`, finds the value. What takes the [[value]] out answers for it.
  */
final class Secret[+A](val value: A) {

  override def equals(other: Any): Boolean =
    other match {
      case that: Secret[?] => value == that.value
      case _ => false
    }

  override def hashCode: Int = value.##

  override def toString: String = "***"
}

object Secret {
  def apply[A](value: A): Secret[A] = new Secret(value)

  /** Reads an `A`, from a value the source marked secret or from any other. Its errors are in both cases those of a
    * marked one: no text of it is in them, and no reason a program gives that may quote it.
    */
  implicit def secretDecoder[A](implicit decoder: Decoder[A]): Decoder[Secret[A]] = {
    case none: Node.INone[?] => decoder(none).map(Secret(_))
    case some: Node.ISome[?] => decoder(marked(some.id, some)).map(Secret(_))
  }

  /** `node`, whose id is `id`, with every scalar in it marked secret, as if the source had marked it. */
  private def marked[I <: Id](id: I, node: Node.Some): Node.ISome[I] =
    node match {
      case Node.IScalar(_, tag, value, location) => Node.IScalar.Secret(id, tag, value, location)
      case map: Node.IMap[?] => new MarkedMap(id, map)
      case seq: Node.ISeq[?] => new MarkedSeq(id, seq)
      case Node.INull(_, tag, location) => Node.INull(id, tag, location)
    }

  private def marked[I <: Id](node: INode[I]): INode[I] =
    node match {
      case some: Node.ISome[?] => marked(node.id, some)
      case _ => node
    }

  // printed as any Iterable, by the nodes in them, whose texts are hidden

  private final class MarkedMap[+I <: Id](val id: I, underlying: Node.Map) extends Node.IMap[I] {
    def tag: Option[Tag] = underlying.tag
    def location: Location = underlying.location
    def iterator: Iterator[Node.ISome[Id.Key]] = underlying.iterator.map(node => marked(node.id, node))
    override def size: Int = underlying.size
    def apply(key: String): INode[Id.Key] = marked(underlying(key))
    def -(key: String): Node.IMap[I] = new MarkedMap(id, underlying - key)
  }

  private final class MarkedSeq[+I <: Id](val id: I, underlying: Node.Seq) extends Node.ISeq[I] {
    def tag: Option[Tag] = underlying.tag
    def location: Location = underlying.location
    def iterator: Iterator[Node.ISome[Id.Index]] = underlying.iterator.map(node => marked(node.id, node))
    override def size: Int = underlying.size
    def apply(index: Int): INode[Id.Index] = marked(underlying(index))
  }
}
