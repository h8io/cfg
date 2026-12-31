package h8io.cfg

/** A node in the config tree, tagged with its path type `I`.
  *
  * Every node in the tree is an `INode`. Use the type alias [[Node]] when the path type does not matter. Concrete
  * variants (all in the [[Node]] companion):
  *   - [[Node.INone]] — key was looked up but not found; also a [[NodeError]]
  *   - [[Node.INull]] — explicit null value in the source; also a [[NodeError]]
  *   - [[Node.IScalar]] — a leaf string value, plain or secret
  *   - [[Node.IMap]] / [[Node.ISeq]] — container nodes (map and sequence)
  *
  * @tparam I
  *   the [[Id]] subtype that describes this node's position in the tree
  */
sealed trait INode[+I <: Id] {
  def id: I

  /** Where to look in the source: where a node that is there was written, and for an [[Node.INone]] the location of the
    * container it is missing from.
    */
  def location: Location
}

object Node {

  /** A missing key or index — the node was looked up but did not exist in the parent container, so its id is always an
    * [[Id.Branch]], never the root.
    *
    * Also a [[NodeError]].
    *
    * @param id
    *   path at which the node was expected
    * @param location
    *   location of the container it is missing from, the node itself being nowhere in the source
    */
  final case class INone[+I <: Id.Branch](id: I, location: Location) extends INode[I] with NodeError {
    def node: INone[I] = this
  }

  /** Type alias for [[INone]] at an unspecified path, always below a container. */
  type None = INone[Id.Branch]

  object None {
    def apply[I <: Id.Branch](id: I, location: Location): INone[I] = INone(id, location)
    def unapply[I <: Id.Branch](node: INone[I]): scala.Some[(I, Location)] = Some((node.id, node.location))
  }

  /** A node that is physically present in the source (has a [[tag]], and its [[location]] is its own). */
  sealed trait ISome[+I <: Id] extends INode[I] {

    /** The tag written on this node in the source, with where it was written. Nothing is ever inferred, so it is `None`
      * when no tag was written or the backend has none.
      */
    def tag: Option[Tag]
  }

  /** Type alias for [[ISome]] with an unspecified path type. */
  type Some = ISome[Id]

  /** An explicit `null` value in the source.
    *
    * Also a [[NodeError]].
    *
    * @param id
    *   path of this node
    * @param tag
    *   the tag written on the node
    * @param location
    *   source location
    */
  final case class INull[+I <: Id](id: I, tag: Option[Tag], location: Location) extends ISome[I] with NodeError {
    def node: INull[I] = this
  }

  /** Type alias for [[INull]] with an unspecified path type. */
  type Null = INull[Id]

  object Null {
    def apply[I <: Id](id: I, tag: Option[Tag], location: Location): INull[I] = INull(id, tag, location)
    def unapply[I <: Id](node: INull[I]): scala.Some[(I, Option[Tag], Location)] =
      Some((node.id, node.tag, node.location))
  }

  /** A leaf node holding a single string value: [[IScalar.Plain]], or [[IScalar.Secret]] for a value the source marked
    * secret, which nothing writing the tree out shows.
    *
    * Scalars are always represented as strings; converting them is up to the consumer. Either kind is read alike, by
    * its [[value]], and matched alike, `case s: Node.IScalar[?]` or `case Node.IScalar(id, tag, value, location)`.
    */
  sealed trait IScalar[+I <: Id] extends ISome[I] {

    /** The raw string representation, a secret's included: only what writes the tree out hides a secret. */
    def value: String
  }

  /** Type alias for [[IScalar]] with an unspecified path type. */
  type Scalar = IScalar[Id]

  /** Matches a scalar of either kind. */
  object IScalar {
    def unapply[I <: Id](node: IScalar[I]): scala.Some[(I, Option[Tag], String, Location)] =
      Some((node.id, node.tag, node.value, node.location))

    /** A scalar in the clear.
      *
      * @param id
      *   path of this node
      * @param tag
      *   the tag written on the node
      * @param value
      *   raw string representation
      * @param location
      *   source location
      */
    final case class Plain[+I <: Id](id: I, tag: Option[Tag], value: String, location: Location) extends IScalar[I]

    /** A scalar the source marked secret: its [[value]] is the program's to read, and its `toString` shows `***` for
      * it. It is no case class, so that nothing printing a `Product` field by field, past `toString`, finds the value.
      *
      * @param id
      *   path of this node
      * @param tag
      *   the tag written on the node
      * @param value
      *   raw string representation
      * @param location
      *   source location
      */
    final class Secret[+I <: Id](val id: I, val tag: Option[Tag], val value: String, val location: Location)
        extends IScalar[I] {

      override def equals(other: Any): Boolean =
        other match {
          case that: Secret[?] =>
            id == that.id && tag == that.tag && value == that.value && location == that.location
          case _ => false
        }

      override def hashCode: Int = (id, tag, value, location).##

      override def toString: String =
        "IScalar.Secret(" + id.toString + "," + tag.toString + ",***," + location.toString + ")"
    }

    object Secret {
      def apply[I <: Id](id: I, tag: Option[Tag], value: String, location: Location): Secret[I] =
        new Secret(id, tag, value, location)
    }
  }

  /** Matches a scalar of either kind. */
  object Scalar {
    def unapply[I <: Id](node: IScalar[I]): scala.Some[(I, Option[Tag], String, Location)] = IScalar.unapply(node)

    /** Type alias for [[IScalar.Plain]] with an unspecified path type. */
    type Plain = IScalar.Plain[Id]

    /** Type alias for [[IScalar.Secret]] with an unspecified path type. */
    type Secret = IScalar.Secret[Id]
  }

  /** A container node (map or sequence): an iterable over its present children.
    *
    * A child is looked up by its segment alone — a key or an index — and the container builds the child's id from its
    * own, so a node it returns, missing or not, always sits directly below it.
    *
    * @tparam I
    *   path type of this node
    * @tparam CI
    *   path type of child nodes
    */
  sealed trait IContainer[+I <: Id, +CI <: Id] extends ISome[I] with Iterable[ISome[CI]] {
    override final def isEmpty: Boolean = size == 0
    override final def knownSize: Int = size
  }

  /** A map (object) node whose children are addressed by [[Id.Key]].
    *
    * The `-` operator returns a copy of the map with the given key removed.
    */
  trait IMap[+I <: Id] extends IContainer[I, Id.Key] {

    /** The child at `key`, with the id `Id.Key(key, id)`; an [[INone]] at this map's location if there is none. */
    def apply(key: String): INode[Id.Key]

    /** Returns this map without the entry for `key`. A no-op if `key` is absent. */
    def -(key: String): IMap[I]
  }

  /** Type alias for [[IMap]] with an unspecified path type. */
  type Map = IMap[Id]

  /** A sequence node whose children are addressed by [[Id.Index]]. */
  trait ISeq[+I <: Id] extends IContainer[I, Id.Index] {

    /** The child at `index`, with the id `Id.Index(index, id)`; an [[INone]] at this sequence's location if `index` is
      * out of bounds.
      */
    def apply(index: Int): INode[Id.Index]
  }

  /** Type alias for [[ISeq]] with an unspecified path type. */
  type Seq = ISeq[Id]
}
