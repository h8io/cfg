package h8io.cfg.decoder

import h8io.cfg.{Id, Location, Node, NodeError}

/** What is wrong with a node read by a [[Decoder]]. The texts are for people and may change in any release.
  *
  * What stays compatible from 1.0 on is this trait: every error has a `node`, a `location` and a `message`. Which
  * errors there are, and the fields of each, may change in any release: a match on them needs a case for the rest,
  * which the compiler does not ask for, the trait being open.
  */
trait DecodingError extends NodeError {

  /** Where to look: the place of the node, or, for one that is missing, of the container it is missing from. */
  def location: Location = node.location

  /** What is wrong, with the path of the node and the place. It shows no text of a value marked secret. */
  def message: String

  /** The [[message]], and not the fields: a node may be a map, which would be printed whole. */
  override def toString: String = message
}

/** There is nothing at a key or an index, and the decoder has no value for that. */
final case class Missing(node: Node.None) extends DecodingError {
  def message: String = {
    val container =
      node.id match {
        case _: Id.Key => "map"
        case _: Id.Index => "sequence"
      }
    DecodingError.subject(node) + " is missing from the " + container + DecodingError.place(node)
  }
}

/** A node the decoder does not take: of another kind, or a scalar whose text is not what it reads.
  *
  * @param expected
  *   what the decoder takes, with its article: `"an Int"`
  */
final case class Unexpected(node: Node.Some, expected: String) extends DecodingError {
  def message: String = {
    val found =
      node match {
        case _: Node.INull[?] => " is null, not "
        case _: Node.IScalar[?] => " is not "
        case _: Node.IMap[?] => " is a map, not "
        case _: Node.ISeq[?] => " is a sequence, not "
      }
    DecodingError.subject(node) + found + expected + "," + DecodingError.place(node)
  }
}

/** A key of a map that is none of the `known` ones, where the decoder is [[ObjectDecoder.strict strict]]. */
final case class UnknownKey(node: Node.ISome[Id.Key], known: List[String]) extends DecodingError {
  def message: String =
    DecodingError.subject(node) + " is not a known key," + DecodingError.place(node) + "; the map takes " +
      (if (known.isEmpty) "none" else known.map(Id.Key(_, Id.Root).path).mkString(", "))
}

/** A node refused for a `reason` the decoder gives in its own words, which may quote it: [[Decoder.fail]] makes this
  * error only for a node with no secret in it.
  */
final case class Failed(node: Node, reason: String) extends DecodingError {
  def message: String = DecodingError.subject(node) + ": " + reason + "," + DecodingError.place(node)
}

/** A node refused for a reason that is not kept, as it may quote a secret. */
final case class FailedOnSecret(node: Node) extends DecodingError {
  def message: String =
    DecodingError.subject(node) + " is refused," + DecodingError.place(node) +
      "; the reason is not shown, as it may quote a secret"
}

private object DecodingError {

  /** The path of `node`; that of the root is empty, and it is named instead. */
  def subject(node: Node): String =
    node.id match {
      case _: Id.Root => "the root"
      case id => id.path
    }

  def place(node: Node): String = " at " + node.location.description
}
