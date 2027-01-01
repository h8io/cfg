package h8io.cfg.decoder

import h8io.cfg.Node

import scala.annotation.tailrec

/** Reads a node of a config tree as an `A`, or says what is wrong with it.
  *
  * It is given any node, a `Node.INone` included, so that a decoder may have a value for what is missing. One that has
  * none passes the nodes it does not take to [[Decoder.refuse]]:
  *
  * {{{
  * val text: Decoder[String] = {
  *   case Node.Scalar(_, _, value, _) => Right(value)
  *   case other => Decoder.refuse(other, "a string")
  * }
  * }}}
  */
trait Decoder[A] {
  def apply(node: Node): Either[DecodingErrors, A]
}

/** The decoders a program finds with nothing imported: of numbers, strings and durations, of an `Option`, and of
  * sequences and maps.
  */
object Decoder extends ScalarDecoders with CollectionDecoders {

  /** Reads `node` by the decoder of `A` in scope. */
  def decode[A](node: Node)(implicit decoder: Decoder[A]): Either[DecodingErrors, A] = decoder(node)

  /** The error of a decoder that has no value for a node of this kind, or for this text: [[Missing]] for a node that is
    * not there, [[Unexpected]] for any other.
    *
    * @param expected
    *   what the decoder takes, with its article, `"an Int"`; never what it found, which may be a secret
    */
  def refuse(node: Node, expected: String): Either[DecodingErrors, Nothing] =
    error(node match {
      case none: Node.INone[?] => Missing(none)
      case some: Node.ISome[?] => Unexpected(some, expected)
    })

  /** The error of a decoder that says itself what is wrong with `node`. The `reason` may quote the node: it is dropped,
    * for [[FailedOnSecret]], where the node is a secret or holds one, or holds too many nodes to look for one in all of
    * them.
    */
  def fail(node: Node, reason: String): Either[DecodingErrors, Nothing] =
    error(if (mayHoldSecret(List(Iterator.single(node)), SearchLimit)) FailedOnSecret(node) else Failed(node, reason))

  private def error(error: DecodingError): Either[DecodingErrors, Nothing] = Left(DecodingErrors(::(error, Nil)))

  /** How many nodes are searched for a secret. The aliases of YAML share nodes, so that a small file may hold a tree
    * with more of them than can be visited.
    */
  private[decoder] def SearchLimit: Int = 10000

  /** Whether a secret is among the nodes of `pending` and those below them, or more than `left` nodes are. It takes no
    * stack, a tree of HOCON being of any depth.
    */
  @tailrec private def mayHoldSecret(pending: List[Iterator[Node]], left: Int): Boolean =
    pending match {
      case Nil => false
      case nodes :: rest =>
        if (!nodes.hasNext) mayHoldSecret(rest, left)
        else if (left == 0) true
        else
          nodes.next() match {
            case _: Node.IScalar.Secret[?] => true
            case container: Node.IContainer[?, ?] => mayHoldSecret(container.iterator :: pending, left - 1)
            case _ => mayHoldSecret(pending, left - 1)
          }
    }
}
