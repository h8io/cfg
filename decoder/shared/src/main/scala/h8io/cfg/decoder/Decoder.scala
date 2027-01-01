package h8io.cfg.decoder

import h8io.cfg.Node

import scala.annotation.{implicitNotFound, tailrec}
import scala.util.control.NonFatal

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
@implicitNotFound("no Decoder[${A}] is in scope; semiauto.deriveDecoder derives one for a case class")
trait Decoder[A] {
  def apply(node: Node): Either[DecodingErrors, A]

  /** What `f`, which cannot fail, makes of the value read. An exception it throws is a fault of the program's, and is
    * not caught.
    */
  final def map[B](f: A => B): Decoder[B] = node => this(node).map(f)

  /** What `f` makes of the value read, or the error it gives in its own words, which [[Decoder.fail]] says when to
    * drop.
    */
  final def emap[B](f: A => Either[String, B]): Decoder[B] =
    node => this(node).flatMap(f(_).fold(Decoder.fail(node, _), Right(_)))

  /** What `f` makes of the value read, an exception it throws being an error, with the message of the exception unless
    * [[Decoder.fail]] drops it: `Decoder[String].attempt(java.net.URI.create)`.
    */
  final def attempt[B](f: A => B): Decoder[B] =
    emap { value =>
      try Right(f(value))
      catch { case NonFatal(e) => Left(Option(e.getMessage).getOrElse(e.toString)) }
    }

  /** What this decoder reads, or, where it fails, what `other` does. Where both fail, the errors are those of both, one
    * that both give, such as a key missing, given once.
    */
  final def orElse(other: Decoder[A]): Decoder[A] =
    node =>
      this(node) match {
        case Left(first) => other(node).left.map(first.or)
        case right => right
      }
}

/** The decoders a program finds with nothing imported: of numbers, strings and durations, of an `Option`, of sequences
  * and maps, and of a [[Secret]]; and what makes one of an object, `Decoder.of`.
  */
object Decoder extends ScalarDecoders with PlatformDecoders with CollectionDecoders with ObjectDecoders {

  /** The decoder of `A` in scope, to make another of it: `Decoder[Int].map(…)`. */
  def apply[A](implicit decoder: Decoder[A]): Decoder[A] = decoder

  /** A field of a map, for `of`: the value at `key`, read by the decoder of `A` in scope, which is given a key that is
    * missing as well. That decoder is taken by name, so that an `A` may hold the type being decoded.
    */
  def field[A](key: String)(implicit decoder: => Decoder[A]): Field[A] = new Field(key, decoder, None)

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
