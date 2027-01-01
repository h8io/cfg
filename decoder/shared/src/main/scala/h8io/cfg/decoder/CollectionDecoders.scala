package h8io.cfg.decoder

import h8io.cfg.{Id, Node}

import scala.collection.mutable.Builder

/** The decoders of what may be missing, and of sequences and maps, whose every element is read and every error kept. */
private[decoder] trait CollectionDecoders {
  import CollectionDecoders.*

  /** `None` for a node that is missing and for a `null`; a value that is there and wrong is an error. */
  implicit def optionDecoder[A](implicit decoder: Decoder[A]): Decoder[Option[A]] = {
    case _: Node.INone[?] | _: Node.INull[?] => Right(None)
    case node => decoder(node).map(Some(_))
  }

  /** The elements of a sequence; a single value is not taken for a sequence of one. */
  implicit def vectorDecoder[A](implicit decoder: Decoder[A]): Decoder[Vector[A]] =
    sequence("a Vector", decoder)(Vector.newBuilder)

  implicit def listDecoder[A](implicit decoder: Decoder[A]): Decoder[List[A]] =
    sequence("a List", decoder)(List.newBuilder)

  implicit def seqDecoder[A](implicit decoder: Decoder[A]): Decoder[Seq[A]] = sequence("a Seq", decoder)(Seq.newBuilder)

  /** The values of a map by their keys. */
  implicit def mapDecoder[A](implicit decoder: Decoder[A]): Decoder[Map[String, A]] = {
    case map: Node.IMap[?] =>
      collect(map.iterator, Map.newBuilder[String, A])((node: Node.ISome[Id.Key]) =>
        decoder(node).map(node.id.key -> _))
    case other => Decoder.refuse(other, "a Map")
  }
}

private object CollectionDecoders {

  def sequence[A, C](expected: String, decoder: Decoder[A])(builder: => Builder[A, C]): Decoder[C] = {
    case seq: Node.ISeq[?] => collect(seq.iterator, builder)(decoder(_))
    case other => Decoder.refuse(other, expected)
  }

  /** What `decode` gives for every one of `nodes`, or the errors of all of them, in order. */
  def collect[N, A, C](nodes: Iterator[N], values: Builder[A, C])(
      decode: N => Either[DecodingErrors, A]): Either[DecodingErrors, C] = {
    val errors = List.newBuilder[DecodingError]
    nodes.foreach { node =>
      decode(node) match {
        case Right(value) => values += value
        case Left(failed) => errors ++= failed.errors
      }
    }
    errors.result() match {
      case some: ::[DecodingError] => Left(DecodingErrors(some))
      case Nil => Right(values.result())
    }
  }
}
