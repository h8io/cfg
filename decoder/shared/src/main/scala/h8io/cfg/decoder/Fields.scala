package h8io.cfg.decoder

import h8io.cfg.Node

/** One or several fields of a map, read as an `A`. Each is read whatever the others gave, so that the errors of all are
  * found, and the keys are known before anything is read.
  */
sealed abstract class Fields[A] {

  /** The keys of the fields, in the order they were given. */
  def keys: List[String]

  private[decoder] def read(map: Node.Map): Either[DecodingErrors, A]

  /** These fields and the `other` ones. */
  final def zip[B](other: Fields[B]): Fields[(A, B)] = new Fields.Zip(this, other)
}

private[decoder] object Fields {

  /** Any number of fields, as the vector of their values. */
  final class All(fields: List[Field[?]]) extends Fields[Vector[Any]] {
    def keys: List[String] = fields.map(_.key)

    def read(map: Node.Map): Either[DecodingErrors, Vector[Any]] =
      CollectionDecoders.collect(fields.iterator, Vector.newBuilder[Any])(_.read(map))
  }

  final class Zip[A, B](first: Fields[A], second: Fields[B]) extends Fields[(A, B)] {
    def keys: List[String] = first.keys ::: second.keys

    def read(map: Node.Map): Either[DecodingErrors, (A, B)] =
      (first.read(map), second.read(map)) match {
        case (Right(a), Right(b)) => Right((a, b))
        case (Left(a), Left(b)) => Left(a ++ b)
        case (Left(a), _) => Left(a)
        case (_, Left(b)) => Left(b)
      }
  }
}

/** A field of a map, the value at `key`: [[Decoder.field]] makes one. */
final class Field[A] private[decoder] (val key: String, decoder: => Decoder[A], default: Option[() => A])
    extends Fields[A] {

  // taken when the first map is read, so that a decoder may have a field of the type it decodes
  private lazy val ofValue: Decoder[A] = decoder

  /** This field with a default, for a key that is missing. A `null`, or a value that is wrong, is not replaced by it.
    *
    * @param value
    *   evaluated each time it is needed
    */
  def or(value: => A): Field[A] = new Field(key, decoder, Some(() => value))

  def keys: List[String] = List(key)

  private[decoder] def read(map: Node.Map): Either[DecodingErrors, A] =
    (map(key), default) match {
      case (_: Node.INone[?], Some(value)) => Right(value())
      case (node, _) => ofValue(node)
    }
}
