package h8io.cfg.decoder

import h8io.cfg.Node

/** A decoder of a map whose keys are known: `Decoder.of` makes one of its fields, and `semiauto.deriveDecoder` of a
  * case class.
  *
  * A map that is missing is an error, even where each of its fields has a default: give the field that holds it a
  * default, or read it as an `Option`.
  */
final class ObjectDecoder[A] private (read: Node.Map => Either[DecodingErrors, A], keys: List[String], exact: Boolean)
    extends Decoder[A] {

  /** The same decoder, refusing every key that is none of its fields, each with an [[UnknownKey]]; without it they are
    * ignored. It holds for this map, and not for those inside it, whose decoders are strict or not by themselves.
    */
  def strict: ObjectDecoder[A] = new ObjectDecoder(read, keys, exact = true)

  def apply(node: Node): Either[DecodingErrors, A] =
    node match {
      case map: Node.IMap[?] =>
        val result = read(map)
        if (exact) unknown(map).fold(result)(errors => Left(result.fold(_ ++ errors, _ => errors)))
        else result
      case other => Decoder.refuse(other, "a map")
    }

  private def unknown(map: Node.Map): Option[DecodingErrors] = {
    val errors: List[DecodingError] =
      map.iterator.filterNot(node => known(node.id.key)).map(UnknownKey(_, keys)).toList
    errors match {
      case some: ::[DecodingError] => Some(DecodingErrors(some))
      case Nil => None
    }
  }

  private val known: Set[String] = keys.toSet
}

private[decoder] object ObjectDecoder {
  def apply[A, B](fields: Fields[A])(make: A => B): ObjectDecoder[B] =
    new ObjectDecoder(fields.read(_).map(make), fields.keys.distinct, exact = false)
}
