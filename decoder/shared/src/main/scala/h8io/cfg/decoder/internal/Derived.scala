package h8io.cfg.decoder.internal

import h8io.cfg.decoder.{Field, Fields, ObjectDecoder}

/** What the code `semiauto.deriveDecoder` writes calls. Not part of the API. */
object Derived {

  /** A decoder of a map by any number of `fields`, `make` being given their values in order. */
  def apply[A](fields: Field[?]*)(make: Vector[Any] => A): ObjectDecoder[A] =
    ObjectDecoder(new Fields.All(fields.toList))(make)
}
