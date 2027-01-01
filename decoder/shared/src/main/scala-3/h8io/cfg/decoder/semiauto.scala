package h8io.cfg.decoder

import h8io.cfg.decoder.internal.Macros

/** Decoders written by the compiler, on request. */
object semiauto {

  /** A decoder of a case class by its fields: the keys are their names, a default value is that of the field, and each
    * is read by the decoder of its type in scope. It is what [[Decoder.field]] and `Decoder.of` make by hand, so that
    * it may be made [[ObjectDecoder.strict strict]] as well.
    */
  inline def deriveDecoder[A]: ObjectDecoder[A] = ${ Macros.decoder[A] }
}
