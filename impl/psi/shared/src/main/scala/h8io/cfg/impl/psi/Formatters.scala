package h8io.cfg.impl.psi

import h8io.reflect.Type

/** What a loader formats with: its transformers by the name the files call them by, the built-in `join` apart, and its
  * default decoders and encoders, each with the function its first step gave, the built-in decoder of `String` among
  * them.
  */
private[psi] final class Formatters(
    val named: Map[String, Transformer[?, ?]],
    decoders: Vector[Formatters.Default],
    encoders: Vector[Formatters.Default]) {

  /** The default decoder of exactly `tpe`, if any. */
  def decoder(tpe: Type[?]): Option[Formatters.Default] = decoders.find(_.tpe =:= tpe)

  /** The default encoder of exactly `tpe`, if any. */
  def encoder(tpe: Type[?]): Option[Formatters.Default] = encoders.find(_.tpe =:= tpe)
}

private[psi] object Formatters {

  /** A transformer's function, its types checked along the chain before it is called. */
  type Function = Any => Either[TransformerError, Any]

  /** A default decoder or encoder, of `tpe`, what it gives or takes. */
  final case class Default(tpe: Type[?], function: Function)

  /** The built-in default decoders. */
  val BuiltInDecoders: Vector[Default] = Vector(Default(Transformer.StringType, BuiltIn.decodeString))

  /** A loader's, with nothing registered. */
  val builtIn: Formatters = new Formatters(Map.empty, BuiltInDecoders, Vector.empty)
}
