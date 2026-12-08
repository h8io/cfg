package h8io.cfg.impl.psi

import h8io.reflect.Type

/** What a loader formats with: its transformers by the name the files call them by, the built-in `join` apart, and its
  * default decoders and encoders by type, each the function its first step gave, the built-in decoder of `String` among
  * them. A `Type` equals another when they are `=:=`, and is the key.
  */
private[psi] final class Transformers(
    val named: Map[String, Transformer[?, ?]],
    decoders: Map[Type[?], Transformers.Function],
    encoders: Map[Type[?], Transformers.Function]) {

  /** The default decoder of exactly `tpe`, if any. */
  def decoder(tpe: Type[?]): Option[Transformers.Function] = decoders.get(tpe)

  /** The default encoder of exactly `tpe`, if any. */
  def encoder(tpe: Type[?]): Option[Transformers.Function] = encoders.get(tpe)
}

private[psi] object Transformers {

  /** A transformer's function, its types checked along the chain before it is called. */
  type Function = Any => Either[TransformerError, Any]

  /** The built-in default decoders. */
  val BuiltInDecoders: Map[Type[?], Function] = Map(Transformer.StringType -> BuiltIn.decodeString)

  /** A loader's, with nothing registered. */
  val builtIn: Transformers = new Transformers(Map.empty, BuiltInDecoders, Map.empty)
}
