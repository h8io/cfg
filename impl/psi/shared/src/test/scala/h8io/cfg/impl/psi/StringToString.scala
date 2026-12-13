package h8io.cfg.impl.psi

import h8io.reflect.Type

/** A transformer from a string to a string, which a chain starts from through the built-in default decoder of `String`.
  */
trait StringToString extends Transformer[String, String] {
  final def in: Type[String] = Transformer.StringType
  final def out: Type[String] = Transformer.StringType
}

object StringToString {

  /** A transformer of no arguments giving `f` of what it is given. */
  def apply(f: String => Either[TransformerError, String]): StringToString =
    new StringToString {
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: h8io.cfg.Node.IMap[h8io.cfg.Id.Root])
          : Either[TransformerError, String => Either[TransformerError, String]] = Right(f)
    }

  /** Gives what it is given. */
  val keeps: StringToString = StringToString(Right(_))
}
