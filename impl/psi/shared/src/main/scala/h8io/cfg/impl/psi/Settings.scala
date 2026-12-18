package h8io.cfg.impl.psi

import scala.concurrent.duration.FiniteDuration

/** What a [[PsiLoader]] is built with, every field validated by [[PsiBuilder.build]].
  *
  * @param directives
  *   the loader's directives, and its transformers likewise, each with the name it is registered by, in order
  * @param decoders
  *   the loader's default decoders, and its default encoders likewise, in order
  *
  * @param properties
  *   the system properties `#prop` reads, `sys.props` at every load when none
  * @param environment
  *   the environment variables `#env` reads, `sys.env` when none
  * @param reading
  *   whether a source may make the loader read, `#include`, `#text`, `#base64` and the directive context; not once
  *   turned off
  * @param platform
  *   what the platform adds: on the JVM, the clock `#now` reads
  */
private[psi] final case class Settings(
    directives: Vector[(String, Directive)] = Vector.empty,
    disabled: Vector[String] = Vector.empty,
    transformers: Vector[(String, Transformer[?, ?])] = Vector.empty,
    decoders: Vector[Decoder[?]] = Vector.empty,
    encoders: Vector[Encoder[?]] = Vector.empty,
    properties: Option[Map[String, String]] = None,
    environment: Option[Map[String, String]] = None,
    reading: Boolean = true,
    platform: PlatformSettings = PlatformSettings(),
    depthLimit: Int = PsiLoader.DefaultDepthLimit,
    nodeLimit: Int = PsiLoader.DefaultNodeLimit,
    characterLimit: Int = PsiLoader.DefaultCharacterLimit,
    readBytes: Int = ReadBudget.DefaultBytes,
    readTime: FiniteDuration = ReadBudget.DefaultTime)
