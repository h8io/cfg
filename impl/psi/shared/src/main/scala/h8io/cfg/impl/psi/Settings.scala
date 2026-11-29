package h8io.cfg.impl.psi

import scala.concurrent.duration.FiniteDuration

/** What a [[PsiLoader]] is built with, every field validated by [[PsiBuilder.build]].
  *
  * @param directives
  *   the loader's directives, the markers and formatters likewise, each with the name it is registered by, in order
  *
  * @param properties
  *   the system properties `#prop` reads, `sys.props` at every load when none
  * @param environment
  *   the environment variables `#env` reads, `sys.env` when none
  */
private[psi] final case class Settings(
    directives: Vector[(String, Directive)] = Vector.empty,
    disabled: Vector[String] = Vector.empty,
    markers: Vector[(String, Marker)] = Vector.empty,
    formatters: Vector[(String, Formatter)] = Vector.empty,
    properties: Option[Map[String, String]] = None,
    environment: Option[Map[String, String]] = None,
    depthLimit: Int = PsiLoader.DefaultDepthLimit,
    nodeLimit: Int = PsiLoader.DefaultNodeLimit,
    characterLimit: Int = PsiLoader.DefaultCharacterLimit,
    readBytes: Int = ReadBudget.DefaultBytes,
    readTime: FiniteDuration = ReadBudget.DefaultTime)
