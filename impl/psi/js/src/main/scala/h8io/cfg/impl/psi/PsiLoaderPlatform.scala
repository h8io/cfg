package h8io.cfg.impl.psi

/** The platform's part of [[PsiLoader]]: in JavaScript, which reads no URL and has no `java.time`, no `#include`,
  * `#text`, `#base64` or `#now` either.
  */
trait PsiLoaderPlatform {

  /** The built-in directives the JVM alone has: none. */
  private[psi] def platformDirectives(settings: PlatformSettings): Seq[(String, Directive)] = Nil
}
