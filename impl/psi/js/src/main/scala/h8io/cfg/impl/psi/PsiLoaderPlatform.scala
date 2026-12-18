package h8io.cfg.impl.psi

/** The platform's part of [[PsiLoader]]: in JavaScript, which reads no URL, no `#include` or `#text` either. */
trait PsiLoaderPlatform {

  /** The built-in directives that read sources: none. */
  private[psi] def platformDirectives: Seq[(String, Directive)] = Nil
}
