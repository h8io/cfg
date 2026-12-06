package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

import java.net.URL
import scala.annotation.varargs

/** The JVM's part of [[Psi]]: sources read from URLs, the class path's among them. */
trait PsiPlatform {
  private[psi] def loader: PsiLoader

  /** Loads and merges the sources at `urls`, in order, each named in locations by its URL as given. */
  @varargs def apply(urls: URL*): Either[PsiErrors, Node.IMap[Id.Root]] = loader.apply(urls*)

  /** Loads every `reference` on the class path, then the first `application` found ([[PsiLoader.standard]]). */
  def standard(): Either[PsiErrors, Node.IMap[Id.Root]] = loader.standard()

  /** Loads every `reference` on the class path, then the sources at `urls` ([[PsiLoader.withReferences]]). */
  @varargs def withReferences(urls: URL*): Either[PsiErrors, Node.IMap[Id.Root]] = loader.withReferences(urls*)
}
