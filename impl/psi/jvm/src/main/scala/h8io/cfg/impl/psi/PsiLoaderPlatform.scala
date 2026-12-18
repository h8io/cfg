package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

import java.io.IOException
import java.net.URL
import java.time.Clock
import scala.annotation.varargs
import scala.jdk.CollectionConverters.*

/** The JVM's part of [[PsiLoader]]: sources read from URLs, the class path's among them, `#include`, `#text`, `#base64`
  * and `#now`.
  */
trait PsiLoaderPlatform {
  private[psi] def limits(): Limits

  private[psi] def load(sources: Seq[Either[PsiError, Source]], limits: Limits)
      : Either[PsiErrors, Node.IMap[Id.Root]]

  /** The built-in directives of one load that the JVM alone has: those that read sources, and `#now`, which reads the
    * clock `settings` give, or the system's in its default zone, here, once.
    */
  private[psi] def platformDirectives(settings: PlatformSettings): Seq[(String, Directive)] =
    Seq(
      Include.name -> Include,
      Text.name -> Text,
      Base64File.name -> Base64File,
      Now.name -> new Now(settings.clock.getOrElse(Clock.systemDefaultZone())))

  /** Loads and merges the sources at `urls`, in order, each named in locations by its URL as given. */
  @varargs def apply(urls: URL*): Either[PsiErrors, Node.IMap[Id.Root]] = read(urls.map(Right(_)))

  /** Loads the configuration of a program that names no source: every `reference` on the class path, a library's
    * defaults, then over them the first `application` found, the program's own, each looked for as `.Ψ`, `.ψ` and
    * `.psi`. With no `application`, the references alone. Every `reference.Ψ` wins over every `reference.ψ`, and that
    * over every `reference.psi`; files of one name go in the order of the class path, which nothing fixes. Resources
    * are looked for with the thread's context class loader, and the sources are merged and resolved as one load.
    */
  def standard(): Either[PsiErrors, Node.IMap[Id.Root]] =
    read(PsiLoaderPlatform.references ++ PsiLoaderPlatform.application.map(Right(_)))

  /** Loads every `reference` on the class path, as [[standard]] does, then the sources at `urls` over them, in order:
    * the configuration of a program that names its own.
    */
  @varargs def withReferences(urls: URL*): Either[PsiErrors, Node.IMap[Id.Root]] =
    read(PsiLoaderPlatform.references ++ urls.map(Right(_)))

  /** Loads the sources at `urls`, in order, an error standing for one that could not even be looked for. */
  private def read(urls: Seq[Either[PsiError, URL]]): Either[PsiErrors, Node.IMap[Id.Root]] = {
    val limits = this.limits()
    load(
      urls.flatMap {
        case Right(url) =>
          Source.read(url.toString, url, limits.read) match {
            case Right(source) => source.map(Right(_)).toList
            case Left(error) => Left(error) :: Nil
          }
        case Left(error) => Left(error) :: Nil
      },
      limits
    )
  }
}

private[psi] object PsiLoaderPlatform {

  /** Every `reference` on the class path, lowest first: Psi's extensions in the reverse of their order, so that `.Ψ`
    * wins over `.ψ` and `.ψ` over `.psi`, and each in the order of the class path; an error for an extension the class
    * loader could not look for.
    */
  def references: Seq[Either[PsiError, URL]] = {
    val loader = Include.classLoader
    Include.Extensions.reverse.flatMap { extension =>
      val name = "reference" + extension
      try loader.getResources(name).asScala.map(Right(_)).toSeq
      catch { case e: IOException => Left(SourceUnreadable(name, e)) :: Nil }
    }
  }

  /** The first `application` on the class path, by Psi's extensions in their order. */
  def application: Option[URL] = {
    val loader = Include.classLoader
    Include.Extensions.iterator.flatMap(extension => Option(loader.getResource("application" + extension))).nextOption()
  }
}
