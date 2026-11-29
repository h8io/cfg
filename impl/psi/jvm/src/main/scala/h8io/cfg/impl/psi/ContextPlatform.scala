package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

import java.io.IOException
import java.net.URL

/** The JVM's part of a directive's context, in terms of the source the call stands in, the load's read budget, and the
  * parse of a source read, nested in the call.
  */
private[psi] trait ContextPlatform extends DirectiveContextPlatform {
  protected def current: Source

  protected def budget: ReadBudget

  protected def nested(source: Source): Fragment

  def url: Option[URL] = current.url

  def parse(url: URL): Either[IOException, Fragment] =
    Source.read(url.toString, url, budget) match {
      case Right(Some(source)) => Right(nested(source))
      // the load's budget gone, which the load reports: nothing to give, and no error of the fragment's
      case Right(None) =>
        Right(Fragment.Parsed(AST.Document(Vector.empty), SourceLocation(url.toString, 1, 1), Nil, Nil))
      case Left(SourceUnreadable(_, cause)) => Left(cause)
      case Left(error) =>
        Right(Fragment.Parsed(AST.Document(Vector.empty), SourceLocation(url.toString, 1, 1), error :: Nil, Nil))
    }

  def find[A](arguments: Node.IMap[Id.Root], extensions: Seq[String])(
      open: URL => Either[IOException, A]): Either[DirectiveError, Option[A]] =
    Include.find(arguments, extensions, url)(open)

  def read(url: URL): Either[IOException, Option[Array[Byte]]] = Source.bytes(url.toString, url, budget)
}
