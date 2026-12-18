package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

/** The built-in `#text`: the text of a file, a resource or a URL, one scalar where the call stands. The target is
  * written as `#include`'s, no extension looked for, and the bytes are decoded as UTF-8, a byte order mark at the start
  * skipped and nothing else changed: a final line break stays.
  */
private[psi] object Text extends Directive {
  def name: String = "text"

  def parameters: Seq[Parameter] = Target.parameters

  def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
    context.find(arguments, Nil)(url => context.read(url).map(_.map(url -> _))).flatMap {
      case Some(Some((url, bytes))) =>
        val name = context.nameOf(url)
        Source.decode(name, bytes) match {
          case Right(source) =>
            Right(Fragment(Node.IScalar.Plain(Id.Root, None, source.text, SourceLocation(name, 1, 1))))
          case Left(error) => Left(TextNotUtf8(name, error.location.line, error.location.column))
        }
      // the load's read limit gone, which the load reports, or an optional target not there
      case _ => Right(Fragment.None)
    }
}
