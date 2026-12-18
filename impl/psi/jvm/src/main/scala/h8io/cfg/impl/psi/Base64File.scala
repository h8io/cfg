package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

import java.util.Base64

/** The built-in `#base64`: the bytes of a file, a resource or a URL, as they are, in Base64, one scalar where the call
  * stands. The target is written as `#include`'s, no extension looked for; the alphabet is the standard one, `+` and
  * `/`, padded with `=`, on one line.
  */
private[psi] object Base64File extends Directive {
  def name: String = "base64"

  def parameters: Seq[Parameter] = Target.parameters

  def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
    context.find(arguments, Nil)(url => context.read(url).map(_.map(url -> _))).map {
      case Some(Some((url, bytes))) =>
        Fragment(
          Node.IScalar.Plain(
            Id.Root, None, Base64.getEncoder.encodeToString(bytes), SourceLocation(context.nameOf(url), 1, 1)))
      // the load's read limit gone, which the load reports, or an optional target not there
      case _ => Fragment.None
    }
}
