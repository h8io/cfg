package h8io.cfg.impl.psi

import java.io.IOException

/** Why `#include` failed, carried by the [[DirectiveFailed]] at the call. */
sealed trait IncludeError extends DirectiveError

/** No target, or more than one: `targets` names the ones given, of `file`, `resource` and `url`. */
final case class IncludeTargets(targets: List[String]) extends IncludeError {
  def message: String = "exactly one of file, resource and url is required, given " + targets.mkString("[", ", ", "]")
}

/** `optional` neither `true` nor `false`. */
final case class IncludeOptional(value: String) extends IncludeError {
  def message: String = "optional is true or false, not " + value
}

/** A target that is no path or URL at all. */
final case class IncludeInvalidTarget(target: String) extends IncludeError {
  def message: String = target + " is no path or URL"
}

/** A target that is not there, and the include not optional. */
final case class IncludeNotFound(target: String) extends IncludeError {
  def message: String = target + " is not found"
}

/** A target that is there and cannot be read, optional or not. */
final case class IncludeUnreadable(target: String, cause: IOException) extends IncludeError {
  def message: String = target + " cannot be read: " + cause.toString
}
