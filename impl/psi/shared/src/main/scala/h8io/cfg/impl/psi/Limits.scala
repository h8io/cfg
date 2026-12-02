package h8io.cfg.impl.psi

import scala.util.control.ControlThrowable

/** Everything one load may take, and what it has taken so far, in one place: every phase of the load and every call in
  * it, early or late, counts against the same object, so that no path of the code holds a limit of its own.
  *
  * `depth` levels at most in the trees the load builds and in the resolution of their substitutions. `read`, the bytes
  * and the time reading the sources may take. The nodes the load adds beyond its sources' own, at most `nodeLimit`:
  * every node a handler built from a `Node`, every use counted, every node of a source parsed but on its first use in
  * the load that parsed it — a fragment a handler keeps and gives again, in this load or a later one, copies what was
  * read once — and those grafts copy. The characters of the scalars concatenations build, at most `characterLimit`,
  * those of every early call's arguments included.
  */
private[psi] final class Limits(val depth: Int, val nodeLimit: Int, val characterLimit: Int, val read: ReadBudget) {
  var nodes = 0L

  var characters = 0L

  /** The error of the first call to go past the node limit: the load's, as the read limit's is, so that a handler that
    * drops the fragment holding it does not drop it.
    */
  var error: Option[PsiError] = None

  /** The fragments this load parsed and has not used yet, by identity. */
  private val fresh =
    java.util.Collections.newSetFromMap(new java.util.IdentityHashMap[Fragment.Parsed, java.lang.Boolean])

  /** `fragment`, parsed in this load, its first use free. */
  def made(fragment: Fragment.Parsed): Fragment.Parsed = {
    val _ = fresh.add(fragment)
    fragment
  }

  /** Counts a use of `fragment`: none for the first in the load that parsed it, its nodes for any other. */
  def use(fragment: Fragment.Parsed): Unit =
    if (!fresh.remove(fragment)) count(Expand.size(fragment.document.statements))

  /** Counts `n` nodes more, before they are built; past the limit, [[Limits.TooLarge]]. */
  def count(n: Long = 1): Unit = {
    if (nodes + n > nodeLimit) throw Limits.TooLarge
    nodes += n
  }
}

private[psi] object Limits {

  /** A node a handler built that goes past the node limit. */
  case object TooLarge extends ControlThrowable
}
