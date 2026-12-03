package h8io.cfg.impl.psi

import h8io.cfg.Id

/** A path written after `\$`: from the root when `up` is 0, `\$a.b`; relative otherwise, from the container the
  * reference stands in and `up - 1` levels above it, written with `up` dots before its segments, `\$..a.b`.
  *
  * @param branch
  *   its segments, below the root for an absolute one and below where it starts for a relative one
  * @param from
  *   where a relative one starts, once known: one put again below where it was written keeps it
  */
private[psi] final case class Path(up: Int, branch: Id.Branch, from: Option[Id] = None) {

  /** As written, its dots included. */
  def written: String = "." * up + Message.path(branch)
}

private[psi] object Path {

  /** An absolute path. */
  def apply(branch: Id.Branch): Path = Path(0, branch, None)
}
