package h8io.cfg

/** A [[CfgError]] tied to a specific [[Node]].
  *
  * When processing a node produces an error, the error should carry that node so callers can report exactly where in
  * the tree the problem occurred. No node is an error itself, a [[Node.INone]] and a [[Node.INull]] included.
  */
trait NodeError extends CfgError {
  def node: Node
}
