package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

private[psi] object Nodes {

  /** The node at `id` for a value of a merged tree, its substitutions all resolved. */
  def wrap[I <: Id](id: I, value: Tree.Value): Node.ISome[I] =
    value match {
      case Tree.Scalar(text, tag, location, false) => Node.IScalar.Plain(id, tag, text, location)
      case Tree.Scalar(text, tag, location, true) => Node.IScalar.Secret(id, tag, text, location)
      case Tree.Null(tag, location) => Node.INull(id, tag, location)
      case map: Tree.Map => MapImpl(id, map)
      case sequence: Tree.Sequence => SeqImpl(id, sequence)
      case _: Tree.Substitution | _: Tree.Concatenation | _: Tree.FormattedBlock | _: Tree.Injection | _: Tree.Contents |
          _: Tree.Layers | _: Tree.Kept | _: Tree.Called | _: Tree.CalledElements | _: Tree.Secret =>
        throw new IllegalStateException("An unresolved substitution at " + value.location.description)
    }
}
