package h8io.cfg.impl

import h8io.cfg.{Id, Node}

package object psi {

  /** A transformer that takes a node: what a chain of transformers starts from, a default one put before a chain that
    * starts from another type.
    */
  type Decoder[O] = Transformer[Node.Some, O]

  /** A transformer that gives a string: what a chain of transformers ends in, a default one put after a chain that ends
    * in another type.
    */
  type Encoder[I] = Transformer[I, String]

  /** The node at `id` for a value of a merged tree, its substitutions all resolved. */
  private[psi] def wrap[I <: Id](id: I, value: Tree.Value): Node.ISome[I] =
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
