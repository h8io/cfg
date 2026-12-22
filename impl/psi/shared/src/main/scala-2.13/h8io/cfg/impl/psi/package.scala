package h8io.cfg.impl

import h8io.cfg.Node

package object psi {

  /** A transformer that takes a node: what a chain of transformers starts from, a default one put before a chain that
    * starts from another type.
    */
  type Decoder[O] = Transformer[Node.Some, O]

  /** A transformer that gives a string: what a chain of transformers ends in, a default one put after a chain that ends
    * in another type.
    */
  type Encoder[I] = Transformer[I, String]
}
