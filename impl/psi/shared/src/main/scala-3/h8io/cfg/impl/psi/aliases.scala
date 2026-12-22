package h8io.cfg.impl.psi

import h8io.cfg.Node

// The compiler keeps these aliases in a class named after this file, aliases$package, and the programs compiled against
// them name it: renaming the file, or moving an alias to another, breaks them.

/** A transformer that takes a node: what a chain of transformers starts from, a default one put before a chain that
  * starts from another type.
  */
type Decoder[O] = Transformer[Node.Some, O]

/** A transformer that gives a string: what a chain of transformers ends in, a default one put after a chain that ends
  * in another type.
  */
type Encoder[I] = Transformer[I, String]
