package h8io.cfg.impl.psi

import h8io.cfg.Node
import h8io.reflect.Type

/** A transformer from a node to a string: a chain of it alone needs no default decoder or encoder. */
trait NodeToString extends Transformer[Node.Some, String] {
  final def in: Type[Node.Some] = Transformer.NodeType
  final def out: Type[String] = Transformer.StringType
}
