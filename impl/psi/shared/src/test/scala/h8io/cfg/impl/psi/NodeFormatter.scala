package h8io.cfg.impl.psi

import h8io.cfg.Node
import h8io.reflect.Type

/** A transformer from a node to a string, a chain of one link alone: what a formatter was before chains. */
trait NodeFormatter extends Transformer[Node.Some, String] {
  final def in: Type[Node.Some] = Transformer.NodeType
  final def out: Type[String] = Transformer.StringType
}
