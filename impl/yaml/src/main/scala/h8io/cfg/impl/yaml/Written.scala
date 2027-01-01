package h8io.cfg.impl.yaml

import org.snakeyaml.engine.v2.events.*
import org.snakeyaml.engine.v2.nodes.{MappingNode, Node as YamlNode, SequenceNode}

import scala.jdk.CollectionConverters.*

/** The events snakeyaml-engine's serializer gives for `root`, with the tag of every node whose tag was written in the
  * source made explicit. The serializer leaves a tag out wherever the resolver would infer it, `!!str` on `hello` and
  * `!!map` on any mapping, never asking whether it was written; [[Nodes.tagOf]] reports it, so the text would read back
  * without it.
  *
  * The events follow the nodes in the order the serializer visits them: a node it has already written is an alias, with
  * nothing below it.
  */
private[yaml] final class Written private (events: Vector[Event]) {
  private val out = Vector.newBuilder[Event]
  private var next = 0

  private def take(): Event = {
    val event = events(next)
    next += 1
    event
  }

  private def visit(node: YamlNode): Unit =
    take() match {
      case alias: AliasEvent => out += alias
      case scalar: ScalarEvent =>
        out +=
          (if (node.isResolved) scalar
           else
             new ScalarEvent(
               scalar.getAnchor,
               scalar.getTag.map(Written.shorthand(_)),
               new ImplicitTuple(false, false),
               scalar.getValue,
               scalar.getScalarStyle,
               scalar.getStartMark,
               scalar.getEndMark
             ))
      case start: SequenceStartEvent =>
        out +=
          (if (node.isResolved) start
           else
             new SequenceStartEvent(
               start.getAnchor,
               start.getTag.map(Written.shorthand(_)),
               false,
               start.getFlowStyle,
               start.getStartMark,
               start.getEndMark))
        node.asInstanceOf[SequenceNode].getValue.asScala.foreach(visit)
        out += take()
      case start: MappingStartEvent =>
        out +=
          (if (node.isResolved) start
           else
             new MappingStartEvent(
               start.getAnchor,
               start.getTag.map(Written.shorthand(_)),
               false,
               start.getFlowStyle,
               start.getStartMark,
               start.getEndMark))
        node.asInstanceOf[MappingNode].getValue.asScala.foreach { tuple =>
          visit(tuple.getKeyNode)
          visit(tuple.getValueNode)
        }
        out += take()
      // the serializer writes a node with one of the above, and the composer reads no comments
      case other => throw new IllegalStateException("An event of no node, " + other.toString + ", for a node")
    }

  private def result(root: YamlNode): Vector[Event] = {
    val first = events.indexWhere(_.isInstanceOf[NodeEvent])
    out ++= events.take(first)
    next = first
    visit(root)
    out ++= events.drop(next)
    out.result()
  }
}

private[yaml] object Written {
  private def Core: String = "tag:yaml.org,2002:"

  /** `tag` as the emitter has to be given it to write one that reads back. It writes a tag as a shorthand, `!a` or
    * `!!a`, whatever follows the `!`, and there a second `!` ends a handle and `,`, `[` and `]` end the tag; escaped,
    * they are read as they are. The composer leaves no other such character in a tag unescaped.
    */
  private def shorthand(tag: String): String =
    if (tag.startsWith("!")) "!" + escaped(tag.substring(1))
    else if (tag.startsWith(Core)) Core + escaped(tag.substring(Core.length))
    else tag

  private def escaped(suffix: String): String =
    suffix.replace("!", "%21").replace(",", "%2C").replace("[", "%5B").replace("]", "%5D")

  def apply(root: YamlNode, events: Vector[Event]): Vector[Event] = new Written(events).result(root)
}
