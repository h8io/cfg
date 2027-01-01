package h8io.cfg.impl.yaml

import h8io.cfg.{Id, Location, Node}
import org.snakeyaml.engine.v2.api.lowlevel.{Present, Serialize}
import org.snakeyaml.engine.v2.api.{DumpSettings, LoadSettings}
import org.snakeyaml.engine.v2.common.FlowStyle
import org.snakeyaml.engine.v2.composer.Composer
import org.snakeyaml.engine.v2.exceptions.{Mark, YamlEngineException}
import org.snakeyaml.engine.v2.nodes.{MappingNode, Node as YamlNode, NodeTuple, ScalarNode, SequenceNode, Tag}
import org.snakeyaml.engine.v2.parser.ParserImpl
import org.snakeyaml.engine.v2.scanner.StreamReader
import org.snakeyaml.engine.v2.schema.{CoreSchema, Schema}

import java.io.Reader
import java.util.{Collections, IdentityHashMap, List as JList, Optional}
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

private[yaml] object Nodes {

  /** YAML 1.2 core schema: `~`, `Null` and `NULL` are nulls and `<<` merge keys are supported. */
  val CoreSchemaInstance: Schema = new CoreSchema

  /** How a node is written, with anchors named for this one rendering ([[Anchors]]). */
  private def dumpSettings(): DumpSettings =
    DumpSettings.builder().setSchema(CoreSchemaInstance).setAnchorGenerator(new Anchors).build()

  def settings(label: String): LoadSettings =
    LoadSettings.builder().setLabel(label).setSchema(CoreSchemaInstance).build()

  /** How many levels a configuration may nest, each mapping and sequence one, the root's among them: snakeyaml-engine
    * composes a document, and this module walks it, by recursion with no limit of its own, and the default stack of 1
    * MB overflows before 1 000 levels of block mappings, a `StackOverflowError` that may leave a class broken for the
    * JVM. 256, a quarter of that.
    */
  def DepthLimit: Int = 256

  /** Composes a single YAML document, returning an empty mapping for an empty input. What cannot be parsed is a
    * `YamlEngineException`, an escape past what an integer holds, `"\UFFFFFFFF"`, among it, which snakeyaml-engine lets
    * out as the `NumberFormatException` it is.
    */
  def compose(settings: LoadSettings, reader: Reader): YamlNode =
    try
      validated(
        new Composer(settings, new Bounded(new ParserImpl(settings, new StreamReader(settings, reader))))
          .getSingleNode
          .orElse(emptyMapping))
    catch {
      case e: IllegalArgumentException =>
        throw new YamlEngineException(settings.getLabel + " cannot be parsed: " + e.getMessage, e)
    }

  def tooDeep(location: Location): YamlEngineException =
    new YamlEngineException(s"A configuration nests deeper than $DepthLimit levels at ${location.description}")

  /** Rejects a tree deeper than [[DepthLimit]] once its aliases are followed: an anchor nested deep and used deep makes
    * the tree deeper than its source, which the parser has bounded. Each node is visited once however often it is
    * reused, its height kept for every later use. A node that an alias makes contain itself never gets here, the parser
    * having refused it ([[Bounded]]). Keys need no check: snakeyaml-engine refuses keys that are not scalars by
    * default, recursive ones included, which is also what makes `keyOf`'s cast safe.
    *
    * A mapping that repeats a key is left with the last of its entries, once for every node that shares it.
    */
  def validated(root: YamlNode): YamlNode = {
    val heights = new IdentityHashMap[YamlNode, Integer]
    // the levels `node` opens, `above` levels standing above it in `parent`; never deeper than the limit, a node used
    // again past it reported in the parent, where the alias stands, rather than where its anchor does
    def visit(node: YamlNode, above: Int, parent: YamlNode): Int =
      Option(heights.get(node)).fold {
        // a mapping or a sequence opens a level, past the limit failing before its children are visited
        def nested(children: Iterator[YamlNode]): Int =
          if (above + 1 > DepthLimit) throw tooDeep(LocationImpl(node))
          else 1 + children.map(visit(_, above + 1, node)).foldLeft(0)(math.max)
        val height = node match {
          case mapping: MappingNode =>
            val levels = nested(mapping.getValue.asScala.iterator.map(_.getValueNode))
            mapping.setValue(collapsed(mapping).asJava)
            levels
          case sequence: SequenceNode => nested(sequence.getValue.asScala.iterator)
          case _ => 0
        }
        heights.put(node, height)
        height
      } { height =>
        if (above + height > DepthLimit) throw tooDeep(LocationImpl(parent))
        height.intValue
      }
    val _ = visit(root, 0, root)
    root
  }

  def emptyMapping: MappingNode =
    new MappingNode(
      Tag.MAP,
      true,
      Collections.emptyList[NodeTuple],
      FlowStyle.BLOCK,
      Optional.empty[Mark],
      Optional.empty[Mark])

  /** The tag written in the source without its leading `!`, located at its node, or none when the tag was inferred by
    * the resolver or is the non-specific `!`.
    */
  @inline def tagOf(node: YamlNode): Option[h8io.cfg.Tag] =
    if (node.isResolved) None
    else {
      val tag = node.getTag.getValue
      Some(h8io.cfg.Tag(if (tag.startsWith("!")) tag.substring(1) else tag, LocationImpl(node)))
    }

  @inline def keyOf(tuple: NodeTuple): String = tuple.getKeyNode.asInstanceOf[ScalarNode].getValue

  @inline def wrap[I <: Id](id: I, node: YamlNode): Node.ISome[I] =
    node match {
      case mapping: MappingNode => wrap(id, mapping)
      case sequence: SequenceNode => SeqImpl(id, sequence)
      case scalar: ScalarNode if scalar.getTag == Tag.NULL => Node.Null(id, tagOf(scalar), LocationImpl(scalar))
      case scalar: ScalarNode => Node.IScalar.Plain(id, tagOf(scalar), scalar.getValue, LocationImpl(scalar))
      case _ =>
        throw new YamlEngineException(
          s"Unexpected ${node.getNodeType.toString} node at ${LocationImpl(node).description}")
    }

  @inline def wrap[I <: Id](id: I, mapping: MappingNode): Node.IMap[I] = MapImpl(id, mapping)

  /** The entries of a mapping as composed, in source order, each key repeated left with its last, which stands where
    * the first did, as an entry an overlay replaces does.
    */
  private def collapsed(mapping: MappingNode): Vector[NodeTuple] =
    mapping.getValue.asScala.iterator.map(tuple => keyOf(tuple) -> tuple).to(mutable.LinkedHashMap).valuesIterator
      .toVector

  /** The entries of a mapping in source order, by key. */
  def entriesOf(mapping: MappingNode): Vector[(String, NodeTuple)] =
    mapping.getValue.asScala.iterator.map(tuple => keyOf(tuple) -> tuple).toVector

  /** A mapping with the tag, style and location of `source` but a different set of entries. */
  def copyOf(source: MappingNode, tuples: JList[NodeTuple]): MappingNode =
    new MappingNode(
      source.getTag,
      source.isResolved,
      tuples,
      source.getFlowStyle,
      source.getStartMark,
      source.getEndMark)

  /** Overlays `next` onto `previous`: mappings are merged key by key, anything else is replaced outright. */
  def merge(previous: YamlNode, next: YamlNode): YamlNode = new Merging().merge(previous, next)

  /** Overlays the mapping `overlay` onto `base`, key by key. */
  def mergeMappings(base: MappingNode, overlay: MappingNode): MappingNode =
    new Merging().mappings(base, overlay)

  /** `node` as YAML, every tag written in the source written again ([[Written]]). */
  def render(node: YamlNode): String = {
    val settings = dumpSettings()
    val events = new Serialize(settings).serializeOne(node).asScala.toVector
    new Present(settings).emitToString(Written(node, events).iterator.asJava)
  }
}
