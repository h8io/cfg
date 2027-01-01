package h8io.cfg.impl.yaml

import h8io.cfg.impl.yaml.context.*
import h8io.cfg.impl.yaml.Nodes.{entriesOf, keyOf, merge, wrap}
import h8io.cfg.{Id, Node}
import org.scalatest.Inside
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.snakeyaml.engine.v2.nodes.ScalarNode

import scala.jdk.CollectionConverters.*

class MergeTest extends AnyFlatSpec with Matchers with Inside {
  private def merged(previous: String, next: String): Node.ISome[Id.Root] =
    wrap(Id.Root, merge(parse(previous), parse(next)))

  private def scalars(node: Node.ISome[?]): List[(String, String)] =
    inside(node) { case map: Node.IMap[?] =>
      map.iterator.map {
        inside(_) { case Node.Scalar(Id.Key(key, _), _, scalar, _) => key -> scalar }
      }.toList
    }

  "merge" should "keep the entries that the overlay does not mention" in {
    scalars(merged("{a: 1, b: 2}", "{b: 3}")) should contain theSameElementsInOrderAs List("a" -> "1", "b" -> "3")
  }

  it should "append the entries that only the overlay defines" in {
    scalars(merged("{a: 1}", "{b: 2, c: 3}")) should
      contain theSameElementsInOrderAs List("a" -> "1", "b" -> "2", "c" -> "3")
  }

  it should "merge nested mappings key by key" in
    inside(merged("{server: {host: h, port: 1}}", "{server: {port: 2, secure: true}}")) {
      case map: Node.IMap[?] =>
        scalars(map("server").asInstanceOf[Node.ISome[Id.Key]]) should
          contain theSameElementsInOrderAs List("host" -> "h", "port" -> "2", "secure" -> "true")
    }

  it should "replace a sequence rather than concatenate it" in
    inside(merged("{hosts: [a, b, c]}", "{hosts: [x]}")) { case map: Node.IMap[?] =>
      inside(map("hosts")) { case hosts: Node.ISeq[?] =>
        hosts.iterator.map {
          inside(_) { case Node.Scalar(_, _, scalar, _) => scalar }
        }.toList should contain theSameElementsInOrderAs List("x")
      }
    }

  it should "replace a mapping by a scalar" in {
    scalars(merged("{a: {b: 1}}", "{a: 2}")) should contain theSameElementsInOrderAs List("a" -> "2")
  }

  it should "replace a scalar by a mapping" in
    inside(merged("{a: 1}", "{a: {b: 2}}")) { case map: Node.IMap[?] =>
      scalars(map("a").asInstanceOf[Node.ISome[Id.Key]]) should contain theSameElementsInOrderAs List("b" -> "2")
    }

  it should "return the overlay when neither side is a mapping" in {
    val previous = parse("[a]")
    val overlay = parse("[b]")
    merge(previous, overlay) should be theSameInstanceAs overlay
  }

  it should "keep the tag and the location of the overlay" in {
    inside(merged("{a: 1}", "!postgres {a: 2}")) { case map: Node.IMap[?] =>
      map.tag.map(_.name) shouldBe Some("postgres")
      map.location.description shouldBe s"$Label: 1:1"
    }
    merged("{a: 1}", "{a: 2}").tag shouldBe None
  }

  it should "merge a pair of mappings that aliases share once, its result shared too" in {
    // each level refers to the one below twice: merged path by path, 2^20 copies of the bottom
    def chain(levels: Int): String =
      ("a0: &a0 {x: 1}" +: (1 to levels).map { i =>
        val below = "*a" + (i - 1).toString
        "a" + i.toString + ": &a" + i.toString + " {l: " + below + ", r: " + below + "}"
      }).mkString("\n")
    inside(merge(parse(chain(20)), parse(chain(20)))) { case root: org.snakeyaml.engine.v2.nodes.MappingNode =>
      def child(node: org.snakeyaml.engine.v2.nodes.Node, key: String) =
        node.asInstanceOf[org.snakeyaml.engine.v2.nodes.MappingNode].getValue.asScala
          .find(tuple => keyOf(tuple) == key).get.getValueNode
      val top = child(root, "a20")
      child(top, "l") should be theSameInstanceAs child(top, "r")
    }
  }

  "entriesOf" should "collapse the entries sharing a key onto the last one, where the first stood" in {
    entriesOf(yaml"{a: 1, b: 2, a: 3}").map { case (key, tuple) =>
      key -> tuple.getValueNode.asInstanceOf[ScalarNode].getValue
    } should contain theSameElementsInOrderAs List("a" -> "3", "b" -> "2")
  }
}
