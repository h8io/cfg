package h8io.cfg.impl.yaml

import h8io.cfg.impl.yaml.context.*
import h8io.cfg.impl.yaml.Nodes.{emptyMapping, mergeMappings}
import h8io.cfg.{Id, Node}
import org.scalatest.Inside
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MapImplTest extends AnyFlatSpec with Matchers with Inside {
  "apply" should "return a Node.Scalar object" in
    inside(MapImpl(Id.Root, yaml"scalar: 42")("scalar")) {
      case Node.Scalar(Id.Key("scalar", Id.Root), None, "42", location) =>
        location.description shouldBe s"$Label: 1:9"
    }

  it should "return a Node.Null object" in {
    MapImpl(Id.Root, yaml"scalar: ~")("scalar") should matchPattern {
      case Node.Null(Id.Key("scalar", Id.Root), None, _) =>
    }
  }

  it should "return a Node.None object" in {
    val map = MapImpl(Id.Root, yaml"scalar: 13")
    map("unexistent") shouldBe Node.None(Id.Key("unexistent", Id.Root), map.location)
  }

  it should "return a Node.Seq object" in
    inside(MapImpl(Id.Root, yaml"seq: [a, ~, b]")("seq")) { case seq: Node.ISeq[?] =>
      val id = seq.id
      seq.iterator.map {
        inside(_) {
          case Node.Scalar(Id.Index(_, `id`), None, scalar, _) => Some(scalar)
          case Node.Null(Id.Index(_, `id`), None, _) => None
        }
      }.toList should contain theSameElementsInOrderAs List(Some("a"), None, Some("b"))
    }

  it should "return a Node.Map object" in
    inside(MapImpl(Id.Root, yaml"map: {a: ~, b: c}")("map")) { case map: Node.IMap[?] =>
      map.iterator.map {
        inside(_) {
          case Node.Scalar(Id.Key(key, Id.Key("map", Id.Root)), None, scalar, _) => key -> Some(scalar)
          case Node.Null(Id.Key(key, Id.Key("map", Id.Root)), None, _) => key -> None
        }
      }.toList should contain theSameElementsInOrderAs List("a" -> None, "b" -> Some("c"))
    }

  it should "return the last of the entries sharing a key" in {
    MapImpl(Id.Root,
      yaml"""
dup: 1
other: x
dup: 2
""")("dup") should matchPattern { case Node.Scalar(Id.Key("dup", Id.Root), None, "2", _) => }
  }

  "tags" should "be empty when the source carries no tag" in {
    MapImpl(Id.Root, yaml"a: 1").tag shouldBe None
  }

  it should "hold the tag written in the source" in {
    MapImpl(Id.Root, yaml"!postgres {a: 1}").tag.map(_.name) shouldBe Some("postgres")
  }

  "iterator" should "return a correct sequence of nodes" in {
    MapImpl(Id.Root,
      yaml"""
a: ~
b: c
"null": "null"
""").iterator.map {
      inside(_) {
        case Node.Scalar(Id.Key(key, Id.Root), None, scalar, _) => key -> Some(scalar)
        case Node.Null(Id.Key(key, Id.Root), None, _) => key -> None
      }
    }.toList should contain theSameElementsInOrderAs List("a" -> None, "b" -> Some("c"), "null" -> Some("null"))
  }

  it should "collapse the entries sharing a key onto the last one, where the first stood" in {
    MapImpl(Id.Root,
      yaml"""
dup: 1
other: x
dup: 2
""").iterator.map {
      inside(_) { case Node.Scalar(Id.Key(key, Id.Root), None, scalar, _) => key -> scalar }
    }.toList should contain theSameElementsInOrderAs List("dup" -> "2", "other" -> "x")
  }

  "size" should "count the keys rather than the entries" in {
    MapImpl(Id.Root, yaml"{a: 1, b: 2, c: 3}").size shouldBe 3
    MapImpl(Id.Root, yaml"{a: 1, a: 2, a: 3}").size shouldBe 1
    MapImpl(Id.Root, emptyMapping) shouldBe empty
  }

  "location" should "be the position of the mapping in the source" in {
    MapImpl(Id.Root,
      yaml"""
a: 1
""").location.description shouldBe s"$Label: 2:1"
  }

  "operator -" should "return a map without a specified key" in {
    val map = MapImpl(Id.Key("", Id.Root), yaml"{scalar: 1, seq: [c, d], map: {x: 12}}")
    inside(map - "scalar") { case result: MapImpl[?] =>
      result.location shouldBe map.location
      result.iterator.toList should contain theSameElementsInOrderAs List(map("seq"), map("map"))
    }
    inside(map - "map") { case result: MapImpl[?] =>
      result.iterator.toList should contain theSameElementsInOrderAs List(map("scalar"), map("seq"))
    }
  }

  it should "keep the tag of the source mapping" in {
    (MapImpl(Id.Root, yaml"!postgres {a: 1, b: 2}") - "a").tag.map(_.name) shouldBe Some("postgres")
    (MapImpl(Id.Root, yaml"{a: 1, b: 2}") - "a").tag shouldBe None
  }

  it should "return the existent node if key does not exist" in {
    val map = MapImpl(Id.Root, yaml"scalar: 1")
    map - "unexistent" should be theSameInstanceAs map
  }

  "toString" should "render the mapping back to YAML" in {
    MapImpl(Id.Root, yaml"{a: 1, b: [c, d]}").toString shouldBe "{a: 1, b: [c, d]}\n"
  }

  it should "render every tag written in the source, and no other, so that it reads back with the same tags" in {
    // the serializer would leave out a tag the resolver infers: `!!str` on `hello`, `!!seq` and `!!map` on any
    val text =
      "{a: !!str hello, b: !!int 1, c: !!seq [x], d: !!map {e: f}, g: !postgres h, i: 2, j: [k], l: &m {n: o}, " +
        "p: !!map &q {r: s}, t: *m, u: *q}"
    val tags = (node: Node.IMap[?]) => node.iterator.map(child => child.id.key -> child.tag.map(_.name)).toList
    val shown = MapImpl(Id.Root, yaml"$text").toString
    shown should include("&q")
    tags(MapImpl(Id.Root, yaml"$shown")) shouldBe tags(MapImpl(Id.Root, yaml"$text"))
    tags(MapImpl(Id.Root, yaml"$text")).collect { case (name, written) if written.nonEmpty => name } shouldBe
      List("a", "b", "c", "d", "g", "p", "u")
  }

  it should "render a tag no shorthand holds as it is, so that it reads back the same" in
    List(
      "!<!!special>" -> "!special",
      "!<!a!b>" -> "a!b",
      "!a%21b" -> "a!b",
      "!a%2Cb" -> "a,b",
      "!a%5Bb%5D" -> "a[b]",
      "!a%2521" -> "a%2521",
      "!<x!y>" -> "x!y",
      "!<tag:yaml.org,2002:a!b>" -> "tag:yaml.org,2002:a!b",
      "!<tag:yaml.org,2002:a,b>" -> "tag:yaml.org,2002:a,b"
    ).foreach { case (written, name) =>
      withClue(written) {
        List("x", "[x]", "{x: 1}").foreach { value =>
          val map = MapImpl(Id.Root, yaml"${"a: " + written + " " + value}")
          map("a").asInstanceOf[Node.ISome[Id.Key]].tag.map(_.name) shouldBe Some(name)
          val shown = MapImpl(Id.Root, yaml"${map.toString}")
          shown("a").asInstanceOf[Node.ISome[Id.Key]].tag.map(_.name) shouldBe Some(name)
        }
      }
    }

  it should "render a scalar the core schema resolves with no tag" in {
    val shown = MapImpl(Id.Root, yaml"{a: Null, b: 0x10, c: TRUE, d: ~, e: 'Null', f: 1e3}").toString
    shown shouldBe "{a: Null, b: 0x10, c: TRUE, d: ~, e: 'Null', f: 1e3}\n"
    MapImpl(Id.Root, yaml"$shown").iterator.map(_.tag).toSet shouldBe Set(None)
  }

  it should "render the entries sharing a key only once" in {
    MapImpl(Id.Root, yaml"{a: 1, a: 2}").toString shouldBe "{a: 2}\n"
  }

  it should "give each anchor a name of its own, so that two files that share one read back as overlaid" in {
    // both files anchor a node as `x`: written as both had it, the alias after the second would refer to it
    val overlaid = MapImpl(Id.Root, mergeMappings(yaml"{a: &x first, b: 0, c: *x}", yaml"{b: &x second}"))
    val values = (node: Node.IMap[?]) =>
      node.iterator.flatMap(child =>
        child match { case Node.IScalar(_, _, text, _) => List(child.id.key -> text); case _ => Nil }).toList
    values(overlaid) shouldBe List("a" -> "first", "b" -> "second", "c" -> "first")
    val shown = overlaid.toString
    values(MapImpl(Id.Root, yaml"$shown")) shouldBe values(overlaid)
    // a name taken keeps its node, and a fresh name is never one the source used
    shown should include("&x first")
    MapImpl(Id.Root, mergeMappings(yaml"{a: &id001 p, b: 0, c: *id001, d: &z q, e: *z}", yaml"{b: &z r, f: *z}"))
      .toString shouldBe "{a: &id001 p, b: &z r, c: *id001, d: &id002 q, e: *id002, f: *z}\n"
  }
}
