package h8io.cfg

import org.scalamock.scalatest.MockFactory
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class NodeTest extends AnyFlatSpec with Matchers with MockFactory {

  "None" should "be created successfully" in {
    val key = Id.Key("unexistent", Id.Root)
    val location = mock[Location]
    Node.None(key, location) shouldBe Node.INone(key, location)
  }

  it should "be correctly extracted" in {
    val key = Id.Key("unexistent", Id.Root)
    val location = mock[Location]
    Node.INone(key, location) should matchPattern { case Node.None(`key`, `location`) => }
  }

  it should "be the node of its own error" in {
    val none = Node.INone(Id.Key("unexistent", Id.Root), mock[Location])
    none.node should be theSameInstanceAs none
  }

  "Null" should "be created successfully" in {
    val key = Id.Index(42, Id.Root)
    val location = mock[Location]
    Node.Null(key, None, location) shouldBe Node.INull(key, None, location)
  }

  it should "be correctly extracted" in {
    val key = Id.Index(42, Id.Root)
    val location = mock[Location]
    Node.INull(key, None, location) should matchPattern { case Node.Null(`key`, _, `location`) => }
  }

  it should "be the node of its own error" in {
    val nul = Node.INull(Id.Index(42, Id.Root), None, mock[Location])
    nul.node should be theSameInstanceAs nul
  }

  "A plain scalar" should "be in the clear" in {
    val scalar = Node.IScalar.Plain(Id.Key("great-one", Id.Root), None, "Cthulhu", mock[Location])
    scalar.toString should include("Cthulhu")
  }

  it should "be deconstructed as any scalar" in {
    val key = Id.Key("great-one", Id.Root)
    val value = "Cthulhu"
    val location = mock[Location]
    Node.IScalar.Plain(key, None, value, location) should
      matchPattern { case Node.Scalar(`key`, None, `value`, `location`) => }
    Node.IScalar.Plain(key, None, value, location) should
      matchPattern { case Node.IScalar(`key`, None, `value`, `location`) => }
  }

  "A secret scalar" should "keep its value for the program, and show it to nothing that writes it out" in {
    val location = new Location { def description: String = "here" }
    val tag = Some(Tag("t", location))
    val scalar = Node.IScalar.Secret(Id.Key("password", Id.Root), tag, "p@ssW0rd", location)
    scalar.value shouldBe "p@ssW0rd"
    scalar.id shouldBe Id.Key("password", Id.Root)
    scalar.tag shouldBe tag
    scalar.location shouldBe location
    scalar.toString should not include "p@ssW0rd"
    scalar.toString shouldBe
      "IScalar.Secret(" + Id.Key("password", Id.Root).toString + "," + tag.toString + ",***," +
      location.toString + ")"
    (scalar: Any) should not be a[Product]
  }

  it should "be deconstructed as any scalar" in {
    val key = Id.Key("password", Id.Root)
    val location = mock[Location]
    Node.IScalar.Secret(key, None, "x", location) should matchPattern {
      case Node.Scalar(`key`, None, "x", `location`) =>
    }
    Node.IScalar.Secret(key, None, "x", location) should matchPattern {
      case Node.IScalar(`key`, None, "x", `location`) =>
    }
  }

  it should "equal a secret alike, and no other value" in {
    val location = mock[Location]
    val key = Id.Key("password", Id.Root)
    val secret = Node.IScalar.Secret(key, None, "x", location)
    secret shouldBe Node.IScalar.Secret(key, None, "x", location)
    secret.hashCode shouldBe Node.IScalar.Secret(key, None, "x", location).hashCode
    secret should not be Node.IScalar.Secret(Id.Key("other", Id.Root), None, "x", location)
    secret should not be Node.IScalar.Secret(key, Some(Tag("t", location)), "x", location)
    secret should not be Node.IScalar.Secret(key, None, "y", location)
    secret should not be Node.IScalar.Secret(key, None, "x", mock[Location])
    secret should not be Node.IScalar.Plain(key, None, "x", location)
    Node.IScalar.Plain(key, None, "x", location) should not be secret
  }

  "Map.isEmpty" should "return true if size is 0" in {
    val map = mock[Node.IMap[Id]]
    (() => map.size).expects().returning(0)
    map.isEmpty shouldBe true
  }

  it should "return false if size is not 0" in {
    val map = mock[Node.IMap[Id]]
    (() => map.size).expects().returning(42)
    map.isEmpty shouldBe false
  }

  "Map.knownSize" should "return the size of the map" in {
    val map = mock[Node.Map]
    (() => map.size).expects().returning(42)
    map.knownSize shouldBe 42
  }

  "Seq.isEmpty" should "return true if size is 0" in {
    val seq = mock[Node.ISeq[Id]]
    (() => seq.size).expects().returning(0)
    seq.isEmpty shouldBe true
  }

  it should "return false if size is not 0" in {
    val seq = mock[Node.ISeq[Id]]
    (() => seq.size).expects().returning(42)
    seq.isEmpty shouldBe false
  }

  "Seq.knownSize" should "return the size of the seq" in {
    val seq = mock[Node.Seq]
    (() => seq.size).expects().returning(42)
    seq.knownSize shouldBe 42
  }
}
