package h8io.cfg.decoder

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CollectionDecodersTest extends AnyFlatSpec with Matchers {
  import Tree.*

  private val Hosts = Id.Key("hosts", Id.Root)

  /** A sequence of scalars, a `null` where there is no text. */
  private def seq(texts: Option[String]*): Node =
    new SeqNode(Hosts, At("f:1:8"), texts.size)(id => element(id, texts(id.index)))

  private def map(entries: (String, Option[String])*): Node =
    MapNode(Hosts, At("f:1:8"), entries.toList.map { case (key, text) => element(Id.Key(key, Hosts), text) })

  private def element[I <: Id](id: I, text: Option[String]): Node.ISome[I] =
    text.fold[Node.ISome[I]](Node.INull(id, None, At("f:2:2")))(plain(id, _))

  private def message(result: Either[DecodingErrors, Any]): String = result.fold(_.message, _.toString)

  private val Int = "an Int (a whole number from -2147483648 to 2147483647)"

  "An Option" should "be None for what is missing and for a null, and never for what is wrong" in {
    Decoder.decode[Option[Int]](Node.INone(Port, At("f:1:1"))) shouldBe Right(None)
    Decoder.decode[Option[Int]](Node.INull(Port, None, At("f:3:7"))) shouldBe Right(None)
    Decoder.decode[Option[Int]](plain(Port, "5")) shouldBe Right(Some(5))
    message(Decoder.decode[Option[Int]](plain(Port, "abc"))) shouldBe
      "1 error\n  database.port is not " + Int + ", at f:3:7"
  }

  "A sequence" should "be read in order, as any of its types" in {
    val node = seq(Some("3"), Some("1"), Some("2"))
    Decoder.decode[Vector[Int]](node) shouldBe Right(Vector(3, 1, 2))
    Decoder.decode[List[Int]](node) shouldBe Right(List(3, 1, 2))
    Decoder.decode[Seq[Int]](node) shouldBe Right(Seq(3, 1, 2))
    Decoder.decode[List[Int]](seq()) shouldBe Right(Nil)
  }

  it should "give the errors of all its elements, in order" in {
    message(Decoder.decode[List[Int]](seq(Some("a"), Some("1"), None))) shouldBe
      "2 errors\n  hosts[0] is not " + Int + ", at f:3:7\n  hosts[2] is null, not " + Int + ", at f:2:2"
  }

  it should "hold a null only as an Option" in {
    Decoder.decode[List[Option[Int]]](seq(Some("1"), None)) shouldBe Right(List(Some(1), None))
  }

  it should "not be made of a single value, a map, a null or nothing" in {
    message(Decoder.decode[List[String]](plain(Hosts, "a"))) shouldBe "1 error\n  hosts is not a List, at f:3:7"
    message(Decoder.decode[Vector[String]](map())) shouldBe "1 error\n  hosts is a map, not a Vector, at f:1:8"
    message(Decoder.decode[Seq[String]](Node.INull(Hosts, None, At("f:1:8")))) shouldBe
      "1 error\n  hosts is null, not a Seq, at f:1:8"
    message(Decoder.decode[List[String]](Node.INone(Hosts, At("f:1:1")))) shouldBe
      "1 error\n  hosts is missing from the map at f:1:1"
  }

  "A Map" should "be read by its keys" in {
    Decoder.decode[Map[String, Int]](map("a" -> Some("1"), "b c" -> Some("2"))) shouldBe
      Right(Map("a" -> 1, "b c" -> 2))
    Decoder.decode[Map[String, Option[Int]]](map("a" -> None)) shouldBe Right(Map("a" -> None))
  }

  it should "give the errors of all its values, a null among them" in {
    message(Decoder.decode[Map[String, Int]](map("a" -> None, "b" -> Some("1"), "b c" -> Some("x")))) shouldBe
      "2 errors\n  hosts.a is null, not " + Int + ", at f:2:2\n  hosts.`b c` is not " + Int + ", at f:3:7"
  }

  it should "not be made of a sequence" in {
    message(Decoder.decode[Map[String, Int]](seq())) shouldBe "1 error\n  hosts is a sequence, not a Map, at f:1:8"
  }

  "Collections" should "nest" in {
    val node =
      new SeqNode(Hosts, At("f"), 2)(id => MapNode(id, At("f"), List(plain(Id.Key("x", id), id.index.toString))))
    Decoder.decode[List[Map[String, Int]]](node) shouldBe Right(List(Map("x" -> 0), Map("x" -> 1)))
  }
}
