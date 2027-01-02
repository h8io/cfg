package h8io.cfg.decoder

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SemiautoTest extends AnyFlatSpec with Matchers {
  import SemiautoTest.*
  import Tree.*
  import semiauto.deriveDecoder

  private def map(entries: (String, String)*): MapNode[Id.Root] =
    MapNode(Id.Root, At("f:1:1"), entries.toList.map { case (key, text) => plain(Id.Key(key, Id.Root), text) })

  private def message(result: Either[DecodingErrors, Any]): String = result.fold(_.message, _.toString)

  "A derived decoder" should "read the fields of a case class by their names, with its default values" in {
    Decoder.decode[Database](map("host" -> "h", "port" -> "1", "user" -> "u")) shouldBe
      Right(Database("h", 1, Some("u")))
    Decoder.decode[Database](map("host" -> "h")) shouldBe Right(Database("h", 5432, None))
  }

  it should "do what the one made by hand does" in {
    val byHand =
      Decoder.of(
        Decoder.field[String]("host"),
        Decoder.field[Int]("port").or(5432),
        Decoder.field[Option[String]]("user"))(Database(_, _, _))
    val nodes =
      List(map(), map("port" -> "x"), map("host" -> "h", "prot" -> "1"), plain(Id.Root, "x"),
        Node.INone(Id.Key("database", Id.Root), At("f")))
    for (node <- nodes) {
      Database.decoder(node) shouldBe byHand(node)
      message(Database.decoder.strict(node)) shouldBe message(byHand.strict(node))
    }
  }

  it should "be strict where it is asked to" in {
    message(Database.decoder.strict(map("host" -> "h", "prot" -> "1"))) shouldBe
      "1 error\n  prot is not a known key, at f:3:7; the map takes host, port, user"
    message(deriveDecoder[Empty].strict(map("x" -> "1"))) shouldBe
      "1 error\n  x is not a known key, at f:3:7; the map takes none"
  }

  it should "evaluate a default value each time it is needed" in {
    Counted.times = 0
    val decoder = deriveDecoder[Counted]
    decoder(map("n" -> "7")) shouldBe Right(Counted(7))
    Counted.times shouldBe 0
    decoder(map()) shouldBe Right(Counted(1))
    decoder(map()) shouldBe Right(Counted(2))
  }

  it should "read a type that contains itself" in {
    val children = Id.Key("children", Id.Root)
    val below = new SeqNode(children, At("f"), 2)(id => MapNode(id, At("f"), List(plain(Id.Key("name", id), "b"))))
    Decoder.decode[Branch](MapNode(Id.Root, At("f"), List(plain(Id.Key("name", Id.Root), "a"), below))) shouldBe
      Right(Branch("a", List(Branch("b"), Branch("b"))))
  }

  it should "read a class of any type, its default values too" in {
    val decoder = deriveDecoder[Box[Int]]
    decoder(map("value" -> "1")) shouldBe Right(Box(1, Nil))
    implicit def boxDecoder[A: Decoder]: Decoder[Box[A]] = deriveDecoder[Box[A]]
    Decoder.decode[Box[String]](map("value" -> "x")) shouldBe Right(Box("x", Nil))
  }

  it should "read a class named by an alias, and a tuple" in {
    type Alias = Database
    deriveDecoder[Alias].apply(map("host" -> "h")) shouldBe Right(Database("h", 5432, None))
    deriveDecoder[(Int, String)].apply(map("_1" -> "1", "_2" -> "x")) shouldBe Right((1, "x"))
  }

  it should "read a class with no fields, from any map" in {
    deriveDecoder[Empty].apply(map("x" -> "1")) shouldBe Right(Empty())
    message(deriveDecoder[Empty].apply(plain(Id.Root, "x"))) shouldBe "1 error\n  the root is not a map, at f:3:7"
  }

  it should "read a class of more fields than a function takes" in {
    val numbers = (1 to 30).toList
    val large = deriveDecoder[Large].apply(map(numbers.map(i => "f" + i.toString -> i.toString)*))
    large.map(_.productIterator.toList) shouldBe Right(numbers)
    message(deriveDecoder[Large].apply(map())) should startWith("30 errors\n  f1 is missing from the map at f:1:1\n")
  }

  it should "take the names as written, whatever characters are in them" in {
    deriveDecoder[Names].apply(map("max-size" -> "1", "type" -> "x")) shouldBe Right(Names(1, "x"))
  }

  it should "read a repeated parameter as a sequence" in {
    val names = Id.Key("names", Id.Root)
    val seq = new SeqNode(names, At("f"), 2)(id => plain(id, id.index.toString))
    deriveDecoder[Repeated].apply(MapNode(Id.Root, At("f"), List(seq))) shouldBe Right(Repeated("0", "1"))
  }

  it should "reach the default values of a class inside another, through its instance" in {
    val outer = new Outer(7)
    val decoder = deriveDecoder[outer.Inner]
    decoder(map()) shouldBe Right(outer.Inner(7))
    val generic = deriveDecoder[outer.Of[Int]]
    generic(map("a" -> "1")) shouldBe Right(outer.Of(1, 7))
  }

  it should "read a class defined in a method" in {
    final case class Local(a: Int)
    deriveDecoder[Local].apply(map("a" -> "1")) shouldBe Right(Local(1))
  }

  it should "not compile for what is no case class of one list of parameters" in {
    "deriveDecoder[Database]" should compile
    "deriveDecoder[Sealed]" shouldNot compile
    "deriveDecoder[Plain]" shouldNot compile
    "deriveDecoder[Single.type]" shouldNot compile
    "deriveDecoder[Abstract]" shouldNot compile
    "deriveDecoder[Lists]" shouldNot compile
    "def any[A] = deriveDecoder[A]" shouldNot compile
  }

  it should "ask for the decoder of a field's own type, a literal one not taken for the type it widens to" in {
    implicit val one: Decoder[1] = Decoder[Int].emap(n => if (n == 1) Right(1: 1) else Left("is not 1"))
    val decoder = deriveDecoder[Version]
    decoder(map("version" -> "1")) shouldBe Right(Version(1))
    message(decoder(map("version" -> "2"))) should include("is not 1")
  }

  it should "not compile where a field of a literal type has a decoder of the type it widens to alone" in {
    "deriveDecoder[Version]" shouldNot compile
  }

  it should "not compile where a field has no decoder, nothing being derived for it unasked" in {
    "deriveDecoder[Holder]" shouldNot compile
    "implicit val plain: Decoder[Plain] = Decoder[Int].map(new Plain(_)); deriveDecoder[Holder]" should compile
  }
}

object SemiautoTest {
  import semiauto.deriveDecoder

  final case class Database(host: String, port: Int = 5432, user: Option[String])

  object Database {
    implicit val decoder: ObjectDecoder[Database] = deriveDecoder[Database]
  }

  final case class Branch(name: String, children: List[Branch] = Nil)

  object Branch {
    implicit val decoder: Decoder[Branch] = deriveDecoder[Branch].strict
  }

  final case class Counted(n: Int = Counted.next())

  object Counted {
    var times: Int = 0

    def next(): Int = {
      times += 1
      times
    }
  }

  final case class Box[A](value: A, more: List[A] = Nil)

  final case class Empty()

  final case class Version(version: 1)

  final case class Names(`max-size`: Int, `type`: String)

  final case class Repeated(names: String*)

  final class Outer(n: Int) {
    case class Inner(a: Int = n)
    case class Of[A](a: A, b: Int = n)
  }

  sealed trait Sealed
  final class Plain(val a: Int)
  case object Single extends Sealed
  abstract case class Abstract(a: Int)
  final case class Lists(a: Int)(val b: Int)
  final case class Holder(a: Int, plain: Plain)

  final case class Large(
      f1: Int,
      f2: Int,
      f3: Int,
      f4: Int,
      f5: Int,
      f6: Int,
      f7: Int,
      f8: Int,
      f9: Int,
      f10: Int,
      f11: Int,
      f12: Int,
      f13: Int,
      f14: Int,
      f15: Int,
      f16: Int,
      f17: Int,
      f18: Int,
      f19: Int,
      f20: Int,
      f21: Int,
      f22: Int,
      f23: Int,
      f24: Int,
      f25: Int,
      f26: Int,
      f27: Int,
      f28: Int,
      f29: Int,
      f30: Int)
}
