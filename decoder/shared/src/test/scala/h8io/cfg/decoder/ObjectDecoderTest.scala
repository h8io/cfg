package h8io.cfg.decoder

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

class ObjectDecoderTest extends AnyFlatSpec with Matchers {
  import Decoder.field
  import ObjectDecoderTest.*
  import Tree.*

  private val Base = Id.Key("database", Id.Root)

  private def map(entries: (String, String)*): MapNode[Id.Key] =
    MapNode(Base, At("f:1:1"), entries.toList.map { case (key, text) => plain(Id.Key(key, Base), text) })

  private def message(result: Either[DecodingErrors, Any]): String = result.fold(_.message, _.toString)

  private val Int = "an Int (a whole number from -2147483648 to 2147483647)"

  "An object" should "be made of its fields, a missing one by its default or its decoder" in {
    Decoder.decode[Database](map("host" -> "h", "port" -> "1", "user" -> "u")) shouldBe Right(
      Database("h", 1, Some("u")))
    Decoder.decode[Database](map("host" -> "h")) shouldBe Right(Database("h", 5432, None))
  }

  it should "give the errors of all its fields, in their order" in {
    message(Decoder.decode[Database](map("port" -> "abc"))) shouldBe
      "2 errors\n  database.host is missing from the map at f:1:1\n  database.port is not " + Int + ", at f:3:7"
    message(Decoder.decode[Database](map("host" -> "h", "port" -> "abc"))) shouldBe
      "1 error\n  database.port is not " + Int + ", at f:3:7"
    message(Decoder.decode[Database](map("port" -> "1"))) shouldBe
      "1 error\n  database.host is missing from the map at f:1:1"
  }

  it should "be one error where it is missing, and where it is no map" in {
    message(Decoder.decode[Database](Node.INone(Base, At("f:1:1")))) shouldBe
      "1 error\n  database is missing from the map at f:1:1"
    message(Decoder.decode[Database](plain(Base, "x"))) shouldBe "1 error\n  database is not a map, at f:3:7"
  }

  it should "ignore a key it does not know" in {
    Decoder.decode[Database](map("host" -> "h", "prot" -> "1")) shouldBe Right(Database("h", 5432, None))
  }

  "strict" should "refuse every key that is none of the fields, after their errors" in {
    val strict = Database.decoder.strict
    strict(map("host" -> "h")) shouldBe Right(Database("h", 5432, None))
    message(strict(map("host" -> "h", "prot" -> "1", "a b" -> "2"))) shouldBe
      "2 errors\n  database.prot is not a known key, at f:3:7; the map takes host, port, user\n" +
      "  database.`a b` is not a known key, at f:3:7; the map takes host, port, user"
    message(strict(map("prot" -> "1"))) shouldBe
      "2 errors\n  database.host is missing from the map at f:1:1\n" +
      "  database.prot is not a known key, at f:3:7; the map takes host, port, user"
  }

  it should "hold for its own map alone" in {
    val outer = Decoder.of(field[Database]("database"))(identity).strict
    outer(MapNode(Id.Root, At("f:1:1"), List(map("host" -> "h", "prot" -> "1")))) shouldBe
      Right(Database("h", 5432, None))
  }

  "A default" should "stand for a missing key alone, and be evaluated each time it is needed" in {
    var times = 0
    val decoder = Decoder.of(field[Int]("port").or { times += 1; times })(identity)
    decoder(map("port" -> "7")) shouldBe Right(7)
    times shouldBe 0
    decoder(map()) shouldBe Right(1)
    decoder(map()) shouldBe Right(2)
    val nul = MapNode(Base, At("f:1:1"), List(Node.INull(Id.Key("port", Base), None, At("f:3:7"))))
    message(decoder(nul)) shouldBe "1 error\n  database.port is null, not " + Int + ", at f:3:7"
  }

  it should "tell a missing key from a null where the field is an Option" in {
    val decoder = Decoder.of(field[Option[FiniteDuration]]("t").or(Some(30.seconds)))(identity)
    decoder(map()) shouldBe Right(Some(30.seconds))
    decoder(MapNode(Base, At("f"), List(Node.INull(Id.Key("t", Base), None, At("f"))))) shouldBe Right(None)
    decoder(map("t" -> "5s")) shouldBe Right(Some(5.seconds))
  }

  "zip" should "join fields where there are more than of takes" in {
    val ends = field[String]("host").zip(field[Int]("port"))
    ends.keys shouldBe List("host", "port")
    Decoder.of(ends, field[String]("user")) { case ((host, port), user) => (host, port, user) }.strict(
      map("host" -> "h", "port" -> "1", "user" -> "u")) shouldBe Right(("h", 1, "u"))
  }

  "A type that contains itself" should "be read" in {
    def tree(id: Id, name: String, children: Id.Key => List[Node.ISome[Id.Index]]): Node.ISome[Id] = {
      val below = Id.Key("children", id)
      val nodes = children(below)
      MapNode(
        id,
        At("f"),
        List(plain(Id.Key("name", id), name), new SeqNode(below, At("f"), nodes.size)(i => nodes(i.index))))
    }
    def leaf(name: String)(parent: Id.Key): List[Node.ISome[Id.Index]] = {
      val id = Id.Index(0, parent)
      List(MapNode(id, At("f"), List(plain(Id.Key("name", id), name))))
    }
    Decoder.decode[Branch](tree(Id.Root, "a", leaf("b"))) shouldBe Right(Branch("a", List(Branch("b", Nil))))
  }

  "A class of a sealed trait" should "be chosen by a decoder of the program's own, strict without the key read" in {
    val circle: Decoder[Shape] = Decoder.of(field[Double]("radius"))(Circle(_)).strict.map(identity)
    val square: Decoder[Shape] = Decoder.of(field[Double]("side"))(Square(_)).strict.map(identity)
    val kind = Decoder[String].emap {
      case "circle" => Right(circle)
      case "square" => Right(square)
      case other => Left(other + " is no shape")
    }
    val shape: Decoder[Shape] = {
      case map: Node.IMap[?] => kind(map("type")).flatMap(_(map - "type"))
      case other => Decoder.refuse(other, "a map")
    }
    shape(map("type" -> "circle", "radius" -> "1")) shouldBe Right(Circle(1))
    shape(map("type" -> "square", "side" -> "2")) shouldBe Right(Square(2))
    message(shape(map("type" -> "line"))) shouldBe "1 error\n  database.type: line is no shape, at f:3:7"
  }
}

object ObjectDecoderTest {
  import Decoder.field

  final case class Database(host: String, port: Int, user: Option[String])

  object Database {
    implicit val decoder: ObjectDecoder[Database] =
      Decoder.of(field[String]("host"), field[Int]("port").or(5432), field[Option[String]]("user"))(
        Database(_, _, _))
  }

  final case class Branch(name: String, children: List[Branch])

  object Branch {
    implicit lazy val decoder: Decoder[Branch] =
      Decoder.of(field[String]("name"), field[List[Branch]]("children").or(Nil))(Branch(_, _))
  }

  sealed trait Shape
  final case class Circle(radius: Double) extends Shape
  final case class Square(side: Double) extends Shape
}
