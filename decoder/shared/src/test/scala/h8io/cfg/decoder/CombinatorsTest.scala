package h8io.cfg.decoder

import h8io.cfg.Node
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CombinatorsTest extends AnyFlatSpec with Matchers {
  import Tree.*

  private def message(result: Either[DecodingErrors, Any]): String = result.fold(_.message, _.toString)

  private val Hidden =
    "1 error\n  database.port is refused, at f:3:7; the reason is not shown, as it may quote a secret"

  "map" should "change the value read, pass errors on, and catch nothing" in {
    val decoder = Decoder[Option[Int]].map(_.fold(0)(_ + 1))
    decoder(plain(Port, "1")) shouldBe Right(2)
    decoder(Node.INone(Port, At("f:1:1"))) shouldBe Right(0)
    decoder(plain(Port, "x")) shouldBe Decoder[Int].apply(plain(Port, "x"))
    an[IllegalStateException] should be thrownBy
      Decoder[Int].map[Int](_ => throw new IllegalStateException)(plain(Port, "1"))
  }

  "emap" should "give the error in the program's words, but for a secret" in {
    val port = Decoder[Int].emap(n => if (n > 0) Right(n) else Left(n.toString + " is no port"))
    port(plain(Port, "1")) shouldBe Right(1)
    message(port(plain(Port, "0"))) shouldBe "1 error\n  database.port: 0 is no port, at f:3:7"
    message(port(secret(Port, "0"))) shouldBe Hidden
    port(plain(Port, "x")) shouldBe Decoder[Int].apply(plain(Port, "x"))
  }

  "attempt" should "make an error of an exception, by its message or, with none, its name" in {
    val decoder =
      Decoder[String].attempt {
        case "" => throw new IllegalStateException
        case "x" => throw new IllegalArgumentException("x is refused")
        case text => text.length
      }
    decoder(plain(Port, "abc")) shouldBe Right(3)
    message(decoder(plain(Port, "x"))) shouldBe "1 error\n  database.port: x is refused, at f:3:7"
    message(decoder(plain(Port, ""))) shouldBe "1 error\n  database.port: java.lang.IllegalStateException, at f:3:7"
    message(decoder(secret(Port, "x"))) shouldBe Hidden
  }

  "orElse" should "read by the second where the first fails" in {
    val decoder = Decoder[Int].map(_.toString).orElse(Decoder[Boolean].map(_.toString))
    decoder(plain(Port, "007")) shouldBe Right("7")
    decoder(plain(Port, "true")) shouldBe Right("true")
    message(decoder(plain(Port, "x"))) shouldBe
      "2 errors\n  database.port is not an Int (a whole number from -2147483648 to 2147483647), at f:3:7\n" +
      "  database.port is not a Boolean (true or false), at f:3:7"
  }

  it should "give an error of both once" in {
    message(Decoder[Int].map(_.toString).orElse(Decoder[String])(Node.INone(Port, At("f:1:1")))) shouldBe
      "1 error\n  database.port is missing from the map at f:1:1"
  }
}
