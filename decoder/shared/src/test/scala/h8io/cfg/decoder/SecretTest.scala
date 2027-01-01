package h8io.cfg.decoder

import h8io.cfg.{Id, Node, Tag}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SecretTest extends AnyFlatSpec with Matchers {
  import Tree.*

  private val Hidden =
    "1 error\n  database.port is refused, at f:3:7; the reason is not shown, as it may quote a secret"

  private val quoting: Decoder[String] = Decoder[String].emap(text => Left(text + " is refused"))

  /** The node a decoder inside a `Secret` is given for `node`. */
  private def seen(node: Node): Node = {
    implicit val itself: Decoder[Node] = Right(_)
    Decoder.decode[Secret[Node]](node).fold(errors => fail(errors.message), _.value)
  }

  "A Secret" should "print as nothing of its value, and give it" in {
    val secret = Secret("hunter2")
    secret.value shouldBe "hunter2"
    secret.toString shouldBe "***"
    (secret: Any) should not be a[Product]
  }

  it should "equal one of an equal value" in {
    Secret("a") shouldBe Secret("a")
    Secret("a").hashCode shouldBe Secret("a").hashCode
    Secret("a") should not be Secret("b")
    Secret("a") should not be "a"
  }

  it should "be read from a value marked secret and from any other" in {
    Decoder.decode[Secret[String]](secret(Port, "hunter2")) shouldBe Right(Secret("hunter2"))
    Decoder.decode[Secret[String]](plain(Port, "hunter2")) shouldBe Right(Secret("hunter2"))
    Decoder.decode[Secret[Option[Int]]](Node.INone(Port, At("f:1:1"))) shouldBe Right(Secret(None))
    Decoder.decode[Option[Secret[Int]]](Node.INull(Port, None, At("f:3:7"))) shouldBe Right(None)
  }

  "Its errors" should "quote nothing, whether the source marked the value or not" in {
    implicit val decoder: Decoder[String] = quoting
    for (node <- List(plain(Port, "hunter2"), secret(Port, "hunter2"))) {
      val result = Decoder.decode[Secret[String]](node)
      result.fold(_.message, _.toString) shouldBe Hidden
      result.fold(_.errors.head.node.toString, _.toString) should not include "hunter2"
    }
  }

  it should "quote nothing of what is inside a map or a sequence" in {
    implicit val decoder: Decoder[String] =
      Decoder[List[Map[String, Int]]].emap(value => Left(value.toString))
    val node =
      new SeqNode(Port, At("f:3:7"), 1)(id => MapNode(id, At("f"), List(plain(Id.Key("x", id), "42"))))
    Decoder.decode[Secret[String]](node).fold(_.message, _.toString) shouldBe Hidden
  }

  "The node it is read from" should "be the one in the source, but for its scalars" in {
    val x = Id.Key("x", Port)
    val map = MapNode(Port, At("f:2:2"), List(plain(x, "hunter2"), Node.INull(Id.Key("n", Port), None, At("f"))))
    seen(map) match {
      case marked: Node.IMap[?] =>
        (marked.id, marked.tag, marked.location, marked.size) shouldBe ((Port, None, At("f:2:2"), 2))
        marked("x") shouldBe Node.IScalar.Secret(x, None, "hunter2", At("f:3:7"))
        marked("n") shouldBe map("n")
        marked("y") shouldBe map("y")
        marked.toList.map(_.id.key) shouldBe List("x", "n")
        (marked - "n").toList shouldBe List(marked("x"))
        marked.toString should not include "hunter2"
      case other => fail(other.toString)
    }
    seen(new SeqNode(Port, At("f:2:2"), 2)(plain(_, "hunter2"))) match {
      case marked: Node.ISeq[?] =>
        (marked.id, marked.tag, marked.location, marked.size) shouldBe ((Port, None: Option[Tag], At("f:2:2"), 2))
        marked(0) shouldBe Node.IScalar.Secret(Id.Index(0, Port), None, "hunter2", At("f:3:7"))
        marked(2) shouldBe Node.INone(Id.Index(2, Port), At("f:2:2"))
        marked.toList shouldBe List(marked(0), marked(1))
        marked.toString should not include "hunter2"
      case other => fail(other.toString)
    }
  }
}
