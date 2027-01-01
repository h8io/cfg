package h8io.cfg.decoder

import h8io.cfg.{CfgError, Id, Node}
import org.scalatest.Inside
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DecoderTest extends AnyFlatSpec with Matchers with Inside {
  import Tree.*

  private implicit val text: Decoder[String] = {
    case Node.Scalar(_, _, value, _) => Right(value)
    case other => Decoder.refuse(other, "a string")
  }

  private def errorOf(result: Either[DecodingErrors, Any]): DecodingError =
    inside(result) { case Left(DecodingErrors(::(error, Nil))) => error }

  "decode" should "read a node by the decoder in scope" in {
    Decoder.decode[String](plain(Port, "5432")) shouldBe Right("5432")
    Decoder.decode[String](secret(Port, "hunter2")) shouldBe Right("hunter2")
  }

  it should "follow a load that gives an Either" in {
    val loaded: Either[CfgError, Node] = Right(plain(Port, "5432"))
    val decoded: Either[CfgError, String] = loaded.flatMap(Decoder.decode[String](_))
    decoded shouldBe Right("5432")
  }

  "A decoder" should "be given a node that is missing" in {
    val optional: Decoder[Option[String]] = {
      case _: Node.INone[?] => Right(None)
      case some => text(some).map(Some(_))
    }
    optional(Node.INone(Port, At("f:1:1"))) shouldBe Right(None)
    optional(plain(Port, "x")) shouldBe Right(Some("x"))
  }

  "refuse" should "tell a node that is missing from one that is not taken" in {
    val none = Node.INone(Port, At("f:1:1"))
    errorOf(text(none)) shouldBe Missing(none)
    val nul = Node.INull(Port, None, At("f:3:7"))
    errorOf(text(nul)) shouldBe Unexpected(nul, "a string")
  }

  it should "show no secret" in {
    val error = errorOf(Decoder.refuse(secret(Port, "hunter2"), "an Int"))
    error.message shouldBe "database.port is not an Int, at f:3:7"
    error.node.toString should not include "hunter2"
  }

  "fail" should "keep the reason for a node with no secret in it" in {
    val none = Node.INone(Port, At("f:1:1"))
    errorOf(Decoder.fail(none, "give one")) shouldBe Failed(none, "give one")
    val nested = new SeqNode(Port, At("f"), 3)(new SeqNode(_, At("f"), 2)(plain(_, "x")))
    errorOf(Decoder.fail(nested, "x")) shouldBe Failed(nested, "x")
  }

  it should "drop the reason for a secret, and for what holds one at any depth" in {
    val scalar = secret(Port, "hunter2")
    errorOf(Decoder.fail(scalar, "hunter2 is short")) shouldBe FailedOnSecret(scalar)
    val map =
      MapNode(
        Id.Root,
        At("f:1:1"),
        List(plain(Id.Key("host", Id.Root), "h"), MapNode(Id.Key("database", Id.Root), At("f:2:1"), List(scalar))))
    errorOf(Decoder.fail(map, "hunter2 is short")) shouldBe FailedOnSecret(map)
  }

  it should "drop the reason where there are too many nodes to search" in {
    def elements(n: Int) = new SeqNode(Port, At("f"), n)(plain(_, "x"))
    val most = elements(Decoder.SearchLimit - 1)
    errorOf(Decoder.fail(most, "x")) shouldBe Failed(most, "x")
    val more = elements(Decoder.SearchLimit)
    errorOf(Decoder.fail(more, "x")) shouldBe FailedOnSecret(more)
  }

  it should "end soon, and take no stack, on a tree that grows without end" in {
    def endless(id: Id.Index): SeqNode[Id.Index] = new SeqNode(id, At("f"), 2)(endless)
    val node = endless(Id.Index(0, Id.Root))
    errorOf(Decoder.fail(node, "x")) should matchPattern { case FailedOnSecret(`node`) => }
  }
}
