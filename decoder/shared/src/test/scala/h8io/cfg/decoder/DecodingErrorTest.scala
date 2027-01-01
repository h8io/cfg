package h8io.cfg.decoder

import h8io.cfg.{Id, Node, NodeError}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DecodingErrorTest extends AnyFlatSpec with Matchers {
  import Tree.*

  "Missing" should "say what container the node is missing from, and where that is" in {
    Missing(Node.INone(Port, At("f:1:1"))).message shouldBe "database.port is missing from the map at f:1:1"
    Missing(Node.INone(Id.Index(2, Id.Key("hosts", Id.Root)), At("f:1:8"))).message shouldBe
      "hosts[2] is missing from the sequence at f:1:8"
  }

  "Unexpected" should "say what was found where it is of another kind" in {
    val at = At("f:3:7")
    Unexpected(plain(Port, "abc"), "an Int").message shouldBe "database.port is not an Int, at f:3:7"
    Unexpected(Node.INull(Port, None, at), "an Int").message shouldBe "database.port is null, not an Int, at f:3:7"
    Unexpected(MapNode(Port, at, Nil), "an Int").message shouldBe "database.port is a map, not an Int, at f:3:7"
    Unexpected(new SeqNode(Port, at, 0)(plain(_, "")), "an Int").message shouldBe
      "database.port is a sequence, not an Int, at f:3:7"
  }

  it should "name the root, whose path is empty" in {
    Unexpected(MapNode(Id.Root, At("f:1:1"), Nil), "a string").message shouldBe
      "the root is a map, not a string, at f:1:1"
  }

  "Failed" should "give the reason" in {
    Failed(plain(Port, "0"), "0 is no port").message shouldBe "database.port: 0 is no port, at f:3:7"
  }

  "FailedOnSecret" should "say that the reason is hidden" in {
    FailedOnSecret(secret(Port, "hunter2")).message shouldBe
      "database.port is refused, at f:3:7; the reason is not shown, as it may quote a secret"
  }

  "An error" should "be at the place of its node, and print as its message" in {
    val map = MapNode(Port, At("f:3:7"), Nil)
    val error: NodeError & DecodingError = Unexpected(map, "an Int")
    error.node should be theSameInstanceAs map
    error.location shouldBe At("f:3:7")
    error.toString shouldBe error.message
  }

  it should "give what is wrong apart from the path and the place" in {
    val at = At("f:3:7")
    def port(key: String*): UnknownKey = UnknownKey(plain(Port, "1"), key.toList)
    List(
      Missing(Node.INone(Port, at)) -> "missing from the map",
      Missing(Node.INone(Id.Index(2, Id.Root), at)) -> "missing from the sequence",
      Unexpected(plain(Port, "abc"), "an Int") -> "not an Int",
      Unexpected(Node.INull(Port, None, at), "an Int") -> "null, not an Int",
      Unexpected(MapNode(Port, at, Nil), "an Int") -> "a map, not an Int",
      Unexpected(new SeqNode(Port, at, 0)(plain(_, "")), "an Int") -> "a sequence, not an Int",
      port("host", "a b") -> "not a known key; the map takes host, `a b`",
      port() -> "not a known key; the map takes none",
      Failed(plain(Port, "0"), "0 is no port") -> "0 is no port",
      FailedOnSecret(secret(Port, "hunter2")) -> "refused; the reason is not shown, as it may quote a secret"
    ).foreach { case (error, reason) => (error: DecodingError).reason shouldBe reason }
  }

  "An error of a program's own" should "need a node and a reason" in {
    final case class Taken(node: Node) extends DecodingError { def reason: String = "taken by another service" }
    val error = Taken(plain(Port, "80"))
    error.message shouldBe "database.port: taken by another service, at f:3:7"
    error.toString shouldBe error.message
  }

  "DecodingErrors" should "be made of the errors given" in {
    val one = Unexpected(plain(Port, "abc"), "an Int")
    val two = Failed(plain(Port, "0"), "0 is no port")
    DecodingErrors(one).errors shouldBe List(one)
    DecodingErrors(one, two).errors shouldBe List(one, two)
  }

  it should "report every error on a line of its own" in {
    val one = Unexpected(plain(Port, "abc"), "an Int")
    val two = Missing(Node.INone(Id.Key("host", Id.Root), At("f:1:1")))
    DecodingErrors(one).message shouldBe "1 error\n  database.port is not an Int, at f:3:7"
    val both = DecodingErrors(one, two)
    both.message shouldBe
      "2 errors\n  database.port is not an Int, at f:3:7\n  host is missing from the map at f:1:1"
    both.toString shouldBe both.message
  }
}
