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

  "DecodingErrors" should "report every error on a line of its own" in {
    val one = Unexpected(plain(Port, "abc"), "an Int")
    val two = Missing(Node.INone(Id.Key("host", Id.Root), At("f:1:1")))
    DecodingErrors(::(one, Nil)).message shouldBe "1 error\n  database.port is not an Int, at f:3:7"
    val both = DecodingErrors(::(one, List(two)))
    both.message shouldBe
      "2 errors\n  database.port is not an Int, at f:3:7\n  host is missing from the map at f:1:1"
    both.toString shouldBe both.message
  }
}
