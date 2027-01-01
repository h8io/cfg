package h8io.cfg.decoder

import h8io.cfg.Id
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the two versions of Scala do apart. */
class LocalClassTest extends AnyFlatSpec with Matchers {
  import Tree.*
  import semiauto.deriveDecoder

  "A derived decoder" should "read a class defined in a method with its default values" in {
    final case class Local(a: Int = 1)
    deriveDecoder[Local].apply(MapNode(Id.Root, At("f"), Nil)) shouldBe Right(Local(1))
  }
}
