package h8io.cfg.decoder

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What the two versions of Scala do apart. */
class LocalClassTest extends AnyFlatSpec with Matchers {
  import semiauto.deriveDecoder

  "A derived decoder" should
    "not compile for a class defined in a method with default values, which cannot be reached" in {
      "final case class Local(a: Int); deriveDecoder[Local]" should compile
      "final case class Local(a: Int = 1); deriveDecoder[Local]" shouldNot compile
    }
}
