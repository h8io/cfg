package h8io.cfg.impl.psi

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

class BuildErrorMessageTest extends AnyFlatSpec with Matchers {
  "An error of a handler's registration" should "name the handler" in {
    DuplicateDirective("d").message shouldBe
      "directive 'd' is taken already, by a built-in one or another registered"
    DisabledDirectiveRegistered("d").message shouldBe "directive 'd' is registered and disabled"
    DuplicateParameter("d", "p").message shouldBe "directive 'd' declares parameter 'p' twice"
    DuplicateTransformer("t").message shouldBe
      "transformer 't' is taken already, by a built-in one or another registered"
    DuplicateTransformerParameter("t", "p").message shouldBe "transformer 't' declares parameter 'p' twice"
  }

  "An error of a default" should "name its type" in {
    val refusal = new TransformerError { def message: String = "no" }
    DuplicateDecoder("Int").message shouldBe "a default decoder of Int is registered already"
    DecoderWithParameters("Int").message shouldBe "the default decoder of Int declares parameters"
    DecoderRefused("Int", refusal).message shouldBe "the default decoder of Int refused to be called: no"
    DuplicateEncoder("Int").message shouldBe "a default encoder of Int is registered already"
    EncoderWithParameters("Int").message shouldBe "the default encoder of Int declares parameters"
    EncoderRefused("Int", refusal).message shouldBe "the default encoder of Int refused to be called: no"
  }

  "An error of a limit" should "name what was given" in {
    InvalidDepthLimit(0).message shouldBe "the depth limit is 0, below 1"
    InvalidSizeLimit(-1, 2).message shouldBe "the size limit is -1 nodes and 2 characters, either below 0"
    InvalidReadLimit(-1, 2.seconds).message shouldBe "the read limit is -1 bytes and 2 s, either below 0"
  }
}
