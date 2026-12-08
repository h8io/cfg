package h8io.cfg.impl.psi

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TransformerMessageTest extends AnyFlatSpec with Matchers {
  private val at = SourceLocation("s", 1, 1)

  private def text(error: PsiError): (String, Option[String]) = (error.message, error.hint)

  "An unknown transformer" should "be named" in {
    text(UnknownTransformer(at, "f")) shouldBe (("unknown transformer 'f'", None))
  }

  "A transformer that failed" should "be named, with its handler's message and hint" in {
    text(TransformerFailed(at, "upper", Problem("no"))) shouldBe (("transformer 'upper': no", None))
    val plain = new TransformerError { def message: String = "plain" }
    text(TransformerFailed(at, "upper", plain)) shouldBe (("transformer 'upper': plain", None))
    text(TransformerFailed(at, "upper", Problem("no", Some("try")))) shouldBe (("transformer 'upper': no", Some("try")))
  }

  "join's errors" should "say where what it could not join is defined" in {
    text(TransformerFailed(at, "join", JoinNotSequence(SourceLocation("s", 2, 4)))) shouldBe
      (("transformer 'join': what it joins is not a sequence; it is defined at s:2:4", None))
    text(TransformerFailed(at, "join", JoinElementNotScalar(1, SourceLocation("s", 2, 8)))) shouldBe
      (("transformer 'join': element 1 of what it joins is not a scalar; it is defined at s:2:8", None))
  }

}
