package h8io.cfg.impl.psi

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FormatterMessageTest extends AnyFlatSpec with Matchers {
  private val at = SourceLocation("s", 1, 1)

  private def text(error: PsiError): (String, Option[String]) = (error.message, error.hint)

  "A formatter" should "be read, after a ';', its links linked by '~>', and known" in {
    text(InvalidFormatter(at)) shouldBe
      ((
        "the formatter of a substitution cannot be read from here",
        Some(
          "a formatter is a ';', then a chain of names with their arguments in parentheses or none, linked by '~>'")))
    text(ArrowBeforeFormatter(at)) shouldBe
      (("a '~>' right after a substitution or a call", Some("a formatter follows a ';', as in {$path; name(…)}")))
    text(SemicolonInChain(at)) shouldBe
      (("a ';' after a link of a formatter", Some("links follow a '~>', as in {$path; t1 ~> t2(…)}")))
    text(UnknownTransformer(at, "f")) shouldBe (("unknown transformer 'f'", None))
  }

  "A formatted substitution marked with a '*'" should "say that a string is no fields or elements" in {
    text(FormattedInjection(at)) shouldBe
      (("a formatted substitution or call cannot inject: a string is no fields or elements",
        Some("remove the '*', or the formatter")))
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

  "A chain whose types do not meet" should "name the links and their types" in {
    text(ChainMismatch(at, "a", "A", "b", "B")) shouldBe (("transformer 'b' takes B, but 'a' before it gives A", None))
  }

  "A chain whose end needs a default the loader has not" should "name the link, the type, and what to do" in {
    text(NoDecoder(at, "a", "A")) shouldBe
      ((
        "transformer 'a' takes A, and the loader has no default decoder of it",
        Some("start the formatter with a transformer that takes a node, or register a default decoder of the type")))
    text(NoEncoder(at, "a", "A")) shouldBe
      ((
        "transformer 'a' gives A, and the loader has no default encoder of it",
        Some("end the formatter with a transformer that gives a string, or register a default encoder of the type")))
  }

  "A default decoder or encoder that failed" should "name its type, with its handler's message and hint" in {
    text(DecoderFailed(at, "java.lang.String", SourceLocation("s", 2, 4), NotScalar)) shouldBe
      (("the default decoder of java.lang.String: it is not a scalar; what it decodes is defined at s:2:4", None))
    text(DecoderFailed(at, "A", SourceLocation("s", 2, 4), Problem("no", Some("try")))) shouldBe
      (("the default decoder of A: no; what it decodes is defined at s:2:4", Some("try")))
    text(EncoderFailed(at, "A", Problem("no", Some("try")))) shouldBe
      (("the default encoder of A: no", Some("try")))
  }
}
