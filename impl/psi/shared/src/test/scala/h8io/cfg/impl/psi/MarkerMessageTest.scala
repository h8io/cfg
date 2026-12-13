package h8io.cfg.impl.psi

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class MarkerMessageTest extends AnyFlatSpec with Matchers {
  private val at = SourceLocation("s", 1, 1)

  private def text(error: PsiError): (String, Option[String]) = (error.message, error.hint)

  "A block's opening line" should "hold only markers that can be read, then its formatter" in {
    text(WhitespaceAfterDelimiter(at)) shouldBe
      (("whitespace on the opening line of a block, which holds only its markers and its formatter", Some("remove it")))
    text(InvalidMarker(at)) shouldBe
      ((
        "the markers of a block cannot be read from here; the block is read with no marker",
        Some("markers are '<', '>', '+' and a width in digits; the block itself starts on the next line")))
    text(UnknownMarker(at, "|")) shouldBe
      (("unknown marker '|'; the block is read with no marker",
        Some("markers are '<', '>', '+' and a width in digits")))
    text(ConflictingIndent(at, ">")) shouldBe
      ((
        "marker '>' sets the indent a second time; the block is read with no marker",
        Some("keep one marker that sets the indent")))
    text(MarkerTwice(at, "+")) shouldBe
      (("marker '+' is given twice; the block is read with no marker", Some("keep one")))
    text(LeadingZeroWidth(at, "02")) shouldBe
      (("width '02' has a leading zero; the block is read with no marker", Some("write it as '2'")))
    text(LeadingZeroWidth(at, "000")) shouldBe
      (("width '000' has a leading zero; the block is read with no marker", Some("write it as '0'")))
    text(TransformerAmongMarkers(at)) shouldBe
      ((
        "a transformer among the markers of a block; the block is read with no marker",
        Some("put a formatter after a ';', as in '\"\"\"<; name'")))
  }

  "A block's lines" should "be indented alike and enough" in {
    text(InconsistentIndent(at)) shouldBe
      ((
        "the indent of this line differs from an earlier one's, such as a tab against a space",
        Some("indent the lines of a block alike")))
    text(InsufficientIndent(at)) shouldBe (("a line of a block indented less than its width requires", None))
  }
}
