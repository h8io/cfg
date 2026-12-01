package h8io.cfg.impl.psi

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.IOException
import scala.concurrent.duration.{Duration, DurationInt}

class LexicalMessageTest extends AnyFlatSpec with Matchers {
  private val at = SourceLocation("s", 1, 1)

  private def text(error: PsiError): (String, Option[String]) = (error.message, error.hint)

  "An unreadable source" should "say why" in {
    text(SourceUnreadable("s", new IOException("gone"))) shouldBe
      (("the source cannot be read: java.io.IOException: gone", None))
  }

  "Reading past the load's limits" should "say which, and how to raise it" in {
    ReadLimitExceeded("s", 10).location shouldBe at
    ReadTimeExceeded("s", Duration.Zero).location shouldBe at
    text(ReadLimitExceeded("s", 10)) shouldBe
      ((
        "reading the sources of this load takes more than 10 bytes, a source read twice counted twice",
        Some("include fewer or smaller sources, or build the loader with a higher withReadLimit")))
    val hint = Some("make the sources quicker to reach, or build the loader with a longer withReadLimit")
    text(ReadTimeExceeded("s", 60.seconds)) shouldBe
      (("reading the sources of this load takes longer than 60 s", hint))
    text(ReadTimeExceeded("s", 1500.millis)) shouldBe
      (("reading the sources of this load takes longer than 1500 ms", hint))
  }

  "A stray '$'" should "say that it opens a substitution, and how to write it as text" in {
    text(StrayDollar(at)) shouldBe
      (("a '$' outside quotes opens a substitution, and no path follows it",
        Some("write the path after it, or quote the value: \"…$…\"")))
  }

  "Characters" should "be named, with what to do about them" in {
    text(InvalidEncoding(at)) shouldBe
      (("a byte that is not UTF-8; the rest of this source is not read", Some("save the source as UTF-8")))
    text(LoneCarriageReturn(at)) shouldBe
      (("a carriage return, " + CharName("U+000D", "CARRIAGE RETURN (CR)") + ", with no line feed after it",
        Some("end lines with LF or CRLF")))
    text(ForeignLineBreak(at, ' ')) shouldBe
      ((
        "a line break other than LF and CRLF, " + CharName("U+2028", "LINE SEPARATOR"),
        Some("end lines with LF or CRLF; in a string, write it as \\u2028")))
    text(ControlCharacter(at, '\u007F')) shouldBe
      (("a control character, " + CharName("U+007F", "DELETE"), Some("remove it, or in \"…\" write it as \\u007F")))
    text(InvisibleCharacter(at, '​')) shouldBe
      (("an invisible character, " + CharName("U+200B", "ZERO WIDTH SPACE"),
        Some("remove it, or in \"…\" write it as \\u200B")))
    text(ForeignWhitespace(at, ' ')) shouldBe
      (("whitespace other than space and tab, " + CharName("U+00A0", "NO-BREAK SPACE"), Some("write a space instead")))
    text(TabInIndentation(at)) shouldBe (("a tab in the indentation", Some("indent with spaces")))
  }

  "Comments" should "say what is unclosed or stray" in {
    text(UnterminatedComment(at)) shouldBe
      ((
        "a comment that is never closed; the rest of this source is not read",
        Some("close it with '*/'; comments nest, so each '/*' inside needs its own")))
    text(StrayCommentEnd(at)) shouldBe (("'*/' outside any comment", None))
  }

  "An unterminated string" should "name its delimiter, and say a one-line string closes on its line" in {
    text(UnterminatedString(at, "\"")) shouldBe
      ((
        "a string opened with \" is never closed on its line; the rest of this source is not read",
        Some("close it on its line; a value on several lines is written in \"\"\"…\"\"\"")))
    text(UnterminatedString(at, "'")) shouldBe
      ((
        "a string opened with ' is never closed on its line; the rest of this source is not read",
        Some("close it on its line; a value on several lines is written in '''…'''")))
    text(UnterminatedString(at, "\"\"\"")) shouldBe
      (("a string opened with \"\"\" is never closed; the rest of this source is not read",
        Some("close it with \"\"\"")))
    text(UnterminatedName(at)) shouldBe
      ((
        "a name in backticks that is never closed on its line; the rest of this source is not read",
        Some("close it with a backtick on its line")))
  }

  "Escapes and keys" should "show what was written" in {
    text(InvalidEscape(at, "\\q")) shouldBe (("unknown escape '\\q'", Some("write a backslash as '\\\\'")))
    text(InvalidKey(at, "1a")) shouldBe (("'1a' cannot be a bare key", Some("quote it in backticks: `1a`")))
    text(ColonWithoutSpace(at)) shouldBe
      (("no space after the colon", Some("put a space after it, as in 'key: value'")))
    text(QuoteInUnquotedScalar(at)) shouldBe
      (("a quote inside an unquoted value", Some("quote the whole value in \"…\"")))
  }

  "Tags and directives" should "say what is missing or reserved" in {
    text(MissingTagName(at)) shouldBe (("'@' with no tag name after it", None))
    text(ReservedTagRemoval(at)) shouldBe (("'@-' is reserved for removing an inherited tag", None))
    text(TagArguments(at)) shouldBe (("arguments to a tag, which takes none", None))
    text(MissingDirectiveName(at)) shouldBe
      (("'#' with no directive name after it", Some("a comment is written '//' or '/* … */'")))
  }

  "Substitutions" should "say what cannot be read" in {
    text(WhitespaceInSubstitution(at)) shouldBe (("whitespace inside '{$" + "…}'", Some("remove it")))
    text(InvalidSubstitution(at)) shouldBe
      ((
        "the path of a substitution cannot be read",
        Some(
          "a path is keys joined by dots and indexes in brackets, -1 the last, a key that is not bare in backticks")))
  }

  "Braces" should "say where a substitution and a call are written with them, and how otherwise" in {
    text(BracedSubstitution(at)) shouldBe
      ((
        "'$" + "{' outside quotes, where a substitution is written with no braces",
        Some("write '$" + "path', or quote the value when the braces end the path, as in \"{$" + "name}.txt\"")))
    text(BracesOutsideQuotes(at, "{$")) shouldBe
      ((
        "'{$' outside quotes, where braces around a substitution are not written",
        Some("write '$" + "path' with no braces, or quote the value, as in \"x{$" + "path}.txt\"")))
    text(BracesOutsideQuotes(at, "{#")) shouldBe
      ((
        "'{#' outside quotes, where braces around a call are not written",
        Some("quote the value, as in \"x{#env(name: \"HOME\")}\"")))
  }

  "A call in quotes" should "say what cannot be read" in {
    text(InvalidCall(at)) shouldBe
      ((
        "the call cannot be read from here",
        Some(
          "a call in a string is '{#name}' or '{#name(arguments)}', the arguments in parentheses touching its name")))
    text(FormattedCall(at)) shouldBe
      (("a call in a string takes no formatter", Some("give what it gives a key, and format a substitution of that")))
  }
}
