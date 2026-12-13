package h8io.cfg.impl.psi

import h8io.cfg.Id
import h8io.cfg.impl.psi.Token.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/** What was read up to the end, and the errors found. */
private final case class Lexed[+A](read: List[A], errors: List[PsiError])

class LexerTest extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks {

  private def tokens(text: String, mode: Mode): Lexed[Token] = {
    val lexer = new Lexer(Source("s", text), Transformers.builtIn, PsiLoader.DefaultDepthLimit)
    val read = Iterator.continually(lexer.next(mode)).takeWhile(_.kind != End).toList
    Lexed(read, lexer.errors)
  }

  private def lex(text: String, mode: Mode = ValueMode): Lexed[Kind] = {
    val read = tokens(text, mode)
    Lexed(read.read.map(_.kind), read.errors)
  }

  private def key(text: String): Lexed[Kind] = lex(text, KeyMode)

  private def loc(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  private def scalar(parts: Part*): Scalar = Scalar(parts.toVector, quoted = false)
  private def quoted(parts: Part*): Scalar = Scalar(parts.toVector, quoted = true)
  private def plain(value: String): Scalar = scalar(Text(value))
  private def bare(value: String): Name = Name(value, quoted = false)

  private def ref(path: Id.Branch, line: Int, column: Int): Reference =
    Reference(Path(path), optional = false, loc(line, column))

  private def at(key: String): Id.Key = Id.Key(key, Id.Root)

  "next" should "read punctuation in key mode" in {
    key("{ } [ ] ( ) , . = a: b := c") shouldBe
      Lexed(
        List(
          LeftBrace,
          RightBrace,
          LeftBracket,
          RightBracket,
          LeftParen,
          RightParen,
          Comma,
          Dot,
          Equals,
          bare("a"),
          Colon,
          bare("b"),
          Replace,
          bare("c")),
        Nil)
  }

  it should "read brackets and commas in value mode, and the rest as scalars" in {
    lex("{ } [ ] , ( ) . = :") shouldBe
      Lexed(
        List(LeftBrace, RightBrace, LeftBracket, RightBracket, Comma, plain("("), plain(")"), plain("."), plain("="),
          plain(":")),
        Nil)
  }

  it should "give the end of the source again once it is reached" in {
    val lexer = new Lexer(Source("s", "a"), Transformers.builtIn, PsiLoader.DefaultDepthLimit)
    lexer.next(ValueMode).kind shouldBe plain("a")
    lexer.next(ValueMode) shouldBe Token(End, loc(1, 2), startsLine = false, spaced = false)
    lexer.next(KeyMode) shouldBe Token(End, loc(1, 2), startsLine = false, spaced = false)
  }

  it should "read LF and CRLF as newlines, and record where each token stands" in {
    tokens("a b\n  c\r\nd", KeyMode) shouldBe
      Lexed(
        List(
          Token(bare("a"), loc(1, 1), startsLine = true, spaced = false),
          Token(bare("b"), loc(1, 3), startsLine = false, spaced = true),
          Token(Newline, loc(1, 4), startsLine = false, spaced = false),
          Token(bare("c"), loc(2, 3), startsLine = true, spaced = true),
          Token(Newline, loc(2, 4), startsLine = false, spaced = false),
          Token(bare("d"), loc(3, 1), startsLine = true, spaced = false)
        ),
        Nil
      )
  }

  it should "report a lone CR and read it as whitespace" in {
    lex("a\rb") shouldBe Lexed(List(plain("a"), plain("b")), List(LoneCarriageReturn(loc(1, 2))))
  }

  it should "read a tab between tokens as whitespace" in {
    key("a:\tb\t,\tc") shouldBe Lexed(List(bare("a"), Colon, bare("b"), Comma, bare("c")), Nil)
  }

  "A tab in indentation" should "be reported at the first one, once per line" in {
    key("\ta\n  \t\t b\nc\t d") shouldBe
      Lexed(List(bare("a"), Newline, bare("b"), Newline, bare("c"), bare("d")),
        List(TabInIndentation(loc(1, 1)), TabInIndentation(loc(2, 3))))
  }

  it should "be reported before the errors found after it on its line" in {
    lex("\t\u00A0a") shouldBe
      Lexed(List(plain("a")), List(TabInIndentation(loc(1, 1)), ForeignWhitespace(loc(1, 2), '\u00A0')))
  }

  it should "be reported in its place among the errors on its line" in {
    lex("\u00A0\ta") shouldBe
      Lexed(List(plain("a")), List(ForeignWhitespace(loc(1, 1), '\u00A0'), TabInIndentation(loc(1, 2))))
  }

  it should "not be reported on a blank or comment-only line" in {
    lex("\t\n\t// x\n\t/* x */\r\n\t/* x\n */\n\t") shouldBe
      Lexed(List(Newline, Newline, Newline, Newline), Nil)
  }

  it should "be reported after a comment, which is whitespace" in {
    lex("/* c */\ta") shouldBe Lexed(List(plain("a")), List(TabInIndentation(loc(1, 8))))
    lex("  /* c */ /* d */\t\ta") shouldBe Lexed(List(plain("a")), List(TabInIndentation(loc(1, 18))))
  }

  it should "be reported on either side of a comment that spans lines, the line going on past it" in {
    lex("\t/* c\n */ a") shouldBe Lexed(List(plain("a")), List(TabInIndentation(loc(1, 1))))
    lex("/* c\n */\ta") shouldBe Lexed(List(plain("a")), List(TabInIndentation(loc(2, 4))))
  }

  it should "not be reported after a comment that carries a line with a token on past a newline" in {
    lex("a /* c\n*/\tb") shouldBe Lexed(List(plain("a"), plain("b")), Nil)
  }

  "A token after a comment that spans lines" should "continue the line before the comment" in {
    tokens("a /* c\n*/ b", KeyMode) shouldBe
      Lexed(
        List(
          Token(bare("a"), loc(1, 1), startsLine = true, spaced = false),
          Token(bare("b"), loc(2, 4), startsLine = false, spaced = true)),
        Nil)
  }

  "Whitespace other than space and tab" should "be reported and read as whitespace" in {
    val foreign = List('\u00A0', '\u2007', '\u202F', '\u3000')
    foreign.foreach { c =>
      withClue(c.toInt.toHexString) {
        lex(s"a${c}b") shouldBe Lexed(List(plain("a"), plain("b")), List(ForeignWhitespace(loc(1, 2), c)))
        key(s"a:${c}b") shouldBe Lexed(List(bare("a"), Colon, bare("b")), List(ForeignWhitespace(loc(1, 3), c)))
      }
    }
  }

  it should "be content inside quotes and comments" in {
    lex("\"a\u00A0b\" // \u00A0\n/* \u3000 */ x") shouldBe
      Lexed(List(quoted(Text("a\u00A0b")), Newline, plain("x")), Nil)
    key("`a\u00A0b`") shouldBe Lexed(List(Name("a\u00A0b", quoted = true)), Nil)
  }

  "NEL, U+2028 and U+2029" should "be reported anywhere, read as whitespace outside quotes and dropped inside" in
    List('\u0085', '\u2028', '\u2029').foreach { c =>
      withClue(c.toInt.toHexString) {
        lex(s"a${c}b") shouldBe Lexed(List(plain("a"), plain("b")), List(ForeignLineBreak(loc(1, 2), c)))
        lex("\"a" + c.toString + "b\" `c" + c.toString + "d`") shouldBe
          Lexed(List(quoted(Text("ab")), Name("cd", quoted = true)),
            List(ForeignLineBreak(loc(1, 3), c), ForeignLineBreak(loc(1, 9), c)))
        lex(s"// x${c}y\n/* x${c}y */ z") shouldBe
          Lexed(List(Newline, plain("z")), List(ForeignLineBreak(loc(1, 5), c), ForeignLineBreak(loc(2, 5), c)))
        lex("\"{$a" + c.toString + "b} x\"") shouldBe
          Lexed(List(quoted(Text("b} x"))), List(InvalidSubstitution(loc(1, 2)), ForeignLineBreak(loc(1, 5), c)))
      }
    }

  they should "be written as an escape inside quotes" in {
    lex("\"\\u2028\"") shouldBe Lexed(List(quoted(Text("\u2028"))), Nil)
  }

  "Control characters other than tab" should
    "be reported anywhere, read as whitespace outside quotes and dropped inside" in
    List('\u0000', '\u0001', '\u0008', '\f', '\u000B', '\u001B', '\u001F', '\u007F', '\u0080', '\u009F').foreach { c =>
      withClue(c.toInt.toHexString) {
        lex(s"a${c}b") shouldBe Lexed(List(plain("a"), plain("b")), List(ControlCharacter(loc(1, 2), c)))
        key(s"a:${c}b") shouldBe Lexed(List(bare("a"), Colon, bare("b")), List(ControlCharacter(loc(1, 3), c)))
        lex("\"a" + c.toString + "b\" `c" + c.toString + "d`") shouldBe
          Lexed(List(quoted(Text("ab")), Name("cd", quoted = true)),
            List(ControlCharacter(loc(1, 3), c), ControlCharacter(loc(1, 9), c)))
        lex("'a" + c.toString + "b'") shouldBe Lexed(List(quoted(Text("ab"))), List(ControlCharacter(loc(1, 3), c)))
        lex("\"\"\"<" + c.toString + "\n  a" + c.toString + "b\n  \"\"\"") shouldBe
          Lexed(List(quoted(Text("ab"))), List(ControlCharacter(loc(1, 5), c), ControlCharacter(loc(2, 4), c)))
        lex("'''\n  a" + c.toString + "b\n  '''") shouldBe
          Lexed(List(quoted(Text("ab"))), List(ControlCharacter(loc(2, 4), c)))
        lex(s"// x${c}y\n/* x${c}y */ z") shouldBe
          Lexed(List(Newline, plain("z")), List(ControlCharacter(loc(1, 5), c), ControlCharacter(loc(2, 5), c)))
        lex("\"{$a" + c.toString + "b} x\"") shouldBe
          Lexed(List(quoted(Text("b} x"))), List(InvalidSubstitution(loc(1, 2)), ControlCharacter(loc(1, 5), c)))
      }
    }

  they should "be written as an escape inside quotes and backticks" in {
    lex("\"\\u0001\\f\"") shouldBe Lexed(List(quoted(Text("\u0001\f"))), Nil)
    key("`\\u0000`") shouldBe Lexed(List(Name("\u0000", quoted = true)), Nil)
  }

  "Bidirectional formatting and invisible characters" should
    "be reported anywhere, read as whitespace outside quotes and dropped inside" in
    List('\u202A', '\u202E', '\u2066', '\u2069', '\u200B', '\u2060', '\u2064', '\uFEFF').foreach { c =>
      withClue(c.toInt.toHexString) {
        lex(s"a${c}b") shouldBe Lexed(List(plain("a"), plain("b")), List(InvisibleCharacter(loc(1, 2), c)))
        lex("\"a" + c.toString + "b\" `c" + c.toString + "d` 'e" + c.toString + "f'") shouldBe
          Lexed(
            List(quoted(Text("ab")), Name("cd", quoted = true), quoted(Text("ef"))),
            List(InvisibleCharacter(loc(1, 3), c), InvisibleCharacter(loc(1, 9), c), InvisibleCharacter(loc(1, 15), c))
          )
        lex(s"// x${c}y\n/* x${c}y */ z") shouldBe
          Lexed(List(Newline, plain("z")), List(InvisibleCharacter(loc(1, 5), c), InvisibleCharacter(loc(2, 5), c)))
      }
    }

  they should "be written as an escape inside quotes and backticks" in {
    lex("\"\\u202E\"") shouldBe Lexed(List(quoted(Text("\u202E"))), Nil)
    key("`\\u200B`") shouldBe Lexed(List(Name("\u200B", quoted = true)), Nil)
  }

  they should "leave the joiners and the marks of direction alone" in
    List('\u200C', '\u200D', '\u200E', '\u200F', '\u00AD').foreach { c =>
      withClue(c.toInt.toHexString) {
        lex("\"a" + c.toString + "b\"") shouldBe Lexed(List(quoted(Text("a" + c.toString + "b"))), Nil)
      }
    }

  "A tab" should "be content inside quotes" in {
    lex("\"a\tb\" 'c\td'") shouldBe Lexed(List(quoted(Text("a\tb")), quoted(Text("c\td"))), Nil)
  }

  "Comments" should "run to the end of the line, leaving the newline" in {
    lex("a // x\rb\nc") shouldBe Lexed(List(plain("a"), Newline, plain("c")), List(LoneCarriageReturn(loc(1, 7))))
  }

  they should "nest, and count as whitespace when they span lines" in {
    lex("a /* x /* y\r */\n z */ b /**/ c") shouldBe
      Lexed(List(plain("a"), plain("b"), plain("c")), List(LoneCarriageReturn(loc(1, 12))))
  }

  they should "end the source when a block comment is unterminated" in {
    lex("a /* x /* y */ b") shouldBe Lexed(List(plain("a")), List(UnterminatedComment(loc(1, 3))))
  }

  they should "be ordinary characters inside an unquoted scalar" in {
    lex("http://host 1//x a/*b") shouldBe Lexed(List(plain("http://host"), plain("1//x"), plain("a/*b")), Nil)
  }

  they should "open where a value would start" in {
    lex("/*.log */ x") shouldBe Lexed(List(plain("x")), Nil)
  }

  "A stray end of a comment" should "be reported and skipped" in {
    lex("*/ a") shouldBe Lexed(List(plain("a")), List(StrayCommentEnd(loc(1, 1))))
  }

  "A doc comment" should "be kept with its text, nesting included" in {
    lex("/** doc /* x */ */ a") shouldBe Lexed(List(DocComment(" doc /* x */ "), plain("a")), Nil)
    key("/***/") shouldBe Lexed(List(DocComment("")), Nil)
  }

  it should "end the source when unterminated" in {
    key("/** doc") shouldBe Lexed(Nil, List(UnterminatedComment(loc(1, 1))))
  }

  "A bare key" should "match Id.isSafeKey" in {
    key("a_b-1 ключ _x") shouldBe Lexed(List(bare("a_b-1"), bare("ключ"), bare("_x")), Nil)
  }

  it should "be reported when it does not match, and read anyway" in {
    key("1abc a@b x$y") shouldBe
      Lexed(List(bare("1abc"), bare("a@b"), bare("x$y")),
        List(InvalidKey(loc(1, 1), "1abc"), InvalidKey(loc(1, 6), "a@b"), InvalidKey(loc(1, 10), "x$y")))
  }

  it should "end where a comment opens" in {
    key("a// x\nb/* x */c") shouldBe Lexed(List(bare("a"), Newline, bare("b"), bare("c")), Nil)
  }

  it should "end at a quote" in {
    key("a\"b\"") shouldBe Lexed(List(bare("a"), quoted(Text("b"))), Nil)
    key("a`b`") shouldBe Lexed(List(bare("a"), Name("b", quoted = true)), Nil)
  }

  "A colon" should "be followed by whitespace or the end of the line" in {
    key("a: b\na:\tb\na:\na:") shouldBe
      Lexed(
        List(bare("a"), Colon, bare("b"), Newline, bare("a"), Colon, bare("b"), Newline, bare("a"), Colon, Newline,
          bare("a"), Colon),
        Nil)
  }

  it should "be reported otherwise, and so should :=" in {
    key("a:b c:=d") shouldBe
      Lexed(List(bare("a"), Colon, bare("b"), bare("c"), Replace, bare("d")),
        List(ColonWithoutSpace(loc(1, 2)), ColonWithoutSpace(loc(1, 6))))
  }

  "A name in backticks" should "be read in either mode, unescaped" in {
    val written = "`a \\\" \\` \\\\ \\{$ \\b \\f \\n \\r \\t \\u0041 {$x} ${y}`"
    val name = Name("a \" ` \\ {$ \b \f \n \r \t A {$x} ${y}", quoted = true)
    key(written) shouldBe Lexed(List(name), Nil)
    lex(written) shouldBe Lexed(List(name), Nil)
  }

  it should "report an escape outside the set and drop it" in {
    key("`a\\qb\\u12\\u00G1`") shouldBe
      Lexed(List(Name("ab1200G1", quoted = true)),
        List(InvalidEscape(loc(1, 3), "\\q"), InvalidEscape(loc(1, 6), "\\u"), InvalidEscape(loc(1, 10), "\\u")))
    key("`\\u12`") shouldBe Lexed(List(Name("12", quoted = true)), List(InvalidEscape(loc(1, 2), "\\u")))
  }

  it should "report a lone CR inside it" in {
    key("`a\rb`") shouldBe Lexed(List(Name("ab", quoted = true)), List(LoneCarriageReturn(loc(1, 3))))
  }

  it should "end the source when it is not closed on its line" in {
    key("`a\nb` c") shouldBe Lexed(Nil, List(UnterminatedName(loc(1, 1))))
    key("x `a\r\n") shouldBe Lexed(List(bare("x")), List(UnterminatedName(loc(1, 3))))
    key("`a\\") shouldBe Lexed(Nil, List(InvalidEscape(loc(1, 3), "\\"), UnterminatedName(loc(1, 1))))
    key("`a\\\n`") shouldBe Lexed(Nil, List(InvalidEscape(loc(1, 3), "\\"), UnterminatedName(loc(1, 1))))
  }

  "A quoted scalar" should "be read with its escapes and substitutions" in {
    lex(""""a \" \` \\ $ ${x} \{$y A" "" "{$a}" "x{$a}y"""") shouldBe
      Lexed(
        List(
          quoted(Text("a \" ` \\ $ ${x} {$y A")),
          quoted(),
          quoted(ref(at("a"), 1, 32)),
          quoted(Text("x"), ref(at("a"), 1, 40), Text("y"))),
        Nil)
  }

  it should "be read in key mode too, for the parser to reject" in {
    key("\"port\": 1") shouldBe Lexed(List(quoted(Text("port")), Colon, bare("1")), List(InvalidKey(loc(1, 9), "1")))
  }

  it should "report a lone CR inside it" in {
    lex("\"a\rb\"") shouldBe Lexed(List(quoted(Text("ab"))), List(LoneCarriageReturn(loc(1, 3))))
  }

  it should "end the source when it is not closed on its line" in {
    lex("a \"b\nc\"") shouldBe Lexed(List(plain("a")), List(UnterminatedString(loc(1, 3), "\"")))
    lex("\"b") shouldBe Lexed(Nil, List(UnterminatedString(loc(1, 1), "\"")))
    lex("\"b\r\n\"") shouldBe Lexed(Nil, List(UnterminatedString(loc(1, 1), "\"")))
  }

  "A raw string" should "take \\' and \\\\ as its only escapes, and {$ and {# as text" in {
    lex("""'a\'b\\c\d{$x}{#y}"' ''""") shouldBe Lexed(List(quoted(Text("a'b\\c\\d{$x}{#y}\"")), quoted()), Nil)
  }

  it should "be read in key mode too, for the parser to reject" in {
    key("'a': b") shouldBe Lexed(List(quoted(Text("a")), Colon, bare("b")), Nil)
  }

  it should "not open inside an unquoted scalar" in {
    lex("it's") shouldBe Lexed(List(plain("it's")), Nil)
  }

  it should "report a lone CR inside it" in {
    lex("'a\rb'") shouldBe Lexed(List(quoted(Text("ab"))), List(LoneCarriageReturn(loc(1, 3))))
  }

  it should "end the source when it is not closed on its line" in {
    lex("a 'b\nc'") shouldBe Lexed(List(plain("a")), List(UnterminatedString(loc(1, 3), "'")))
    lex("'b\\'") shouldBe Lexed(Nil, List(UnterminatedString(loc(1, 1), "'")))
  }

  /** `text` with each "```" standing for a triple quote, which a Scala string cannot hold unescaped. */
  private def tq(text: String): String = text.replace("```", "\"\"\"")

  private def block(text: String): Lexed[Kind] = lex(tq(text))

  private def value(text: String, value: String, errors: PsiError*): Unit =
    block(text) shouldBe Lexed(List(quoted(Text(value))), errors.toList)

  "A triple-quoted string" should "always be a block, what follows its delimiter on the line its markers" in {
    value("```abc```\n  d\n  ```", "d", TransformerAmongMarkers(loc(1, 4)))
    block("x ```| ^\nc```") shouldBe
      Lexed(List(plain("x"), quoted(Text("c"))), List(UnknownMarker(loc(1, 6), "|"), UnknownMarker(loc(1, 8), "^")))
    block("```| ^") shouldBe
      Lexed(Nil,
        List(UnknownMarker(loc(1, 4), "|"), UnknownMarker(loc(1, 6), "^"), UnterminatedString(loc(1, 1), "\"\"\"")))
    value("```<\\\n  b\n  ```", "b", InvalidMarker(loc(1, 5)))
  }

  it should "close at the last three quotes of a longer run" in {
    value("```\n  say \"hi\"\"\"\"", "say \"hi\"")
    value("```\n  a\"\"\"\"\"\"\"\"", "a\"\"\"\"\"")
  }

  "A triple-quoted block" should "drop the first and the last newline and the common indent" in {
    value("```\n  abc\n  def\n\n  ```", "abc\ndef\n")
    value("```\n    Welcome.\n      Indented line.\n    ```", "Welcome.\n  Indented line.")
  }

  it should "keep an indent left of which the closing delimiter stands" in {
    value("```\n    abc\n    def\n  ```", "  abc\n  def")
    value("```\n    abc\n```", "    abc")
  }

  it should "count the closing delimiter's line only when it stands alone" in {
    value("```\n    abc\n  def```", "  abc\ndef")
    value("```\n    abc```", "abc")
  }

  it should "leave blank lines out of the common indent" in
    value("```\n    a\n\n  \n    b\n    ```", "a\n\n\nb")

  it should "be empty with no lines" in {
    block("```\n```") shouldBe Lexed(List(quoted()), Nil)
    block("```\n  ```") shouldBe Lexed(List(quoted()), Nil)
  }

  it should "turn CRLF into LF" in
    value("```\r\n  a\r\n  b\r\n  ```", "a\nb")

  it should "strip trailing whitespace before its escapes are interpreted" in
    value("```\n  a  \n  b\\t \n  \\u0020c\n  \\td\n  ```", "a\nb\t\n c\n\td")

  it should "strip all of the indent under <" in
    value("```<\n    a\n  b\n    \\u0020\\u0020c\n  ```", "a\nb\n  c")

  it should "keep the indent under >" in
    value("```>\n  a\n    b\n  ```", "  a\n    b")

  it should "fold under + as YAML does under >" in {
    value("```+\n  a\n  b\n\n  c\n    d\n  e\n  f\n  ```", "a b\nc\n  d\ne f")
    value("```+\n  a\n\n\n  b\\nc\n  d\n  ```", "a\n\nb\nc d")
    value("```+\n\n  a\n\n  ```", "\na\n")
    value("```+\n\n\n```", "\n")
  }

  it should "strip the opening line's indent and an explicit width" in {
    value("  ```2\n      abc\n\n    ```", "  abc\n")
    value("```1\n  a\n   b\n```", " a\n  b")
    value("  ```0\n    a\n      b\n  ```", "  a\n    b")
    value("  ```2+\n    a\n    b\n      c\n  ```", "a b\n  c")
    value("  ```+2\n    a\n    b\n      c\n  ```", "a\nb\n  c")
  }

  it should "report a line short of an explicit width" in
    value("  ```2\n    a\n   b\n\tc\n  ```", "a\nb\nc", InsufficientIndent(loc(3, 4)), InsufficientIndent(loc(4, 1)))

  it should "report every line short of a width that the opening line's indent would take past Int.MaxValue" in {
    value("```2147483647\n  abc\n```", "abc", InsufficientIndent(loc(2, 3)))
    List("2147483647", "2147483646", "9" * 1000).foreach { width =>
      withClue(width) {
        value(s"  ```$width\n    abc\n  ```", "abc", InsufficientIndent(loc(2, 5)))
        value(s"    ```$width\n      abc\n      def\n    ```", "abc\ndef", InsufficientIndent(loc(2, 7)),
          InsufficientIndent(loc(3, 7)))
      }
    }
  }

  it should
    "apply its markers left to right, Java's rule first when none sets the indent, whitespace between optional" in {
      value("```< +\n    a\n  b\n  ```", "a b")
      value("```<+\n    a\n  b\n  ```", "a b")
      value("```+ <\n    a\n  b\n  ```", "a\nb")
      value("```+<\n    a\n  b\n  ```", "a\nb")
      value("```> +\n  a\n  b\n```", "  a\n  b")
      value("```>+\na\nb\n```", "a b")
      value("```< \t +\n  a\n  b\n  ```", "a b")
    }

  it should "report a second marker that sets the indent, or one given twice, and read the block as with no marker" in {
    value("```< >\n    a\n  ```", "  a", ConflictingIndent(loc(1, 6), ">"))
    value("```<>\n    a\n  ```", "  a", ConflictingIndent(loc(1, 5), ">"))
    value("```2<\n    a\n  ```", "  a", ConflictingIndent(loc(1, 5), "<"))
    value("```<2\n    a\n  ```", "  a", ConflictingIndent(loc(1, 5), "2"))
    value("```2 3\n    a\n  ```", "  a", ConflictingIndent(loc(1, 6), "3"))
    value("```++\n  a\n\n\n\n  b\n  ```", "a\n\n\n\nb", MarkerTwice(loc(1, 5), "+"))
    value("```+ +\n    a\n  ```", "  a", MarkerTwice(loc(1, 6), "+"))
    value("```<<\n    a\n  ```", "  a", MarkerTwice(loc(1, 5), "<"))
    value("```2 2\n    a\n  ```", "  a", MarkerTwice(loc(1, 6), "2"))
  }

  it should "report a width with a leading zero, and read the block as with no marker" in {
    value("```02\n    a\n  ```", "  a", LeadingZeroWidth(loc(1, 4), "02"))
    value("```00\n    a\n  ```", "  a", LeadingZeroWidth(loc(1, 4), "00"))
  }

  it should "report a run of symbols that is no marker, and read the block as with none" in {
    List("=", "|", "-", "=-", "?!", "#", "$", "@", ":", ".", "*", "&", "%", "^", "~").foreach { marker =>
      withClue(marker) {
        value(s"```$marker\n    a\n  ```", "  a", UnknownMarker(loc(1, 4), marker))
      }
    }
    value("```<|+\n    a\n  ```", "  a", UnknownMarker(loc(1, 5), "|"))
    value("```=2\n    a\n  ```", "  a", UnknownMarker(loc(1, 4), "="))
    value("```|~\n    a\n  ```", "  a", UnknownMarker(loc(1, 4), "|~"))
  }

  it should "report a transformer among the markers, the rest of the line not read, and read the block as with none" in {
    List("upper" -> 4, "< upper" -> 6, "<upper(x) |" -> 5, "`a b`" -> 4, "~>" -> 4, "< ~> x" -> 6, "+~> |" -> 5)
      .foreach { case (markers, column) =>
        withClue(markers) {
          value(s"```$markers\n    a\n  ```", "  a", TransformerAmongMarkers(loc(1, column)))
        }
      }
    value("```|~>\n    a\n  ```", "  a", UnknownMarker(loc(1, 4), "|"), TransformerAmongMarkers(loc(1, 5)))
  }

  it should "report markers that cannot be read where they stop fitting, and read the block as with none" in
    List("\"" -> 4, "<(" -> 5, "//" -> 4, "+," -> 5, "<{ |" -> 5, "2(" -> 5, "'" -> 4).foreach {
      case (marker, column) =>
        withClue(marker) {
          value(s"```$marker\n    a\n  ```", "  a", InvalidMarker(loc(1, column)))
        }
    }

  it should "report whitespace after the delimiter or the markers, and apply the markers" in {
    value("```  \n  a\n  ```", "a", WhitespaceAfterDelimiter(loc(1, 4)))
    value("```<\t\n    a\n  b\n  ```", "a\nb", WhitespaceAfterDelimiter(loc(1, 5)))
    value("``` >\n    a\n  ```", "    a", WhitespaceAfterDelimiter(loc(1, 4)))
  }

  "A triple-quoted block's formatter" should "follow the markers and a `;`, whitespace around it optional" in {
    def join(column: Int): Option[Formatting] =
      Some(Formatting(None, ::(Join(",", "join(\",\")", loc(1, column)), Nil), None))
    block("```; join(\",\")\n  a\n  ```") shouldBe Lexed(List(Scalar(Vector(Text("a")), quoted = true, join(6))), Nil)
    block("```<+;join(\",\")\n    a\n  b\n  ```") shouldBe
      Lexed(List(Scalar(Vector(Text("a b")), quoted = true, join(7))), Nil)
    block("```< ; join(\",\")\n    a\n  ```") shouldBe
      Lexed(List(Scalar(Vector(Text("a")), quoted = true, join(8))), Nil)
    lex("'''2 ;join(\",\")\n    a\n'''") shouldBe Lexed(List(Scalar(Vector(Text("  a")), quoted = true, join(7))), Nil)
    block("```<; join(\",\") \n    a\n  ```") shouldBe
      Lexed(List(Scalar(Vector(Text("a")), quoted = true, join(7))), List(WhitespaceAfterDelimiter(loc(1, 16))))
  }

  it should "take arguments as a directive does, reporting those it cannot, the block then taking no formatter" in {
    def errors(arguments: String): List[PsiError] = block(s"```; join$arguments\n  a\n  ```").errors
    def taken(arguments: String): Unit =
      withClue(arguments) {
        block(s"```; join$arguments\n  a\n  ```").read match {
          case List(Scalar(_, true, Some(_))) => ()
          case other => fail(other.toString)
        }
      }
    List("(`separator`: \",\")", "(\",\",)", "(\",\" , )", "(\"\\t\")", "('a\\'b\\\\c\\d')", "(-0)", "(12)", "(x)")
      .foreach(taken)
    errors("(x: 1)") shouldBe List(UnknownArgument(loc(1, 11), "x"), MissingArgument(loc(1, 6), "separator"))
    errors("()") shouldBe List(MissingArgument(loc(1, 6), "separator"))
    errors("(\",\", separator: \".\")") shouldBe List(DuplicateArgument(loc(1, 16), "separator"))
    errors("(separator: \",\", separator: \".\")") shouldBe List(DuplicateArgument(loc(1, 27), "separator"))
    errors("(\",\", \".\")") shouldBe List(ExtraArgument(loc(1, 16)))
    errors("(separator: \",\", \".\")") shouldBe List(PositionalAfterNamed(loc(1, 27)))
    errors("(\",\",,)") shouldBe List(EmptyElement(loc(1, 15)))
    errors("(,)") shouldBe List(EmptyElement(loc(1, 11)))
    errors("(`separator`)") shouldBe List(BacktickedValue(loc(1, 11)))
    errors("(`a\\qb`: 1)") shouldBe
      List(InvalidEscape(loc(1, 13), "\\q"), UnknownArgument(loc(1, 11), "ab"), MissingArgument(loc(1, 6), "separator"))
    errors("(`a\\`b`: 1)") shouldBe
      List(UnknownArgument(loc(1, 11), "a`b"), MissingArgument(loc(1, 6), "separator"))
    errors("(`a") shouldBe List(InvalidFormatter(loc(1, 11)))
    errors("(separator = \",\")") shouldBe List(EqualsInArgument(loc(1, 21)))
    errors("(separator:\",\")") shouldBe List(ColonWithoutSpace(loc(1, 20)))
    errors("(\"a\\qb\")") shouldBe List(InvalidEscape(loc(1, 13), "\\q"))
    errors("(\"a\\") shouldBe List(InvalidEscape(loc(1, 13), "\\"), InvalidFormatter(loc(1, 11)))
    errors("(\"{#y}\")") shouldBe List(CallInArgument(loc(1, 12)))
    errors("('a)") shouldBe List(InvalidFormatter(loc(1, 11)))
    errors("(01)") shouldBe List(InvalidFormatter(loc(1, 12)))
    errors("(-)") shouldBe List(InvalidFormatter(loc(1, 12)))
    errors("(") shouldBe List(InvalidFormatter(loc(1, 11)))
    errors("(x: )") shouldBe List(InvalidFormatter(loc(1, 14)))
    errors("(x: 1 2)") shouldBe List(InvalidFormatter(loc(1, 16)))
  }

  it should "be read as a substitution's is, the block taking none when it is wrong, its markers applied" in {
    value("```<;\n    a\n  ```", "a", InvalidFormatter(loc(1, 6)))
    value("```<; \n    a\n  ```", "a", InvalidFormatter(loc(1, 7)))
    value("```; nope\n  a\n  ```", "a", UnknownTransformer(loc(1, 6), "nope"))
    value("```; join\n  a\n  ```", "a", MissingArgument(loc(1, 6), "separator"))
    value("```; join(\",\") ; join(\",\")\n  a\n  ```", "a", SemicolonInChain(loc(1, 16)))
    value("```; join(\",\") x\n  a\n  ```", "a", InvalidFormatter(loc(1, 16)))
    value("```; join(\",\")}\n  a\n  ```", "a", InvalidFormatter(loc(1, 15)))
    value("```; join(\"{$a}\")\n  a\n  ```", "a", SubstitutionInArgument(loc(1, 12)))
    value("```+; join(\",\") ~> \n  a\n  b\n  ```", "a b", InvalidFormatter(loc(1, 20)))
  }

  it should "report a line break of another kind after the delimiter, and leave it out of the marker" in
    value("```<\u2028\n  a\n  ```", "a", ForeignLineBreak(loc(1, 5), '\u2028'))

  it should "report indents of which neither is a prefix of the other" in {
    value("```\n  a\n\tb\n  ```", "  a\n\tb", InconsistentIndent(loc(3, 1)))
    value("```\n  a\n    b\n  \tc\n  ```", "a\n  b\n\tc", InconsistentIndent(loc(4, 3)))
    value("```\n    a\n  b\n  ```", "  a\nb")
  }

  it should "keep quotes short of a run of three" in
    value("```\n  say \"hi\" \"\"\n  a\"\"\"\"", "say \"hi\" \"\"\na\"")

  it should "hold substitutions and escapes" in {
    block("```\n  {$a}\n  x{$b} \\\"\"\" ${c} \\{$d\n  ```") shouldBe
      Lexed(List(quoted(ref(at("a"), 2, 3), Text("\nx"), ref(at("b"), 3, 4), Text(" \"\"\" ${c} {$d"))), Nil)
  }

  it should "report an escape outside the set, and a lone CR" in
    value("```\n  a\\qb\rc\\\n  ```", "abc", InvalidEscape(loc(2, 4), "\\q"), LoneCarriageReturn(loc(2, 7)),
      InvalidEscape(loc(2, 9), "\\"))

  it should "be followed by the next token" in {
    block("```\n  a\n  ``` b") shouldBe Lexed(List(quoted(Text("a")), plain("b")), Nil)
  }

  it should "end the source when it is not closed" in {
    block("x ```\n  a\n") shouldBe Lexed(List(plain("x")), List(UnterminatedString(loc(1, 3), "\"\"\"")))
    block("```") shouldBe Lexed(Nil, List(UnterminatedString(loc(1, 1), "\"\"\"")))
    block("```<") shouldBe Lexed(Nil, List(UnterminatedString(loc(1, 1), "\"\"\"")))
    block("```\n  {$`a\n```") shouldBe Lexed(Nil, List(UnterminatedName(loc(2, 5))))
  }

  "A raw triple-quoted string" should "take the layout of a double-quoted one, and the escapes of '…'" in {
    lex("'''\n  it's\n  a''''") shouldBe Lexed(List(quoted(Text("it's\na'"))), Nil)
    lex("'''\n  {$x} \\d\\\\ \\''' \\t\n  \"\"\"\n  '''") shouldBe
      Lexed(List(quoted(Text("{$x} \\d\\ ''' \\t\n\"\"\""))), Nil)
    lex("'''+\n  a\n  b\rc\n  '''") shouldBe Lexed(List(quoted(Text("a bc"))), List(LoneCarriageReturn(loc(3, 4))))
  }

  it should "end the source when it is not closed" in {
    lex("'''a b") shouldBe
      Lexed(Nil, List(TransformerAmongMarkers(loc(1, 4)), UnterminatedString(loc(1, 1), "'''")))
    lex("'''\n  a") shouldBe Lexed(Nil, List(UnterminatedString(loc(1, 1), "'''")))
  }

  "An unquoted scalar" should "run to whitespace, a comma, a closing brace or bracket" in {
    lex("a\tb,c}d]e\nf{g[h") shouldBe
      Lexed(
        List(plain("a"), plain("b"), Comma, plain("c"), RightBrace, plain("d"), RightBracket, plain("e"), Newline,
          plain("f{g[h")),
        Nil)
  }

  it should "report quotes inside it and keep them" in {
    lex("abc\"def\" a`b") shouldBe
      Lexed(List(plain("abc\"def\""), plain("a`b")),
        List(QuoteInUnquotedScalar(loc(1, 4)), QuoteInUnquotedScalar(loc(1, 8)), QuoteInUnquotedScalar(loc(1, 11))))
  }

  it should "hold substitutions" in {
    lex("jdbc:$host/db $a $?b $x a\\b") shouldBe
      Lexed(
        List(
          scalar(Text("jdbc:"), ref(at("host"), 1, 6), Text("/db")),
          scalar(ref(at("a"), 1, 15)),
          scalar(Reference(Path(at("b")), optional = true, loc(1, 18))),
          scalar(ref(at("x"), 1, 22)),
          plain("a\\b")
        ),
        Nil
      )
  }

  "A substitution outside quotes" should "take a path as all it can, and stop before anything else" in {
    lex("$a $?b x$a.b[0].c-d/e $a. $a[x] $a[07] $`odd key`.y $a.`b c` $a[-1].b $a[-0]") shouldBe
      Lexed(
        List(
          scalar(ref(at("a"), 1, 1)),
          scalar(Reference(Path(at("b")), optional = true, loc(1, 4))),
          scalar(Text("x"), ref(Id.Key("c-d", Id.Index(0, Id.Key("b", at("a")))), 1, 9), Text("/e")),
          scalar(ref(at("a"), 1, 23), Text(".")),
          // an index that is none is text, up to the `]` that ends the scalar, as it ends any unquoted one
          scalar(ref(at("a"), 1, 27), Text("[x")),
          RightBracket,
          scalar(ref(at("a"), 1, 33), Text("[07")),
          RightBracket,
          scalar(ref(Id.Key("y", at("odd key")), 1, 40)),
          scalar(ref(Id.Key("b c", at("a")), 1, 53)),
          // an index from the end, as one from 0; `-0` is none
          scalar(ref(Id.Key("b", Id.Index(-1, at("a"))), 1, 62)),
          scalar(ref(at("a"), 1, 71), Text("[-0")),
          RightBracket
        ),
        Nil
      )
  }

  it should "end the source with a key in backticks never closed" in {
    lex("$`a").errors shouldBe List(UnterminatedName(loc(1, 2)))
    lex("$a.`b").errors shouldBe List(UnterminatedName(loc(1, 4)))
  }

  "A '$' outside quotes that opens no substitution" should "be reported, and read as text" in {
    lex("a$ $ $?1 5$,") shouldBe
      Lexed(
        List(plain("a$"), plain("$"), plain("$?1"), plain("5$"), Comma),
        List(StrayDollar(loc(1, 2)), StrayDollar(loc(1, 4)), StrayDollar(loc(1, 6)), StrayDollar(loc(1, 11)))
      )
    // in quotes and in a raw string, a '$' is text, as it always was
    lex("\"$a\" '$a'") shouldBe Lexed(List(quoted(Text("$a")), quoted(Text("$a"))), Nil)
  }

  "A substitution in quotes" should "take a path as Id.path renders one" in {
    lex(
      "\"{$x.y[7].z}\" \"{$a[0][1]}\" \"{$server.`odd key`[0]}\" \"{$ключ[2147483647]}\" \"{$a[-1]}\" \"{$b[-2147483647][-10]}\"") shouldBe
      Lexed(
        List(
          quoted(ref(Id.Key("z", Id.Index(7, Id.Key("y", at("x")))), 1, 2)),
          quoted(ref(Id.Index(1, Id.Index(0, at("a"))), 1, 16)),
          quoted(ref(Id.Index(0, Id.Key("odd key", at("server"))), 1, 29)),
          quoted(ref(Id.Index(Int.MaxValue, at("ключ")), 1, 54)),
          quoted(ref(Id.Index(-1, at("a")), 1, 76)),
          quoted(ref(Id.Index(-10, Id.Index(-Int.MaxValue, at("b"))), 1, 87))
        ),
        Nil
      )
  }

  it should "be reported at its start when its path cannot be read, and skipped up to its `}`" in {
    val broken =
      List(
        "",
        "[0]",
        "a.",
        "a[]",
        "a[07]",
        "a[-0]",
        "a[-01]",
        "a[-]",
        "a[--1]",
        "a[-2147483648]",
        "a[1x]",
        "a[0",
        "a[12345678901]",
        "a[2147483648]",
        "-a",
        "a^b"
      )
    broken.foreach { written =>
      withClue(written) {
        lex("\"{$" + written + "}x\" y") shouldBe
          Lexed(List(quoted(Text("x")), plain("y")), List(InvalidSubstitution(loc(1, 2))))
      }
    }
  }

  it should "report whitespace inside it where it stands" in {
    lex("\"{$ a}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(WhitespaceInSubstitution(loc(1, 4))))
    lex("\"{$a b}c\"") shouldBe Lexed(List(quoted(Text("c"))), List(WhitespaceInSubstitution(loc(1, 5))))
  }

  it should "leave a lone CR inside it to be reported as one" in {
    lex("$a\rb x") shouldBe
      Lexed(List(scalar(ref(at("a"), 1, 1)), plain("b"), plain("x")), List(LoneCarriageReturn(loc(1, 3))))
    lex("\"{$a\rb}\"") shouldBe
      Lexed(List(quoted(Text("b}"))), List(InvalidSubstitution(loc(1, 2)), LoneCarriageReturn(loc(1, 5))))
  }

  it should "be skipped no further than the string around it" in {
    lex("\"{$a b\" c") shouldBe Lexed(List(quoted(), plain("c")), List(WhitespaceInSubstitution(loc(1, 5))))
    lex("\"{$a\" b") shouldBe Lexed(List(quoted(), plain("b")), List(InvalidSubstitution(loc(1, 2))))
    lex("\"{$a") shouldBe Lexed(Nil, List(InvalidSubstitution(loc(1, 2)), UnterminatedString(loc(1, 1), "\"")))
  }

  it should "end the source with an unterminated backticked segment" in {
    lex("a \"{$`b") shouldBe Lexed(List(plain("a")), List(UnterminatedName(loc(1, 6))))
    lex("\"{$a.`b\"") shouldBe Lexed(Nil, List(UnterminatedName(loc(1, 6))))
  }

  "Braces outside quotes" should "be reported, and read as text up to the `}` that closes them" in {
    lex("${a} x${b.c}y f{$e}.g h{#i(n: \"}\", 1)} ${h; join(\", \")} j{x ${k") shouldBe
      Lexed(
        List(
          plain("${a}"),
          plain("x${b.c}y"),
          plain("f{$e}.g"),
          plain("h{#i(n: \"}\", 1)}"),
          plain("${h; join(\", \")}"),
          plain("j{x"),
          plain("${k")),
        List(
          BracedSubstitution(loc(1, 1)),
          BracedSubstitution(loc(1, 7)),
          BracesOutsideQuotes(loc(1, 16), "{$"),
          BracesOutsideQuotes(loc(1, 24), "{#"),
          BracedSubstitution(loc(1, 40)),
          BracedSubstitution(loc(1, 61))
        )
      )
    key("${a*}") shouldBe Lexed(List(plain("${a*}")), List(BracedSubstitution(loc(1, 1))))
  }

  "A call in quotes with a formatter" should "be read with it, its arguments by their own rules" in {
    val read = tokens("\"{#d(1); join(\"}\")}x\"", ValueMode).read.map(_.kind)
    read match {
      case List(Scalar(Vector(Calling(call, Some(formatting @ Formatting(None, (join: Join) :: Nil, None))), Text("x")),
            true,
            _)) =>
        (call.name, call.location, join.separator, join.call) shouldBe (("d", loc(1, 2), "}", "join(\"}\")"))
        Token.written(Vector(Calling(call, Some(formatting))), quoted = true) shouldBe "{#d(…); join(\"}\")}"
        Token.written(Vector(Gave(call, AST.Null(None, loc(1, 1)), formatting)), quoted = true) shouldBe
          "{#d(…); join(\"}\")}"
      case other => fail(other.toString)
    }
  }

  "A call in quotes" should "be read with its arguments, up to its `}`" in {
    lex("\"{#d}{#`e f`(1, n: '}')}\"") shouldBe
      Lexed(
        List(
          quoted(
            Calling(AST.Call("d", Vector.empty, loc(1, 2))),
            Calling(
              AST.Call(
                "e f",
                Vector(
                  AST.Argument(None, AST.Scalar("1", None, loc(1, 14)), loc(1, 14)),
                  AST.Argument(Some("n"), AST.Scalar("}", None, loc(1, 20)), loc(1, 17))),
                loc(1,
                  6)))
          )),
        Nil
      )
  }

  it should "be reported where it cannot be read, and skipped up to its `}`" in {
    lex("\"{#}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(MissingDirectiveName(loc(1, 3))))
    lex("\"{#d*}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(MarkedInString(loc(1, 2))))
    lex("\"{#d*; }x\"") shouldBe Lexed(List(quoted(Text("x"))), List(FormattedInjection(loc(1, 2))))
    lex("\"{#d;}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(InvalidFormatter(loc(1, 6))))
    lex("\"{#d ~> f}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(ArrowBeforeFormatter(loc(1, 6))))
    lex("\"{#d; f('}\\'', \"\\\"}\")}x\"") shouldBe
      Lexed(List(quoted(Text("x"))), List(UnknownTransformer(loc(1, 7), "f")))
    lex("\"{#d; 1f('}\\'')}y\"") shouldBe Lexed(List(quoted(Text("y"))), List(InvalidFormatter(loc(1, 7))))
    lex("\"{#d; join('}") shouldBe
      Lexed(Nil, List(InvalidFormatter(loc(1, 12)), UnterminatedString(loc(1, 1), "\"")))
    lex("\"{#d x}y\"") shouldBe Lexed(List(quoted(Text("y"))), List(InvalidCall(loc(1, 5))))
    lex("\"{#d (1)}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(DetachedArguments(loc(1, 6))))
    lex("\"{#d(a: 1, a: 2)}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(DuplicateArgument(loc(1, 12), "a")))
    lex("\"{#d(a: 1, 2)}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(PositionalAfterNamed(loc(1, 12))))
    lex("\"{#d(1,,2)}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(EmptyElement(loc(1, 8))))
    lex("\"{#d(a: $b*)}x\"") shouldBe Lexed(List(quoted(Text("x"))), List(InjectedArgument(loc(1, 9))))
    lex("\"{#d(1\" y") shouldBe Lexed(List(quoted(), plain("y")), List(InvalidCall(loc(1, 5))))
    lex("\"\"\"\n  {#d(1}\n  \"\"\"") shouldBe Lexed(List(quoted()), List(InvalidCall(loc(2, 8))))
  }

  "spaced" should "say whether whitespace or a comment stands right before a token" in {
    tokens("a.b . c/**/.d", KeyMode).read.map(_.spaced) shouldBe List(false, false, false, true, true, true, false)
  }

  "A directive's arguments" should "end an unquoted scalar at a `)`, which is text elsewhere" in {
    val lexer = new Lexer(Source("s", "f(x) a)"), Transformers.builtIn, PsiLoader.DefaultDepthLimit)
    lexer.next(ValueMode).kind shouldBe plain("f(x)")
    lexer.inArguments = true
    lexer.next(ValueMode).kind shouldBe plain("a")
    lexer.next(ValueMode).kind shouldBe RightParen
    lexer.next(KeyMode).kind shouldBe End
  }

  "reset" should "come back to a mark, forgetting the tokens read and the errors found since" in {
    val lexer = new Lexer(Source("s", "a 1b\n\"x"), Transformers.builtIn, PsiLoader.DefaultDepthLimit)
    val mark = lexer.mark()
    lexer.next(KeyMode).kind shouldBe bare("a")
    lexer.next(KeyMode).kind shouldBe bare("1b")
    lexer.next(KeyMode).kind shouldBe Newline
    lexer.next(KeyMode).kind shouldBe End
    lexer.halted shouldBe true
    lexer.errors shouldBe List(InvalidKey(loc(1, 3), "1b"), UnterminatedString(loc(2, 1), "\""))
    lexer.reset(mark)
    lexer.halted shouldBe false
    lexer.errors shouldBe Nil
    lexer.next(ValueMode) shouldBe Token(plain("a"), loc(1, 1), startsLine = true, spaced = false)
  }

  "settle" should "keep the first errors and add one after them, going on from where the lexer stands" in {
    val lexer = new Lexer(Source("s", "1a 2b 3c d"), Transformers.builtIn, PsiLoader.DefaultDepthLimit)
    (1 to 3).foreach(_ => lexer.next(KeyMode))
    lexer.settle(1, Some(ExpectedColon(loc(1, 1), "'x'")))
    lexer.errors shouldBe List(InvalidKey(loc(1, 1), "1a"), ExpectedColon(loc(1, 1), "'x'"))
    lexer.settle(5, None)
    lexer.errors shouldBe List(InvalidKey(loc(1, 1), "1a"), ExpectedColon(loc(1, 1), "'x'"))
    lexer.next(KeyMode).kind shouldBe bare("d")
  }

  it should "keep a fatal error, and keep it last" in {
    val lexer = new Lexer(Source("s", "1a 2b \"x"), Transformers.builtIn, PsiLoader.DefaultDepthLimit)
    (1 to 3).foreach(_ => lexer.next(KeyMode))
    lexer.halted shouldBe true
    lexer.settle(1, Some(ExpectedColon(loc(1, 4), "'x'")))
    lexer.errors shouldBe
      List(InvalidKey(loc(1, 1), "1a"), ExpectedColon(loc(1, 4), "'x'"), UnterminatedString(loc(1, 7), "\""))
    lexer.settle(0, None)
    lexer.errors shouldBe List(UnterminatedString(loc(1, 7), "\""))
    lexer.halted shouldBe true
  }

  "A tag" should "be read bare or in backticks" in {
    lex("@duration 5s @`tag:yaml.org,2002:int` 1") shouldBe
      Lexed(List(Tag("duration"), plain("5s"), Tag("tag:yaml.org,2002:int"), plain("1")), Nil)
  }

  it should "be read in key mode too, at the start of a key only" in {
    key("@t a a@b") shouldBe Lexed(List(Tag("t"), bare("a"), bare("a@b")), List(InvalidKey(loc(1, 6), "a@b")))
  }

  it should "be reported without a name" in {
    lex("@ x @1") shouldBe
      Lexed(List(Tag(""), plain("x"), Tag(""), plain("1")), List(MissingTagName(loc(1, 1)), MissingTagName(loc(1, 5))))
  }

  it should "be reported as reserved after @-" in {
    lex("@-a x") shouldBe Lexed(List(Tag("a"), plain("x")), List(ReservedTagRemoval(loc(1, 1))))
  }

  it should "be reported with arguments" in {
    lex("@a(x) @`b`(") shouldBe
      Lexed(List(Tag("a"), plain("(x)"), Tag("b"), plain("(")), List(TagArguments(loc(1, 1)), TagArguments(loc(1, 7))))
  }

  it should "end the source when its backticks are not closed" in {
    lex("@`a") shouldBe Lexed(Nil, List(UnterminatedName(loc(1, 2))))
  }

  it should "be part of a scalar inside it" in {
    lex("admin@host") shouldBe Lexed(List(plain("admin@host")), Nil)
  }

  "A directive" should "be read in either mode, bare or in backticks" in {
    key("#include(file = \"x\")") shouldBe
      Lexed(List(Directive("include"), LeftParen, bare("file"), Equals, quoted(Text("x")), RightParen), Nil)
    lex("#`my.directive`(") shouldBe Lexed(List(Directive("my.directive"), plain("(")), Nil)
  }

  it should "be reported without a name" in {
    lex("# text") shouldBe Lexed(List(Directive(""), plain("text")), List(MissingDirectiveName(loc(1, 1))))
    key("#-x") shouldBe
      Lexed(List(Directive(""), bare("-x")), List(MissingDirectiveName(loc(1, 1)), InvalidKey(loc(1, 2), "-x")))
  }

  it should "end the source when its backticks are not closed" in {
    key("#`a") shouldBe Lexed(Nil, List(UnterminatedName(loc(1, 2))))
  }

  "Id.path" should "lex in key mode to a single key with the same name, whatever the name" in
    forAll { (name: String) =>
      key(Id.Key(name, Id.Root).path) shouldBe
        Lexed(List(Name(name, quoted = !Id.isSafeKey(name))), Nil)
    }
}
