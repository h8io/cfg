package h8io.cfg.impl.psi

import h8io.cfg.Id
import h8io.cfg.impl.psi.AST.*
import h8io.cfg.impl.psi.Token.{Calling, Reference, Text}
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

class ParserTest extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks {
  private def parse(text: String): Result[Document] = Parser.parse(Source("s", text))

  /** The statements of a source that parses with no error. */
  private def statements(text: String): Vector[Statement] = {
    val parsed = parse(text)
    parsed.errors shouldBe Nil
    parsed.value.statements
  }

  /** The errors of a source, whatever the parser made of the rest. */
  private def errors(text: String): List[PsiError] = parse(text).errors

  private def loc(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  private def k(name: String, line: Int, column: Int): Key = Key(name, loc(line, column))

  private def field(key: Key, value: Value): Field = Field(::(key, Nil), Operator.Merge, value, None)

  private def str(value: String, line: Int, column: Int, tag: Option[String] = None): Scalar =
    Scalar(value, tag, loc(line, column))

  "parse" should "read an empty source, and one of blank lines and comments, as no statement" in {
    statements("") shouldBe Vector.empty
    statements("\n// c\n\n/* d */\n") shouldBe Vector.empty
  }

  it should "read a field with `:` as a merge and with `:=` as a replacement" in {
    statements("a: 1\nb := 2") shouldBe
      Vector(field(k("a", 1, 1), str("1", 1, 4)), Field(::(k("b", 2, 1), Nil), Operator.Replace, str("2", 2, 6), None))
  }

  it should "split a dotted key into its keys, a backticked one indivisible" in {
    statements("a.`b.c`.d: x") shouldBe
      Vector(Field(::(k("a", 1, 1), List(k("b.c", 1, 3), k("d", 1, 9))), Operator.Merge, str("x", 1, 12), None))
  }

  it should "read the block form as a merge with a block, as `key: { … }` is" in {
    statements("a { b: 1 }\nc: {}\nd := { }\ne{}") shouldBe
      Vector(
        field(k("a", 1, 1), Block(Vector(field(k("b", 1, 5), str("1", 1, 8))), None, loc(1, 3))),
        field(k("c", 2, 1), Block(Vector.empty, None, loc(2, 4))),
        Field(::(k("d", 3, 1), Nil), Operator.Replace, Block(Vector.empty, None, loc(3, 6)), None),
        field(k("e", 4, 1), Block(Vector.empty, None, loc(4, 2)))
      )
  }

  it should "read sequences of any values, newlines after the opening bracket and before the closing one no element" in {
    statements("a: [1, \"two\", [], {x: 4}]\nb: [\n  1\n  2,\n]") shouldBe
      Vector(
        field(
          k("a", 1, 1),
          Sequence(
            Vector(
              Element(str("1", 1, 5), None),
              Element(str("two", 1, 8), None),
              Element(Sequence(Vector.empty, None, loc(1, 15)), None),
              Element(Block(Vector(field(k("x", 1, 20), str("4", 1, 23))), None, loc(1, 19)), None)
            ),
            None,
            loc(1, 4)
          )
        ),
        field(
          k("b", 2, 1),
          Sequence(Vector(Element(str("1", 3, 3), None), Element(str("2", 4, 3), None)), None, loc(2, 4)))
      )
  }

  it should "take a run of newlines with one `,` among them as one separator, wherever the `,` stands" in {
    statements("a: 1\n\n, b: 2") shouldBe
      Vector(field(k("a", 1, 1), str("1", 1, 4)), field(k("b", 3, 3), str("2", 3, 6)))
    val below = Vector(field(k("a", 1, 1), str("1", 1, 4)), field(k("b", 3, 1), str("2", 3, 4)))
    statements("a: 1,\n\nb: 2") shouldBe below
    statements("a: 1\n,\nb: 2,\n") shouldBe below
    statements("a: 1, b: 2") shouldBe Vector(field(k("a", 1, 1), str("1", 1, 4)), field(k("b", 1, 7), str("2", 1, 10)))
  }

  it should "read a tag on any value" in {
    statements("a: @x 1\nb: @m {}\nc: @s [@e 1]\nd: @n null") shouldBe
      Vector(
        field(k("a", 1, 1), str("1", 1, 7, Some("x"))),
        field(k("b", 2, 1), Block(Vector.empty, Some("m"), loc(2, 7))),
        field(k("c", 3, 1), Sequence(Vector(Element(str("1", 3, 11, Some("e")), None)), Some("s"), loc(3, 7))),
        field(k("d", 4, 1), Null(Some("n"), loc(4, 7)))
      )
  }

  it should "report a second tag on one value, the same one written twice included" in {
    errors("a: @x @y 1") shouldBe List(SecondTag(loc(1, 7)))
    errors("a: @x @x 1") shouldBe List(SecondTag(loc(1, 7)))
    errors("a: [@x @y 1, @z 2]") shouldBe List(SecondTag(loc(1, 8)))
    errors("a: @x\n  @y 1") shouldBe List(SecondTag(loc(2, 3)))
    errors("a: @x\n  @y\n    1") shouldBe List(SecondTag(loc(2, 3)))
    errors("a:\n  - @x @y 1") shouldBe List(SecondTag(loc(2, 8)))
    (SecondTag(loc(1, 7)).message, SecondTag(loc(1, 7)).hint) shouldBe
      (("a second tag on one value, which takes at most one", Some("keep one of the tags")))
  }

  it should "read an unquoted null as null in value position only" in {
    statements("a: null\nb: \"null\"\nc: 'null'\nnull: nullx") shouldBe
      Vector(
        field(k("a", 1, 1), Null(None, loc(1, 4))),
        field(k("b", 2, 1), str("null", 2, 4)),
        field(k("c", 3, 1), str("null", 3, 4)),
        field(k("null", 4, 1), str("nullx", 4, 7))
      )
  }

  it should "read scalars of every kind" in {
    statements("a: \"x y\"\nb: 'z'\nc: \"\"\"\n  t\n  \"\"\"\nd: \"\"") shouldBe
      Vector(
        field(k("a", 1, 1), str("x y", 1, 4)),
        field(k("b", 2, 1), str("z", 2, 4)),
        field(k("c", 3, 1), str("t", 3, 4)),
        field(k("d", 6, 1), str("", 6, 4))
      )
  }

  it should "keep a doc comment before an injection or a call that a block opened by indentation starts with" in {
    statements("a:\n  /** d */\n  $m*\n  y: 2") shouldBe
      Vector(
        field(
          k("a", 1, 1),
          Block(
            Vector(InjectionStatement(Id.Key("m", Id.Root), optional = false, loc(3, 3), Some(" d ")),
              field(k("y", 4, 3), str("2", 4, 6))),
            None,
            loc(3, 3))
        ))
  }

  it should "keep the doc comment before each of two or more injections alone in a block opened by indentation" in {
    statements("a:\n  /** d */\n  $m*\n  $n*") shouldBe
      Vector(
        field(
          k("a", 1, 1),
          Block(
            Vector(
              InjectionStatement(Id.Key("m", Id.Root), optional = false, loc(3, 3), Some(" d ")),
              InjectionStatement(Id.Key("n", Id.Root), optional = false, loc(4, 3), None)),
            None,
            loc(3, 3)
          )
        ))
  }

  "A marked substitution" should "be named with its '*' where it is found out of place" in {
    errors("a: [1 $b*]") shouldBe List(MissingSeparator(loc(1, 7), "'$" + "b*'"))
  }

  "A substitution in brackets" should "be one element with the tag written before it, and inject marked" in {
    statements("a: [@t $b]") match {
      case Vector(Field(_, _, Sequence(Vector(Element(substitution: Substitution, None, Put.Whole)), _, _), _)) =>
        substitution.tag shouldBe Some("t")
      case other => fail(other.toString)
    }
    statements("a: [$b*]") match {
      case Vector(Field(_, _, Sequence(Vector(Element(substitution: Substitution, None, Put.Elements)), _, _), _)) =>
        substitution.tag shouldBe None
      case other => fail(other.toString)
    }
  }

  "A doc comment" should "keep a doc comment on the field or element it stands before" in {
    statements("/** f */ a: [/** e */ 1]\n/** g */\n\nb { /** h */\n c: 2 }") shouldBe
      Vector(
        Field(
          ::(k("a", 1, 10), Nil),
          Operator.Merge,
          Sequence(Vector(Element(str("1", 1, 23), Some(" e "))), None, loc(1, 13)),
          Some(" f ")),
        Field(
          ::(k("b", 4, 1), Nil),
          Operator.Merge,
          Block(
            Vector(Field(::(k("c", 5, 2), Nil), Operator.Merge, str("2", 5, 5), Some(" h "))), None, loc(4, 3)),
          Some(" g "))
      )
  }

  it should "go on past the lexer's errors, and report them" in {
    parse("a:b\n1a: x") shouldBe
      Result(
        Document(Vector(field(k("a", 1, 1), str("b", 1, 3)), field(k("1a", 2, 1), str("x", 2, 5)))),
        List(ColonWithoutSpace(loc(1, 2)), InvalidKey(loc(2, 1), "1a")))
  }

  it should "report an error of its own among the lexer's, in the order found" in {
    errors("1a: x\nb = 2\nc d") shouldBe
      List(InvalidKey(loc(1, 1), "1a"), ExpectedColon(loc(2, 3), "'='"), ExpectedColon(loc(3, 3), "'d'"))
  }

  "An empty element" should "be reported at the `,` with nothing before it" in {
    errors("a: [x,,y]") shouldBe List(EmptyElement(loc(1, 7)))
    errors("a: [, x]") shouldBe List(EmptyElement(loc(1, 5)))
    errors("a: [x,\n,y]") shouldBe List(EmptyElement(loc(2, 1)))
    errors(", a: 1") shouldBe List(EmptyElement(loc(1, 1)))
    errors("a: 1,, b: 2") shouldBe List(EmptyElement(loc(1, 6)))
    errors("a { , }") shouldBe List(EmptyElement(loc(1, 5)))
  }

  "A bracket" should "be reported where it is opened when the source ends first" in {
    errors("a { b: 1") shouldBe List(UnclosedBracket(loc(1, 3), '{'))
    errors("a: [1,\n") shouldBe List(UnclosedBracket(loc(1, 4), '['))
  }

  it should "be reported where it closes nothing, or the wrong bracket" in {
    errors("a: 1\n}") shouldBe List(UnmatchedBracket(loc(2, 1), '}', fatal = false))
    errors("]") shouldBe List(UnmatchedBracket(loc(1, 1), ']', fatal = false))
    errors("a: [1}") shouldBe List(UnmatchedBracket(loc(1, 6), '}', fatal = true))
    errors("a { ] }") shouldBe List(UnmatchedBracket(loc(1, 5), ']', fatal = true))
  }

  "A doc comment" should "be reported anywhere but before a field or an element" in {
    errors("a: 1 /** d */\nb: 2") shouldBe List(MisplacedDocComment(loc(1, 6)))
    errors("a: 1\n/** d */") shouldBe List(MisplacedDocComment(loc(2, 1)))
    errors("/** d */ /** e */ a: 1") shouldBe List(MisplacedDocComment(loc(1, 1)))
    errors("/** d */, a: 1") shouldBe List(MisplacedDocComment(loc(1, 1)), EmptyElement(loc(1, 9)))
    errors("a { /** d */ }") shouldBe List(MisplacedDocComment(loc(1, 5)))
    errors("a: [1, /** d */\n]") shouldBe List(MisplacedDocComment(loc(1, 8)))
    errors("a /** d */: 1") shouldBe List(MisplacedDocComment(loc(1, 3)))
    errors("a: /** d */ 1") shouldBe List(MisplacedDocComment(loc(1, 4)))
    errors("a: @t /** d */ 1") shouldBe List(MisplacedDocComment(loc(1, 7)))
  }

  "A key" should "be reported missing where a field starts with something else" in {
    errors(": 1") shouldBe List(ExpectedKey(loc(1, 1), "':'"))
    errors("{ a: 1 }") shouldBe List(ExpectedKey(loc(1, 1), "'{'"))
    errors("a: 1\n= 2") shouldBe List(ExpectedKey(loc(2, 1), "'='"))
  }

  it should "be reported missing after a dot" in {
    errors("a.: 1") shouldBe List(ExpectedKey(loc(1, 3), "':'"))
    errors("a.\nb: 1") shouldBe List(ExpectedKey(loc(1, 3), "a line break"))
    errors("a.@t: 1") shouldBe List(ExpectedKey(loc(1, 3), "'@t'"))
  }

  it should "be reported in double or single quotes, which are for values" in {
    errors("\"a\": 1") shouldBe List(QuotedKey(loc(1, 1), "a"))
    errors("'a': 1") shouldBe List(QuotedKey(loc(1, 1), "a"))
    errors("a.\"b\": 1") shouldBe List(QuotedKey(loc(1, 3), "b"))
  }

  it should "be reported after a tag, which goes after the `:`" in {
    errors("@t a: 1") shouldBe List(TagBeforeKey(loc(1, 1)))
  }

  "A dot of a key" should "be reported with whitespace or a comment on either side" in {
    errors("a .b: 1") shouldBe List(SpaceAroundDot(loc(1, 3)))
    errors("a. b: 1") shouldBe List(SpaceAroundDot(loc(1, 2)))
    errors("a/**/.b: 1") shouldBe List(SpaceAroundDot(loc(1, 6)))
    errors("a.b./**/c: 1") shouldBe List(SpaceAroundDot(loc(1, 4)))
  }

  "A field" should "be reported when its key is followed by neither a dot, `:`, `:=` nor `{`" in {
    errors("a = 1") shouldBe List(ExpectedColon(loc(1, 3), "'='"))
    errors("a") shouldBe List(ExpectedColon(loc(1, 2), "the end of the source"))
    errors("a\n\nb: 1") shouldBe List(ExpectedColon(loc(1, 2), "a line break"))
    errors("a b: 1") shouldBe List(ExpectedColon(loc(1, 3), "'b'"))
  }

  it should "be reported with its `{` on a line after the key" in {
    errors("a\n{ b: 1 }") shouldBe List(BraceOnNextLine(loc(2, 1)))
    errors("a.b\n\n  {}") shouldBe List(BraceOnNextLine(loc(3, 3)))
  }

  it should "be reported with a tag between its key and its value" in {
    errors("a @t { b: 1 }") shouldBe List(TagAfterKey(loc(1, 3)))
    errors("a @t: 1") shouldBe List(TagAfterKey(loc(1, 3)))
  }

  "A value" should "be reported missing" in {
    errors("a:") shouldBe List(MissingValue(loc(1, 3), "the end of the source"))
    errors("a: , b: 1") shouldBe List(MissingValue(loc(1, 4), "','"))
    errors("a { b: }") shouldBe List(MissingValue(loc(1, 8), "'}'"))
    errors("a: ]") shouldBe List(MissingValue(loc(1, 4), "']'"), UnmatchedBracket(loc(1, 4), ']', fatal = false))
    errors("a: @t") shouldBe List(MissingValue(loc(1, 6), "the end of the source"))
    errors("a: [@t]") shouldBe List(MissingValue(loc(1, 7), "']'"))
  }

  it should "be reported missing at the end of the line of its `:` or tag when nothing is indented deeper below" in {
    errors("a:\n") shouldBe List(NothingIndented(loc(1, 3)))
    errors("a { b:\n\n}") shouldBe List(NothingIndented(loc(1, 7)))
    errors("a: @t\n, b: 1") shouldBe List(NothingIndented(loc(1, 6)))
    errors("a:\nb: 5") shouldBe List(NothingIndented(loc(1, 3)))
    errors("a { b:\n  c: 1 }") shouldBe Nil
    errors("a {\n  b:\n  c: 1\n}") shouldBe List(NothingIndented(loc(2, 5)))
  }

  it should "be read on a line after its `:`, `:=` or tag, indented deeper" in {
    statements("a :=\n\n  [1]") shouldBe
      Vector(Field(::(k("a", 1, 1), Nil), Operator.Replace,
        Sequence(Vector(Element(str("1", 3, 4), None)), None, loc(3, 3)), None))
    statements("a: @s\n  x") shouldBe Vector(field(k("a", 1, 1), str("x", 2, 3, Some("s"))))
    errors("a:\n  `x`") shouldBe List(BacktickedValue(loc(2, 3)))
    // inside brackets indentation means nothing, and a value goes on the line of its tag
    errors("a: [\n  @t\n  1]") shouldBe List(ValueOnNextLine(loc(3, 3)))
  }

  it should "be reported in backticks, which are for names" in {
    errors("a: `x`") shouldBe List(BacktickedValue(loc(1, 4)))
  }

  "A separator" should "be reported missing between two fields on a line, a field starting as in a block" in {
    // with no whitespace after its `:` a word is no field, but a second word of the value
    errors("a: 1 x:y") shouldBe List(SpaceInValue(loc(1, 6), "x:y"))
    errors("a: 1 b: 2") shouldBe List(MissingSeparator(loc(1, 6), "'b:'"))
    errors("a: 1 b := 2") shouldBe List(MissingSeparator(loc(1, 6), "'b'"))
    errors("a: 1 b.c: 2") shouldBe List(MissingSeparator(loc(1, 6), "'b.c:'"))
    errors("a: 1 b { }") shouldBe List(MissingSeparator(loc(1, 6), "'b'"))
    errors("a { x: 1 } b: 2") shouldBe List(MissingSeparator(loc(1, 12), "'b:'"))
    errors("a: x `b`: 2") shouldBe List(MissingSeparator(loc(1, 6), "'b'"))
  }

  it should "be reported missing after a value that is not an unquoted scalar" in {
    errors("a: \"x\" y") shouldBe List(MissingSeparator(loc(1, 8), "'y'"))
    errors("a: \"x\" \"y\"") shouldBe List(MissingSeparator(loc(1, 8), "a quoted string \"y\""))
    errors("a: {} y") shouldBe List(MissingSeparator(loc(1, 7), "'y'"))
    errors("a: [] [") shouldBe List(MissingSeparator(loc(1, 7), "'['"), UnclosedBracket(loc(1, 7), '['))
  }

  it should "be reported missing between two elements, whitespace never separating" in {
    errors("a: [x y]") shouldBe List(MissingSeparator(loc(1, 7), "'y'"))
    errors("a: [x `y`]") shouldBe List(MissingSeparator(loc(1, 7), "'y'"))
    errors("a: [{} {}]") shouldBe List(MissingSeparator(loc(1, 8), "'{'"))
  }

  "A second word after an unquoted scalar" should "be reported as a value to quote" in {
    errors("a: foo bar") shouldBe List(SpaceInValue(loc(1, 8), "bar"))
    errors("a: foo bar baz") shouldBe List(SpaceInValue(loc(1, 8), "bar"))
    errors("a: foo \"bar\"") shouldBe List(SpaceInValue(loc(1, 8), "bar"))
  }

  it should "not be reported as a key the lexer cannot read, nor as a `:` with no space after it" in {
    errors("a: foo bar!") shouldBe List(SpaceInValue(loc(1, 8), "bar!"))
    errors("a: foo :x") shouldBe List(SpaceInValue(loc(1, 8), ":x"))
  }

  it should "keep the lexer's errors before it, and in it when it reads the same in either mode" in {
    errors("a: foo\u200Bbar") shouldBe List(InvisibleCharacter(loc(1, 7), '\u200B'), SpaceInValue(loc(1, 8), "bar"))
    errors("a: foo */ bar") shouldBe List(StrayCommentEnd(loc(1, 8)), SpaceInValue(loc(1, 11), "bar"))
    errors("a: foo \"b\u200Bc\"") shouldBe List(InvisibleCharacter(loc(1, 10), '\u200B'), SpaceInValue(loc(1, 8), "bc"))
  }

  it should "keep the errors of reading it as a value, a fatal one included" in {
    errors("a: x\u200B$b") shouldBe List(InvisibleCharacter(loc(1, 5), '\u200B'), JoinedValues(loc(1, 6)))
    errors("a: foo bar!\"baz\"") shouldBe
      List(QuoteInUnquotedScalar(loc(1, 12)), QuoteInUnquotedScalar(loc(1, 16)), SpaceInValue(loc(1, 8), "bar!\"baz\""))
    errors("a: x $foo.`bar") shouldBe List(UnterminatedName(loc(1, 11)))
  }

  "A second element on a line" should "keep the lexer's errors before it and in it" in {
    errors("a: [foo\u200Bbar]") shouldBe
      List(InvisibleCharacter(loc(1, 8), '\u200B'), MissingSeparator(loc(1, 9), "'bar'"))
    errors("a: [x b\"c]") shouldBe List(QuoteInUnquotedScalar(loc(1, 8)), MissingSeparator(loc(1, 7), "'b\"c'"))
  }

  private def at(key: String): Id.Key = Id.Key(key, Id.Root)

  private def ref(path: Id.Branch, line: Int, column: Int): Reference =
    Reference(path, optional = false, loc(line, column))

  private def arg(value: String, line: Int, column: Int): Argument =
    Argument(None, value, loc(line, column), loc(line, column))

  private def named(name: String, value: String, at: (Int, Int), valueAt: (Int, Int)): Argument =
    Argument(Some(name), value, loc(at._1, at._2), loc(valueAt._1, valueAt._2))

  private def directive(call: Call): DirectiveStatement = DirectiveStatement(call, None)

  private val branches: Gen[Id.Branch] = {
    val step = Gen.oneOf(arbitrary[String].map(Left(_)), Gen.choose(0, Int.MaxValue).map(Right(_)))
    for {
      first <- arbitrary[String]
      n <- Gen.choose(0, 4)
      steps <- Gen.listOfN(n, step)
    } yield steps.foldLeft[Id.Branch](at(first)) {
      case (parent, Left(key)) => Id.Key(key, parent)
      case (parent, Right(index)) => Id.Index(index, parent)
    }
  }

  "A substitution" should "be read alone and unquoted as a graft, with its tags" in {
    statements("a: $b.c[0]\nd: @t $?e") shouldBe
      Vector(
        field(k("a", 1, 1), Substitution(Id.Index(0, Id.Key("c", at("b"))), optional = false, None, loc(1, 4))),
        field(k("d", 2, 1), Substitution(at("e"), optional = true, Some("t"), loc(2, 7)))
      )
  }

  it should "parse back from the path of any Id below the root" in
    forAll(branches) { (path: Id.Branch) =>
      statements("a: $" + path.path + "\nb: \"{$" + path.path + "}\"") shouldBe
        Vector(
          field(k("a", 1, 1), Substitution(path, optional = false, None, loc(1, 4))),
          field(k("b", 2, 1), Concatenation(Vector(Reference(path, optional = false, loc(2, 5))), None, loc(2, 4)))
        )
    }

  "A concatenation" should "be a scalar with a substitution inside it, or quoted around one alone" in {
    statements("a: jdbc:$h/db\nb: @t \"{$h}\"\nc: \"\"\"\n  x{$h}\n  \"\"\"\nd: [$e, x$e]") shouldBe
      Vector(
        field(
          k("a", 1, 1), Concatenation(Vector(Text("jdbc:"), ref(at("h"), 1, 9), Text("/db")), None, loc(1, 4))),
        field(k("b", 2, 1), Concatenation(Vector(ref(at("h"), 2, 8)), Some("t"), loc(2, 7))),
        field(k("c", 3, 1), Concatenation(Vector(Text("x"), ref(at("h"), 4, 4)), None, loc(3, 4))),
        field(
          k("d", 6, 1),
          Sequence(
            Vector(
              Element(Substitution(at("e"), optional = false, None, loc(6, 5)), None, Put.Whole),
              Element(Concatenation(Vector(Text("x"), ref(at("e"), 6, 10)), None, loc(6, 9)), None)
            ),
            None,
            loc(6, 4)
          )
        )
      )
  }

  it should "hold a call in quotes, its arguments read by their own rules" in {
    statements("a: \"x{#d(1, n: \"}\")}y\"\nb: \"\"\"\n  {#`e f`}\n  \"\"\"") shouldBe
      Vector(
        field(
          k("a", 1, 1),
          Concatenation(
            Vector(
              Text("x"),
              Calling(
                Call(
                  "d",
                  Vector(Argument(None, "1", loc(1, 10), loc(1, 10)), Argument(Some("n"), "}", loc(1, 13), loc(1, 16))),
                  loc(1, 6))),
              Text("y")
            ),
            None,
            loc(1, 4)
          )
        ),
        field(k("b", 2, 1), Concatenation(Vector(Calling(Call("e f", Vector.empty, loc(3, 3)))), None, loc(2, 4)))
      )
  }

  "Two values joined" should "be reported when either holds a substitution" in {
    errors("a: \"jdbc:\"$host") shouldBe List(JoinedValues(loc(1, 11)))
    errors("a: \"a\" $b") shouldBe List(JoinedValues(loc(1, 8)))
    errors("a: $a \"b\"") shouldBe List(JoinedValues(loc(1, 7)))
    errors("a: x $b") shouldBe List(JoinedValues(loc(1, 6)))
    errors("a: [a $b]") shouldBe List(JoinedValues(loc(1, 7)))
  }

  it should "explain the quotes inside the joined word, and no other error the lexer found in it" in {
    errors("a: \"jdbc:\"$host\"/db\"") shouldBe List(JoinedValues(loc(1, 11)))
    errors("a: [\"a\"$b\"c\"]") shouldBe List(JoinedValues(loc(1, 8)))
    errors("a: \"a\"$`b\\q`\"c\"") shouldBe List(InvalidEscape(loc(1, 10), "\\q"), JoinedValues(loc(1, 7)))
    errors("a: foo bar!\"baz\"") shouldBe
      List(QuoteInUnquotedScalar(loc(1, 12)), QuoteInUnquotedScalar(loc(1, 16)), SpaceInValue(loc(1, 8), "bar!\"baz\""))
  }

  it should "not be reported for a field after a substitution" in {
    errors("a: $x b: 2") shouldBe List(MissingSeparator(loc(1, 7), "'b:'"))
  }

  "A directive" should "be read in statement position, marked, with or without arguments" in {
    statements("#include(file: \"x.psi\", optional: true)*\n#reload*\n#`odd`(1, -2, 'r', `p q`: n)*\n#e()*") shouldBe
      Vector(
        directive(
          Call(
            "include",
            Vector(named("file", "x.psi", (1, 10), (1, 16)), named("optional", "true", (1, 25), (1, 35))),
            loc(1, 1))),
        directive(Call("reload", Vector.empty, loc(2, 1))),
        directive(
          Call(
            "odd",
            Vector(arg("1", 3, 8), arg("-2", 3, 11), arg("r", 3, 15), named("p q", "n", (3, 20), (3, 27))),
            loc(3, 1))),
        directive(Call("e", Vector.empty, loc(4, 1)))
      )
  }

  it should "take a bare name as a positional argument, and quoted strings without substitutions" in {
    statements("#x(on, '{$a}', \"${b}\")*") shouldBe
      Vector(directive(Call("x", Vector(arg("on", 1, 4), arg("{$" + "a}", 1, 8), arg("$" + "{b}", 1, 16)), loc(1, 1))))
  }

  it should "separate its arguments as a block separates fields" in {
    statements("#x(\n  a: 1\n  , b: 2,\n)*") shouldBe
      Vector(directive(Call("x", Vector(named("a", "1", (2, 3), (2, 6)), named("b", "2", (3, 5), (3, 8))), loc(1, 1))))
  }

  it should "be read in value position, with its tags" in {
    statements("a: @t #x(1)\nb: [#y, #z(2)]") shouldBe
      Vector(
        field(k("a", 1, 1), DirectiveValue(Call("x", Vector(arg("1", 1, 10)), loc(1, 7)), Some("t"))),
        field(
          k("b", 2, 1),
          Sequence(
            Vector(
              Element(DirectiveValue(Call("y", Vector.empty, loc(2, 5)), None), None, Put.Whole),
              Element(DirectiveValue(Call("z", Vector(arg("2", 2, 12)), loc(2, 9)), None), None, Put.Whole)
            ),
            None,
            loc(2, 4)
          )
        )
      )
  }

  it should "stand where its `#` does, in value position" in {
    DirectiveValue(Call("x", Vector.empty, loc(2, 3)), Some("t")).location shouldBe loc(2, 3)
  }

  it should "keep the doc comment before it" in {
    statements("/** d */\n#x*") shouldBe Vector(DirectiveStatement(Call("x", Vector.empty, loc(2, 1)), Some(" d ")))
  }

  it should "end without arguments where no `(` follows, the next token read as it would be otherwise" in {
    statements("#x*\na: 1\n#y*, b: 2") shouldBe
      Vector(
        directive(Call("x", Vector.empty, loc(1, 1))),
        field(k("a", 2, 1), str("1", 2, 4)),
        directive(Call("y", Vector.empty, loc(3, 1))),
        field(k("b", 3, 6), str("2", 3, 9))
      )
    errors("#x* a: 1") shouldBe List(MissingSeparator(loc(1, 5), "'a:'"))
    // unmarked, it is one node, with no key among fields
    errors("#x a: 1") shouldBe List(UnmarkedInjection(loc(1, 1)), MissingSeparator(loc(1, 4), "'a:'"))
  }

  it should "be left out with the lexer's errors in it, its name's or its arguments'" in {
    val empty = Document(Vector.empty)
    parse("#x(1.5)") shouldBe Result(empty, List(InvalidLiteral(loc(1, 4), "1.5")))
    parse("#x(\"\"\"\n  a\n  \"\"\")") shouldBe Result(empty, List(TripleQuotedArgument(loc(1, 4))))
    parse("#x(${a})") shouldBe Result(empty, List(BracedSubstitution(loc(1, 4))))
    parse("#x($a.b)") shouldBe Result(empty, List(SubstitutionInArgument(loc(1, 4))))
    parse("#x(a:1)") shouldBe Result(empty, List(ColonWithoutSpace(loc(1, 5))))
    parse("#") shouldBe Result(empty, List(MissingDirectiveName(loc(1, 1))))
    parse("a: #\nb: [#x(1.5), 2]") shouldBe
      Result(
        Document(Vector(field(k("b", 2, 1), Sequence(Vector(Element(str("2", 2, 14), None)), None, loc(2, 4))))),
        List(MissingDirectiveName(loc(1, 4)), InvalidLiteral(loc(2, 8), "1.5"))
      )
  }

  "A named argument" should "be reported with `=`, a field's `:` being what it takes" in {
    errors("#x(a = 1)") shouldBe List(EqualsInArgument(loc(1, 6)))
  }

  "The arguments of a directive" should "be reported apart from its name" in {
    errors("#x (a)") shouldBe List(DetachedArguments(loc(1, 4)))
    errors("#x/**/(a)") shouldBe List(DetachedArguments(loc(1, 7)))
    errors("#x\n\n(a)") shouldBe List(DetachedArguments(loc(3, 1)))
    errors("a: #x (1)") shouldBe List(DetachedArguments(loc(1, 7)))
  }

  it should "be reported with a name given twice, or a positional one after a named one" in {
    errors("#x(a: 1, a: 2)") shouldBe List(DuplicateArgument(loc(1, 10), "a"))
    errors("#x(a: 1, 2)") shouldBe List(PositionalAfterNamed(loc(1, 10)))
  }

  it should "be reported empty, unclosed or closed by the wrong bracket" in {
    errors("#x(1,,2)") shouldBe List(EmptyElement(loc(1, 6)))
    errors("#x(1") shouldBe List(UnclosedBracket(loc(1, 3), '('))
    errors("#x(1]") shouldBe List(UnmatchedBracket(loc(1, 5), ']', fatal = true))
    errors("a: 1\n)") shouldBe List(UnmatchedBracket(loc(2, 1), ')', fatal = false))
  }

  it should "be reported where something else stands" in {
    errors("#x(= 1)") shouldBe List(ExpectedArgument(loc(1, 4), "'='"))
    errors("#x(: 1)") shouldBe List(ExpectedArgument(loc(1, 4), "':'"))
    errors("#x(@t)") shouldBe List(ExpectedArgument(loc(1, 4), "'@t'"))
    errors("#x(a b)") shouldBe List(MissingSeparator(loc(1, 6), "'b'"))
    errors("#x(/** d */ a)") shouldBe List(MisplacedDocComment(loc(1, 4)))
  }

  it should "be reported with a value missing, in backticks or with a substitution" in {
    errors("#x(a: )") shouldBe List(MissingValue(loc(1, 7), "')'"))
    errors("#x(a:\n1)") shouldBe List(MissingValue(loc(1, 6), "a line break"))
    errors("#x(`a`)") shouldBe List(BacktickedValue(loc(1, 4)))
    errors("#x(a: `b`)") shouldBe List(BacktickedValue(loc(1, 7)))
    errors("#x(\"{$a}\")") shouldBe List(SubstitutionInArgument(loc(1, 5)))
    errors("#x(\"{#e}\")") shouldBe List(CallInArgument(loc(1, 5)))
  }

  "Recovery" should "report every independent error, the fields around the broken ones read" in {
    // the second word of a value is what breaks, after a field read whole
    parse("a = 1\nb: 2\nc: foo bar\nd: 3 /** x */\ne: 4") shouldBe
      Result(
        Document(
          Vector(
            field(k("b", 2, 1), str("2", 2, 4)),
            field(k("c", 3, 1), str("foo", 3, 4)),
            field(k("d", 4, 1), str("3", 4, 4)),
            field(k("e", 5, 1), str("4", 5, 4)))),
        List(ExpectedColon(loc(1, 3), "'='"), SpaceInValue(loc(3, 8), "bar"), MisplacedDocComment(loc(4, 6)))
      )
  }

  it should "skip a broken field to the next separator on its line, or to the bracket closing its block" in {
    parse("a: , b: 1\nx { c = 1, d: 2 }\ny { e = 3 }") shouldBe
      Result(
        Document(
          Vector(
            field(k("b", 1, 6), str("1", 1, 9)),
            field(k("x", 2, 1), Block(Vector(field(k("d", 2, 12), str("2", 2, 15))), None, loc(2, 3))),
            field(k("y", 3, 1), Block(Vector.empty, None, loc(3, 3)))
          )),
        List(MissingValue(loc(1, 4), "','"), ExpectedColon(loc(2, 7), "'='"), ExpectedColon(loc(3, 7), "'='"))
      )
  }

  it should "skip the containers and the arguments inside a broken field whole, separators in them included" in {
    parse("a = [1, {b: 2}, #x(c: 3)]\nd = {\n  e: 4\n}\nf = #y(\n  5)\ng: 6") shouldBe
      Result(
        Document(Vector(field(k("g", 7, 1), str("6", 7, 4)))),
        List(ExpectedColon(loc(1, 3), "'='"), ExpectedColon(loc(2, 3), "'='"), ExpectedColon(loc(5, 3), "'='")))
    parse("a = #x\nb = #y (1, 2)\nc: 3") shouldBe
      Result(
        Document(Vector(field(k("c", 3, 1), str("3", 3, 4)))),
        List(ExpectedColon(loc(1, 3), "'='"), ExpectedColon(loc(2, 3), "'='")))
  }

  it should "read what it skips in the modes the parser would, keys and values in a block told apart" in {
    // `b{c: 1}` is a key and its block; read as a value, `b{c:` would be one word and the first `}` end the block
    parse("a = {b{c: 1}, #run()}\nz: 3") shouldBe
      Result(Document(Vector(field(k("z", 2, 1), str("3", 2, 4)))), List(ExpectedColon(loc(1, 3), "'='")))
    parse("a = {\n  b: x{y\n  c{d: [e{f]}\n}\nz: 3") shouldBe
      Result(Document(Vector(field(k("z", 5, 1), str("3", 5, 4)))), List(ExpectedColon(loc(1, 3), "'='")))
    parse("a: {b{c: 1}, d: x y, e{f: 2}}\nz: 3") shouldBe
      Result(
        Document(
          Vector(
            field(
              k("a", 1, 1),
              Block(
                Vector(
                  field(k("b", 1, 5), Block(Vector(field(k("c", 1, 7), str("1", 1, 10))), None, loc(1, 6))),
                  field(k("d", 1, 14), str("x", 1, 17)),
                  field(k("e", 1, 22), Block(Vector(field(k("f", 1, 24), str("2", 1, 27))), None, loc(1, 23)))
                ),
                None,
                loc(1,
                  4)
              )
            ),
            field(k("z", 2, 1), str("3", 2, 4))
          )),
        List(SpaceInValue(loc(1, 19), "y"))
      )
  }

  it should "skip a broken element of a sequence, the elements around it read" in {
    parse("a: [1, @t, 3, x y]") shouldBe
      Result(
        Document(
          Vector(
            field(
              k("a", 1, 1),
              Sequence(
                Vector(Element(str("1", 1, 5), None), Element(str("3", 1, 12), None), Element(str("x", 1, 15), None)),
                None,
                loc(1, 4))))),
        List(MissingValue(loc(1, 10), "','"), MissingSeparator(loc(1, 17), "'y'"))
      )
  }

  it should "read on past an empty element" in {
    parse("a: [x,,y]") shouldBe
      Result(
        Document(
          Vector(
            field(
              k("a", 1, 1),
              Sequence(Vector(Element(str("x", 1, 5), None), Element(str("y", 1, 8), None)), None, loc(1, 4))))),
        List(EmptyElement(loc(1, 7)))
      )
  }

  it should "read the line after a key with nothing after it, and skip a block on a line of its own" in {
    parse("a\nb: 1\nc\n{ d: 2 }\ne: 3\nf: @t\n, g: 4") shouldBe
      Result(
        Document(
          Vector(
            field(k("b", 2, 1), str("1", 2, 4)),
            field(k("e", 5, 1), str("3", 5, 4)),
            field(k("g", 7, 3), str("4", 7, 6)))),
        List(
          ExpectedColon(loc(1, 2), "a line break"), BraceOnNextLine(loc(4, 1)), NothingIndented(loc(6, 6)))
      )
  }

  it should "skip a tag before a key with the field it stands before" in {
    parse("@t a { b: 1 }\nc: 2") shouldBe
      Result(Document(Vector(field(k("c", 2, 1), str("2", 2, 4)))), List(TagBeforeKey(loc(1, 1))))
  }

  it should "forget the lexer's errors in what it skips, but a fatal one" in {
    parse("a = 1 */ 1b\nc: 1") shouldBe
      Result(Document(Vector(field(k("c", 2, 1), str("1", 2, 4)))), List(ExpectedColon(loc(1, 3), "'='")))
    errors("a = [ \"x") shouldBe List(ExpectedColon(loc(1, 3), "'='"), UnterminatedString(loc(1, 7), "\""))
  }

  it should "report and skip a bracket that closes nothing at the top level" in {
    parse("a: 1\n}\nb: 2") shouldBe
      Result(
        Document(Vector(field(k("a", 1, 1), str("1", 1, 4)), field(k("b", 3, 1), str("2", 3, 4)))),
        List(UnmatchedBracket(loc(2, 1), '}', fatal = false)))
    errors("a = ] , b: 1") shouldBe
      List(ExpectedColon(loc(1, 3), "'='"), UnmatchedBracket(loc(1, 5), ']', fatal = false))
    errors("a: 1 } b: 2") shouldBe
      List(UnmatchedBracket(loc(1, 6), '}', fatal = false), MissingSeparator(loc(1, 8), "'b:'"))
  }

  it should "end the source at a bracket that closes one further out, as unclosed, keeping what it read before" in {
    parse("y: 0\nx { a: [1, 2 } b: 3 }\nc: 4") shouldBe
      Result(Document(Vector(field(k("y", 1, 1), str("0", 1, 4)))), List(UnclosedBracket(loc(2, 8), '[')))
    errors("a = [ { ] }\nb: 1") shouldBe List(ExpectedColon(loc(1, 3), "'='"), UnclosedBracket(loc(1, 7), '{'))
  }

  it should "end the source at a bracket that closes none open, inside a container or skipping" in {
    errors("a { ] }\nb: 1") shouldBe List(UnmatchedBracket(loc(1, 5), ']', fatal = true))
    errors("a = #x( ] )\nb: 1") shouldBe
      List(ExpectedColon(loc(1, 3), "'='"), UnmatchedBracket(loc(1, 9), ']', fatal = true))
  }

  it should "end the source unclosed when it ends skipping" in {
    errors("a = [1,") shouldBe List(ExpectedColon(loc(1, 3), "'='"), UnclosedBracket(loc(1, 5), '['))
  }

  "The arguments of a broken directive" should "all be reported, the call left out and what follows it read" in {
    parse("#x(a = 1, b: 2, 3, a: 4, b: 5)\nc: 1") shouldBe
      Result(
        Document(Vector(field(k("c", 2, 1), str("1", 2, 4)))),
        List(EqualsInArgument(loc(1, 6)), PositionalAfterNamed(loc(1, 17)), DuplicateArgument(loc(1, 26), "b")))
    errors("#x(1.5) a: 1") shouldBe List(InvalidLiteral(loc(1, 4), "1.5"), MissingSeparator(loc(1, 9), "'a:'"))
  }

  it should "be reported as each argument is read, before an error that ends the source" in {
    errors("#x(a: 1, a: 2, \"unfinished") shouldBe
      List(DuplicateArgument(loc(1, 10), "a"), UnterminatedString(loc(1, 16), "\""))
    errors("#x(a: 1, 2, ]") shouldBe
      List(PositionalAfterNamed(loc(1, 10)), UnmatchedBracket(loc(1, 13), ']', fatal = true))
    errors("#x(a: 1, b = 2, 3)") shouldBe List(EqualsInArgument(loc(1, 12)), PositionalAfterNamed(loc(1, 17)))
  }

  "A fatal error of the lexer" should "be the only error at the end it causes" in {
    errors("a: \"x") shouldBe List(UnterminatedString(loc(1, 4), "\""))
    errors("a { b: \"x") shouldBe List(UnterminatedString(loc(1, 8), "\""))
    errors("a:\n\"x") shouldBe List(UnterminatedString(loc(2, 1), "\""))
    errors("/** d */ \"x") shouldBe List(UnterminatedString(loc(1, 10), "\""))
  }

  it should "be reported after the parser's error when it was found reading ahead" in {
    errors("a\n`x") shouldBe List(ExpectedColon(loc(1, 2), "a line break"), UnterminatedName(loc(2, 1)))
    errors("a: foo bar \"x") shouldBe List(SpaceInValue(loc(1, 8), "bar"), UnterminatedString(loc(1, 12), "\""))
  }
}
