package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import h8io.cfg.impl.psi.Registering.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FormatterTest extends AnyFlatSpec with Matchers {
  private def at(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  private def formatter(params: Parameter*)(
      body: Node.IMap[Id.Root] => Either[TransformerError, Node.Some => Either[TransformerError, String]])
      : NodeFormatter =
    new NodeFormatter {
      def parameters: Seq[Parameter] = params
      def apply(
          arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, String]] =
        body(arguments)
    }

  /** Gives what it formats, a container as its `toString` shows it, its id in front. */
  private val show: NodeFormatter =
    formatter() { _ =>
      Right { node =>
        val shown = node match {
          case Node.IScalar(_, _, value, _) => value
          case _: Node.INull[?] => "null"
          case other => other.toString
        }
        Right(node.id.toString + "=" + shown)
      }
    }

  private val upper: NodeFormatter =
    formatter() { _ =>
      Right {
        case Node.IScalar(_, _, value, _) => Right(value.toUpperCase)
        case _ => Left(Problem("no scalar"))
      }
    }

  private def loader(formatters: (String, Transformer[?, ?])*): PsiLoader =
    Psi.builder.withTransformers(formatters*).withSystemProperties(Map.empty).build.fold(
      e => fail(e.toString), identity)

  private val plain: PsiLoader = loader()

  private def loaded(text: String, loader: PsiLoader = plain): Node.IMap[Id.Root] =
    loader.parse("s", text).fold(errors => fail(errors.toString), identity)

  private def errors(text: String, loader: PsiLoader = plain): List[PsiError] =
    loader.parse("s", text).fold(_.errors, root => fail(root.toString))

  private def value(node: h8io.cfg.INode[Id]): String =
    node match {
      case Node.IScalar(_, _, value, _) => value
      case other => fail(other.toString)
    }

  "join" should "put the elements of a sequence one after another with the separator between them" in {
    val root =
      loaded(
        "h: [a, b, c]\nurl: \"jdbc:{$h; join(\",\")}/db\"\nall: \"{$h; join(\" | \")}\"\none: \"{$?h; join('')}\"")
    value(root("url")) shouldBe "jdbc:a,b,c/db"
    value(root("all")) shouldBe "a | b | c"
    value(root("one")) shouldBe "abc"
  }

  it should "give nothing for an empty sequence, and take its separator by name, as an integer or a bare name" in {
    val root =
      loaded(
        "e: []\nh: [a, b]\nx: \"<{$e; join(\",\")}>\"\ny: \"{$h; join(separator: 0)}\"\nz: \"{$h; join(or)}\"")
    value(root("x")) shouldBe "<>"
    value(root("y")) shouldBe "a0b"
    value(root("z")) shouldBe "aorb"
  }

  it should "be a scalar located as a concatenation, with only the tag written before it" in {
    val root = loaded("h: @s [a, b]\nu: @t \"{$h; join(\",\")}\"\nv: \"{$h; join(\",\")}\"")
    root("u") shouldBe
      Node.IScalar(
        Id.Key("u", Id.Root),
        Some("t"),
        "a,b",
        ConcatenationLocation(at(2, 7), ::(ReferenceLocation(at(2, 8), "h", at(1, 7)), Nil)))
    root("v") match {
      case Node.IScalar(_, tag, "a,b", _) => tag shouldBe None
      case other => fail(other.toString)
    }
  }

  it should "stand as one element in brackets and after a '- ', and take a tag from a block above it" in {
    val root =
      loaded(
        "h: [a, b]\ns: [x, \"{$h; join(\",\")}\"]\nt:\n  - \"{$h; join(\"-\")}\"\nu: @k\n  \"{$h; join(\"+\")}\"")
    def elements(node: h8io.cfg.INode[Id]): List[String] =
      node match {
        case seq: Node.ISeq[?] => seq.iterator.map(value).toList
        case other => fail(other.toString)
      }
    elements(root("s")) shouldBe List("x", "a,b")
    elements(root("t")) shouldBe List("a-b")
    root("u") match {
      case Node.IScalar(_, Some("k"), "a+b", _) => succeed
      case other => fail(other.toString)
    }
  }

  "A formatter in quotes" should "be read by its own rules, a quote or a brace in an argument closing nothing" in {
    val root = loaded(
      "h: [a, b]\nq: \"[{$h; join(\", \")}]\"\nb: \"{$h; join(\"}\")}\"\nt: \"\"\"\n  \\{{$h; join(\"\\\"\")}}\n  \"\"\"")
    value(root("q")) shouldBe "[a, b]"
    value(root("b")) shouldBe "a}b"
    value(root("t")) shouldBe "{a\"b}"
  }

  it should "be text in a raw string, and after a substitution outside quotes" in {
    val root = loaded("h: x\nr: '{$h; join(\",\")}'\nb: $h;join")
    value(root("r")) shouldBe "{$h; join(\",\")}"
    value(root("b")) shouldBe "x;join"
  }

  "An optional substitution that finds nothing" should "call no formatter, and read as the empty string" in {
    var calls = 0
    val counted = formatter() { _ =>
      Right { _ =>
        calls += 1
        Right("x")
      }
    }
    val root =
      loaded("a: \"{$?nope; counted}\"\nb: \"<{$?nope; counted}>\"\nc: [\"{$?nope; counted}\"]",
        loader("counted" -> counted))
    root.iterator.map(_.id.key).toList shouldBe List("a", "b", "c")
    value(root("a")) shouldBe ""
    value(root("b")) shouldBe "<>"
    root("c") match {
      case seq: Node.ISeq[?] => seq.iterator.map(value).toList shouldBe List("")
      case other => fail(other.toString)
    }
    calls shouldBe 0
  }

  "A loader's formatter" should "get what the path finds, resolved, at the position it is defined at" in {
    val root = loaded(
      "m { x: 1, y: [p, $n] }\nn: null\ns: \"v\"\na: \"{$m; show}\"\nb: \"{$n; show}\"\nc: \"{$m.y; show}\"\nd: \"{$s; show}\"",
      loader("show" -> show)
    )
    value(root("a")) shouldBe "Key(m,Root)=x: 1\ny:\n  - p\n  - null"
    value(root("b")) shouldBe "Key(n,Root)=null"
    value(root("c")) shouldBe "Key(y,Key(m,Root))=- p\n- null"
    value(root("d")) shouldBe "Key(s,Root)=v"
  }

  it should "get its arguments by parameter, called once for them and once for each node" in {
    var bound: List[List[String]] = Nil
    var formatted = 0
    val wrap = formatter(Parameter("left", required = true), Parameter("right", required = false)) { arguments =>
      val sides = arguments.toList.map(value)
      bound = sides :: bound
      Right { node =>
        formatted += 1
        Right(sides.head + value(node) + sides.lastOption.filter(_ => sides.size > 1).getOrElse(""))
      }
    }
    val root = loaded(
      "a: x\nb: \"{$a; wrap(\"<\", right: '>')}\"\nc: \"{$a; wrap(1)}{$a; wrap(left: '[')}\"",
      loader("wrap" -> wrap))
    value(root("b")) shouldBe "<x>"
    value(root("c")) shouldBe "1x[x"
    bound.reverse shouldBe List(List("<", ">"), List("1"), List("["))
    formatted shouldBe 3
  }

  it should "be called by a name in backticks, and with no parentheses" in {
    val root =
      loaded("a: x\nb: \"{$a; `to upper`}\"\nc: \"{$a; upper}\"", loader("to upper" -> upper, "upper" -> upper))
    value(root("b")) shouldBe "X"
    value(root("c")) shouldBe "X"
  }

  it should "be run in a block with the loader's markers" in {
    val identity = new Marker {
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root], value: String): Either[MarkerError, String] = Right(value + "!")
    }
    val by =
      Psi.builder.withMarker("bang", identity).withTransformer("upper", upper).build.fold(e => fail(e.toString), x => x)
    value(loaded("a: x\nb: \"\"\"bang\n  {$a; upper}\n  \"\"\"", by)("b")) shouldBe "X!"
  }

  "A string with a formatter" should "be replaced by a map merged over it, and replace one" in {
    val root = loaded("h: [a]\nx: \"{$h; join(\",\")}\"\nx.p: 1\ny { q: 2 }\ny: \"{$h; join(\",\")}\"")
    root("x") match {
      case map: Node.IMap[?] => map.iterator.map(node => node.id.key -> value(node)).toList shouldBe List("p" -> "1")
      case other => fail(other.toString)
    }
    value(root("y")) shouldBe "a"
  }

  it should "count as one element in a sequence, an optional one finding nothing too" in {
    val root =
      loaded("h: [a]\ns: [\"{$?missing; join(',')}\", first, \"{$h; join(',')}\", last]\nx: $s[0]\ny: $s[3]")
    value(root("x")) shouldBe ""
    value(root("y")) shouldBe "last"
  }

  it should "replace what it is merged over, an optional one finding nothing too" in {
    val root = loaded("h: [b]\na { x: 1 }\na: \"{$?missing; join(',')}\"\nb { x: 1 }\nb: \"{$h; join(',')}\"")
    value(root("a")) shouldBe ""
    value(root("b")) shouldBe "b"
    errors("a { x: 1 }\na: \"{$x; join(',')}\"\nx: 1") shouldBe
      List(TransformerFailed(at(2, 10), "join", JoinNotSequence(at(3, 4))))
  }

  it should "be a scalar to look into, and a cycle through itself" in {
    errors("h: [a]\nx: \"{$h; join(\",\")}\"\ny: $x.p") shouldBe List(UnresolvedSubstitution(at(3, 4), "x.p"))
    errors("x: \"{$x; join(\",\")}\"") shouldBe List(SubstitutionCycle(at(1, 5), "x"))
    value(loaded("h: [a, b]\nx: \"{$h; join(\",\")}\"\ny: $x")("y")) shouldBe "a,b"
  }

  "join's errors" should "be what it joins being no sequence, or an element no scalar, null included" in {
    errors("h: a\nx: \"{$h; join(\",\")}\"") shouldBe
      List(TransformerFailed(at(2, 10), "join", JoinNotSequence(at(1, 4))))
    errors("h: [a, null]\nx: \"{$h; join(\",\")}\"") shouldBe
      List(TransformerFailed(at(2, 10), "join", JoinElementNotScalar(1, at(1, 8))))
    errors("h: [[a]]\nx: \"{$h; join(\",\")}\"") shouldBe
      List(TransformerFailed(at(2, 10), "join", JoinElementNotScalar(0, at(1, 5))))
  }

  "A loader's formatter that fails" should "be reported at its name, for its arguments with the syntax's errors" in {
    val refusing = formatter()(_ => Left(Problem("no arguments")))
    errors("a: \"{$x; refusing}\"\nb: [", loader("refusing" -> refusing)) shouldBe
      List(TransformerFailed(at(1, 10), "refusing", Problem("no arguments")), UnclosedBracket(at(2, 4), '['))
    errors("a: [x]\nb: \"{$a; upper}\"\nc: $b", loader("upper" -> upper)) shouldBe
      List(TransformerFailed(at(2, 10), "upper", Problem("no scalar")))
  }

  "A formatter's arguments" should "go to its parameters, the handler not called otherwise" in {
    var calls = 0
    val counted = formatter(Parameter("p", required = true)) { _ =>
      calls += 1
      Right(_ => Right(""))
    }
    errors("a: \"{$x; counted}\"\nb: \"{$x; counted(1, 2)}\"\nc: \"{$x; counted(q: 1)}\"",
      loader("counted" -> counted)) shouldBe
      List(
        MissingArgument(at(1, 10), "p"),
        ExtraArgument(at(2, 21)),
        MissingArgument(at(3, 10), "p"),
        UnknownArgument(at(3, 18), "q"))
    calls shouldBe 0
    errors("a: \"{$x; join}\"\nb: \"{$x; join(\",\", 2)}\"\nc: \"{$x; join(p: 1, \",\")}\"") shouldBe
      List(
        MissingArgument(at(1, 10), "separator"),
        ExtraArgument(at(2, 20)),
        MissingArgument(at(3, 10), "separator"),
        UnknownArgument(at(3, 15), "p"),
        PositionalAfterNamed(at(3, 21))
      )
  }

  "An unknown formatter" should "be reported at its name" in {
    errors("a: \"{$x; nope(1)}\"") shouldBe List(UnknownTransformer(at(1, 10), "nope"))
  }

  "A formatter that cannot be read" should "be reported where it stops fitting, the substitution skipped" in {
    errors("a: \"{$x;}\"") shouldBe List(InvalidFormatter(at(1, 9)))
    errors("a: \"{$x; ~> join(\",\")}\"") shouldBe List(InvalidFormatter(at(1, 10)))
    errors("a: \"{$x; }\"") shouldBe List(InvalidFormatter(at(1, 10)))
    errors("a: \"{$x; 1}\"") shouldBe List(InvalidFormatter(at(1, 10)))
    errors("a: \"{$x; join(\"}\")x}\"") shouldBe List(InvalidFormatter(at(1, 19)))
    errors("a: \"{$x; join(\",\"\nb: 1") shouldBe
      List(UnterminatedString(at(1, 4), "\""), InvalidFormatter(at(1, 18)))
    errors("a: \"{$x; join(\"\"\nb: 1") shouldBe List(UnterminatedString(at(1, 4), "\""), InvalidFormatter(at(1, 17)))
    errors("a: \"{$x; join(\"," + 0x202e.toChar.toString + "\")}\"") shouldBe
      // what follows the character is read anew, as after a broken substitution
      List(
        InvalidFormatter(at(1, 15)),
        InvisibleCharacter(at(1, 17), 0x202e.toChar),
        QuotedKey(at(1, 18), ")}"))
    errors("a: \"{$x; `join}\"") shouldBe List(InvalidFormatter(at(1, 10)))
    errors("a: \"{$x; join(\",\") ~>}\"") shouldBe List(InvalidFormatter(at(1, 22)))
  }

  it should "follow a ';', none before it and whitespace after it if any, and none before the '}'" in {
    value(loaded("h: [a, b]\nx: \"{$h;join(\",\")}\"")("x")) shouldBe "a,b"
    value(loaded("h: [a, b]\nx: \"{$h; \tjoin(\",\")}\"")("x")) shouldBe "a,b"
    errors("a: \"{$x ; join(\",\")}\"") shouldBe List(WhitespaceInSubstitution(at(1, 8)))
    errors("a: \"{$x; join(\",\") }\"") shouldBe List(WhitespaceInSubstitution(at(1, 19)))
    errors("a: \"{$x }\"") shouldBe List(WhitespaceInSubstitution(at(1, 8)))
  }

  it should "be an error after a '~>' where the ';' belongs, whitespace before it or a '*' if any, at the '~'" in {
    errors("a: \"{$x ~> join(\",\")}\"") shouldBe List(ArrowBeforeFormatter(at(1, 9)))
    errors("a: \"{$x~>join(\",\")}\"") shouldBe List(ArrowBeforeFormatter(at(1, 8)))
    errors("a: \"{$x* ~> join(\",\")}\" ") shouldBe List(ArrowBeforeFormatter(at(1, 10)))
    errors("a: \"{#d ~> join(\",\")}\"") shouldBe List(ArrowBeforeFormatter(at(1, 9)))
    errors("a: \"{$x ~> join(\",\")}{$y}\"\ny: 1") shouldBe List(ArrowBeforeFormatter(at(1, 9)))
  }

  it should "link by '~>', a ';' between links an error" in {
    errors("a: \"{$x; join(\",\"); join(\",\")}\"") shouldBe List(SemicolonInChain(at(1, 19)))
  }

  it should "make a directive's argument it stands in late, the call given its text" in {
    errors("h: [a, b]\nk: #env(name: \"{$h; join(\"_\")}\")") shouldBe
      List(DirectiveFailed(at(2, 4), "env", VariableNotSet("a_b")))
  }

  "A formatted substitution" should "inject nothing: marked, an error, and in quotes no key" in {
    errors("h: [a]\nb: \"{$h*; join(\",\")}\"") shouldBe List(FormattedInjection(at(2, 5)))
    errors("h: [a]\nb: [\"{$h*; join(\",\")}\"]") shouldBe List(FormattedInjection(at(2, 6)))
    errors("h: [a]\nb { \"{$h; join(\",\")}\" }") shouldBe List(QuotedKey(at(2, 5), "{$h; join(\",\")}"))
    errors("h: [a]\nb:\n  - x\n  \"{$h; join(\",\")}\"") shouldBe List(UndashedElement(at(4, 3)))
    errors("h: [a]\nb:\n  $h*\n  \"{$h; join(\",\")}\"") shouldBe List(ValueAmongFields(at(4, 3)))
  }

  it should "be written back as it is written" in {
    val formatted = Token.Formatted(
      Token.Reference(Path(Id.Key("h", Id.Root)), optional = true, at(1, 4)),
      Token.Formatting(None, ::(Token.Join(", ", "join(\", \")", at(1, 10)), Nil), None))
    Token.written(Vector(Token.Text("<"), formatted), quoted = true) shouldBe "<{$?h; join(\", \")}"
    errors("\"{$h; join(\",\")}\": 1") shouldBe List(QuotedKey(at(1, 1), "{$h; join(\",\")}"))
  }

  "What a formatter gives" should "count against the size limit, join's and a loader's formatter's alike" in {
    def limited(characters: Int, formatters: (String, Transformer[?, ?])*): PsiLoader =
      Psi.builder.withTransformers(formatters*).withSizeLimit(100, characters).build.fold(e => fail(e.toString), x => x)
    val long = formatter()(_ => Right(_ => Right("x" * 10)))
    errors("h: [ab, cd]\nx: \"{$h; join(\",\")}\"", limited(4)) shouldBe List(ConcatenationTooLong(at(2, 4), 4))
    loaded("h: [ab, cd]\nx: \"{$h; join(\",\")}\"", limited(5)).size shouldBe 2
    loaded("x: \"{$x0; long}\"\nx0: a", limited(10, "long" -> long)).size shouldBe 2
    errors("x: \"{$x0; long}\"\nx0: a", limited(9, "long" -> long)) shouldBe List(ConcatenationTooLong(at(1, 4), 9))
  }

  "A builder" should "check the formatters' names and parameters" in {
    val twice = formatter(Parameter("p", required = true), Parameter("p", required = false))(_ => Right(_ => Right("")))
    Psi.builder.withTransformers("join" -> upper, "twice" -> twice, "upper" -> upper, "upper" -> show).build shouldBe
      Left(
        PsiBuildErrors(
          ::(DuplicateTransformer("join"),
            List(DuplicateTransformerParameter("twice", "p"), DuplicateTransformer("upper")))))
  }
}
