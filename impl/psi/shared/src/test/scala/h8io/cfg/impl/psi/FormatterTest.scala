package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node, Tag}
import h8io.cfg.impl.psi.Registering.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FormatterTest extends AnyFlatSpec with Matchers {
  private def at(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  private def transformer(params: Parameter*)(
      body: Node.IMap[Id.Root] => Either[TransformerError, Node.Some => Either[TransformerError, String]])
      : NodeToString =
    new NodeToString {
      def parameters: Seq[Parameter] = params
      def apply(
          arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, String]] =
        body(arguments)
    }

  private def loader(transformers: (String, Transformer[?, ?])*): PsiLoader =
    Psi.builder.withTransformers(transformers*).withSystemProperties(Map.empty).build.fold(
      e => fail(e.toString), identity)

  private val plain: PsiLoader = loader()

  private def loaded(text: String, loader: PsiLoader = plain): Node.IMap[Id.Root] =
    loader.parse("s", text).fold(errors => fail(errors.toString), identity)

  private def errors(text: String, loader: PsiLoader = plain): List[PsiError] =
    loader.parse("s", text).fold(_.errors, root => fail(root.toString))

  private def value(node: h8io.cfg.INode[Id]): String =
    node match {
      case Node.IScalar(_, _, text, _) => text
      case other => fail(other.toString)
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

  "An optional substitution that finds nothing" should "call no transformer, and read as the empty string" in {
    var calls = 0
    val counted = transformer() { _ =>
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

  it should "be a scalar located as a concatenation, with only the tag written before it" in {
    val root = loaded("h: @s [a, b]\nu: @t \"{$h; join(\",\")}\"\nv: \"{$h; join(\",\")}\"")
    root("u") shouldBe
      Node.IScalar.Plain(
        Id.Key("u", Id.Root),
        Some(Tag("t", at(2, 4))),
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
      case Node.IScalar(_, Some(Tag("k", location)), "a+b", _) => location shouldBe at(5, 4)
      case other => fail(other.toString)
    }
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

  "A formatter" should "follow a ';', none before it and whitespace after it if any, and none before the '}'" in {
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

  "What a formatter gives" should "count against the size limit, join's and a loader's transformer's alike" in {
    def limited(characters: Int, transformers: (String, Transformer[?, ?])*): PsiLoader =
      Psi.builder.withTransformers(transformers*).withSizeLimit(100, characters).build.fold(
        e => fail(e.toString), x => x)
    val long = transformer()(_ => Right(_ => Right("x" * 10)))
    errors("h: [ab, cd]\nx: \"{$h; join(\",\")}\"", limited(4)) shouldBe List(ConcatenationTooLong(at(2, 4), 4))
    loaded("h: [ab, cd]\nx: \"{$h; join(\",\")}\"", limited(5)).size shouldBe 2
    loaded("x: \"{$x0; long}\"\nx0: a", limited(10, "long" -> long)).size shouldBe 2
    errors("x: \"{$x0; long}\"\nx0: a", limited(9, "long" -> long)) shouldBe List(ConcatenationTooLong(at(1, 4), 9))
  }
}
