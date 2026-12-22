package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Nodes.wrap
import h8io.cfg.{Id, Node, Tag}
import h8io.reflect.Type
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class BlockFormatterTest extends AnyFlatSpec with Matchers {
  private def at(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  private def transformer[I, O](params: Parameter*)(f: Node.IMap[Id.Root] => I => Either[TransformerError, O])(
      implicit i: Type[I],
      o: Type[O]): Transformer[I, O] =
    new Transformer[I, O] {
      def in: Type[I] = i
      def out: Type[O] = o
      def parameters: Seq[Parameter] = params
      def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, I => Either[TransformerError, O]] =
        Right(f(arguments))
    }

  private def text(node: h8io.cfg.INode[?]): String =
    node match {
      case Node.IScalar(_, _, text, _) => text
      case other => fail(other.toString)
    }

  private val upper = transformer[String, String]()(_ => text => Right(text.toUpperCase))
  private val shown = transformer[Node.Some, String]()(_ => node => Right(Message.path(node.id) + "=" + text(node)))
  private val lengthOf = transformer[String, Int]()(_ => text => Right(text.length))
  private val twice = transformer[Int, Int]()(_ => n => Right(n * 2))
  private val hex = transformer[Int, String]()(_ => n => Right(Integer.toHexString(n)))
  private val wrapping =
    transformer[String, String](Parameter("left", required = true), Parameter("right", required = false)) {
      arguments => value =>
        val right = arguments("right") match {
          case Node.IScalar(_, _, written, _) => written
          case _ => ""
        }
        Right(text(arguments("left")) + value + right)
    }
  private val fails = transformer[String, String]()(_ => _ => Left(Problem("no")))
  // a sequence of the tree of another load, for a `join` after it
  private val pair = transformer[Node.Some, Node.Some]()(_ =>
    _ => Right(Psi.parse("p", "s: [ab, cd]").fold(e => fail(e.toString), _("s").asInstanceOf[Node.Some])))
  private val decimal = transformer[Node.Some, Int]()(_ => {
    case Node.IScalar(_, _, text, _) if text.forall(_.isDigit) => Right(text.toInt)
    case _ => Left(Problem("no number"))
  })
  private val dec = transformer[Int, String]()(_ => n => Right(n.toString))
  // a secret of its own, whatever it is given
  private val hide = transformer[Node.Some, Node.Some]()(_ =>
    node => Right(Node.IScalar.Secret(Id.Root, None, "h", node.location)))
  private val failing = transformer[Node.Some, String]()(_ => _ => Left(Problem("no")))
  private val refuses: Transformer[Node.Some, String] = new NodeToString {
    def parameters: Seq[Parameter] = Seq.empty
    def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, String]] =
      Left(Problem("no arguments"))
  }

  private def built(builder: PsiBuilder): PsiLoader =
    builder.withSystemProperties(Map.empty).build.fold(e => fail(e.toString), identity)

  private val loader: PsiLoader = built(
    Psi.builder
      .withTransformer("upper", upper)
      .withTransformer("shown", shown)
      .withTransformer("length", lengthOf)
      .withTransformer("twice", twice)
      .withTransformer("hex", hex)
      .withTransformer("wrap", wrapping)
      .withTransformer("fails", fails)
      .withTransformer("hide", hide)
      .withTransformer("failing", failing)
      .withTransformer("refuses", refuses)
      .withTransformer("keeps", StringToString.keeps))

  private val defaults: PsiLoader = built(
    Psi.builder
      .withTransformer("length", lengthOf)
      .withTransformer("twice", twice)
      .withDefaultDecoder(decimal)
      .withDefaultEncoder(dec))

  private def loaded(text: String, loader: PsiLoader = loader): Node.IMap[Id.Root] =
    loader.parse("s", text).fold(errors => fail(errors.toString), identity)

  private def errors(text: String, loader: PsiLoader = loader): List[PsiError] =
    loader.parse("s", text).fold(_.errors, root => fail(root.toString))

  "A block's formatter" should "run over the block's value, its markers applied" in {
    val root = loaded("a: \"\"\"<+; upper\n    abc\n  d\n  \"\"\"\nb: '''; upper\n  x\\ty\n  '''")
    root("a") shouldBe Node.IScalar.Plain(Id.Key("a", Id.Root), None, "ABC D", at(1, 4))
    text(root("b")) shouldBe "X\\TY"
  }

  it should "keep the block's tag and location, below its key too" in {
    loaded("u: @s\n  \"\"\"; upper\n  abc\n  \"\"\"")("u") shouldBe
      Node.IScalar.Plain(Id.Key("u", Id.Root), Some(Tag("s", at(1, 4))), "ABC", at(2, 3))
  }

  it should "get the value with its escapes read and its substitutions resolved, and give it to what grafts it" in {
    val root = loaded("h: db\nu: @t \"\"\"; upper\n  jdbc:{$h}\\t\n  \"\"\"\nv: $u")
    root("u") shouldBe
      Node.IScalar.Plain(
        Id.Key("u", Id.Root),
        Some(Tag("t", at(2, 4))),
        "JDBC:DB\t",
        ConcatenationLocation(at(2, 7), ::(ReferenceLocation(at(3, 8), "h", at(1, 4)), Nil)))
    text(root("v")) shouldBe "JDBC:DB\t"
  }

  it should "start from the node the block stands for, at its position" in {
    loaded("a { b: \"\"\"; shown\n    x\n    \"\"\" }")("a") match {
      case map: Node.IMap[?] => text(map("b")) shouldBe "a.b=x"
      case other => fail(other.toString)
    }
  }

  it should "chain transformers through their types, with the loader's defaults at its ends" in {
    text(loaded("x: \"\"\"; length ~> twice ~> hex\n  abcdefgh\n  \"\"\"")("x")) shouldBe "10"
    text(loaded("x: \"\"\"; length\n  abc\n  \"\"\"", defaults)("x")) shouldBe "3"
    text(loaded("x: \"\"\"; twice\n  21\n  \"\"\"", defaults)("x")) shouldBe "42"
  }

  it should "give its transformers their arguments by parameter" in {
    text(loaded("x: \"\"\"; wrap(\"<\", right: \">\")\n  a\n  \"\"\"")("x")) shouldBe "<a>"
    text(loaded("x: \"\"\"; wrap('[')\n  a\n  \"\"\"")("x")) shouldBe "[a"
  }

  it should "be checked with the syntax, its arguments and its types" in {
    errors("x: \"\"\"; wrap\n  a\n  \"\"\"") shouldBe List(MissingArgument(at(1, 9), "left"))
    errors("x: \"\"\"; hex\n  a\n  \"\"\"") shouldBe List(NoDecoder(at(1, 9), "hex", "scala.Int"))
    errors("x: \"\"\"; length\n  a\n  \"\"\"") shouldBe List(NoEncoder(at(1, 9), "length", "scala.Int"))
  }

  it should "fail the block when a link fails, at its name, nothing depending on the block getting a value" in {
    errors("a: \"\"\"; fails\n  v\n  \"\"\"\nb: $a\nc: \"{$a}\"") shouldBe
      List(TransformerFailed(at(1, 9), "fails", Problem("no")))
  }

  it should "report its default decoder failing at its first link" in {
    errors("x: \"\"\"; twice\n  abc\n  \"\"\"", defaults) shouldBe
      List(DecoderFailed(at(1, 9), "scala.Int", at(1, 4), Problem("no number")))
  }

  it should "take a join, which fails on a block as on any scalar" in {
    errors("x: \"\"\"; join(\",\")\n  a\n  \"\"\"") shouldBe
      List(TransformerFailed(at(1, 9), "join", JoinNotSequence(at(1, 4))))
  }

  it should "count the text a join at its end builds" in {
    def limited(characters: Int): PsiLoader =
      built(Psi.builder.withTransformer("pair", pair).withSizeLimit(100, characters))
    val source = "x: \"\"\"; pair ~> join(\",\")\n  v\n  \"\"\""
    text(loaded(source, limited(5))("x")) shouldBe "ab,cd"
    errors(source, limited(4)) shouldBe List(ConcatenationTooLong(at(1, 17), 4))
  }

  "A block with a formatter" should "be caught in a cycle, and resolved once however many refer to it" in {
    errors("a: \"\"\"; keeps\n  {$a}\n  \"\"\"") shouldBe List(SubstitutionCycle(at(2, 3), "a"))
    errors("a: \"\"\"; keeps\n  {$b}\n  \"\"\"\nb: \"\"\"; keeps\n  {$a}\n  \"\"\"") shouldBe
      List(SubstitutionCycle(at(5, 3), "a"))
    errors("a: \"\"\"; keeps\n  {$missing}\n  \"\"\"\nb: $a\nc: $a") shouldBe
      List(UnresolvedSubstitution(at(2, 3), "missing"))
  }

  it should "be a scalar with nothing to look into" in {
    errors("a: \"\"\"; upper\n  v\n  \"\"\"\nb: $a.x") shouldBe List(UnresolvedSubstitution(at(4, 4), "a.x"))
  }

  it should "run below an optional substitution that finds nothing, the block standing" in {
    text(loaded("h: db\nu: \"\"\"; upper\n  jdbc:{$h}\n  \"\"\"\nu: $?missing")("u")) shouldBe "JDBC:DB"
    text(loaded("u: \"\"\"; upper\n  abc\n  \"\"\"\nu: $?missing")("u")) shouldBe "ABC"
  }

  it should "be resolved before it is wrapped, grafted or shown, which would be a bug of the loader" in {
    val formatting = Token.Formatting(None, ::(Token.Join(",", "join(\",\")", at(1, 9)), Nil), None)
    val formatted = Tree.FormattedBlock(Tree.Scalar("v", None, at(1, 4)), formatting)
    the[IllegalStateException] thrownBy wrap(Id.Root, formatted) should have message
      "An unresolved substitution at s:1:4"
    the[IllegalStateException] thrownBy Resolve.graft(formatted, at(2, 4), Path(Id.Key("b", Id.Root)), None) should
      have message "An unresolved substitution at s:1:4 grafted"
    the[IllegalStateException] thrownBy Render.value(formatted) should have message
      "An unresolved block's formatter at s:1:4"
    val written = AST.FormattedBlock(AST.Scalar("v", Some(Tag("t", at(1, 1))), at(1, 4)), formatting)
    (written.tag, written.location) shouldBe ((Some(Tag("t", at(1, 1))), at(1, 4)))
    val onNull = Tree.FormattedBlock(Tree.Null(None, at(1, 4)), formatting)
    the[IllegalStateException] thrownBy
      Resolve(Tree.Map(Vector("a"), Map("a" -> onNull), None, at(1, 1))) should have message
      "A formatter on a non-scalar at s:1:4"
  }

  "A secret a link gives" should "make what the chain gives one, and what fails after it fail by its name alone" in {
    def secret(node: h8io.cfg.INode[Id]): Boolean = node.isInstanceOf[Node.IScalar.Secret[?]]
    val root = loaded("v: x\na: \"{$v; hide ~> shown}\"\nb: \"\"\"; hide ~> shown\n  t\n  \"\"\"\nc: \"{$v; shown}\"")
    secret(root("a")) shouldBe true
    secret(root("b")) shouldBe true
    secret(root("c")) shouldBe false
    errors("v: x\na: \"{$v; hide ~> failing}\"") shouldBe List(FailedOnSecret(at(2, 18), "transformer 'failing'"))
    errors("v: x\na: \"{$v; hide ~> join(\",\")}\"") shouldBe List(FailedOnSecret(at(2, 18), "transformer 'join'"))
    errors("v: x\na: \"{$v; failing}\"") shouldBe List(TransformerFailed(at(2, 10), "failing", Problem("no")))
  }

  "A formatter inside a value marked secret" should "quote none of its arguments in an error" in {
    errors("v: x\na: !\"{$v; join(\"2\\q\")}\"") shouldBe List(InvalidEscape(at(2, 18), "***"))
    errors("v: x\na: !\"{$v; refuses}\"") shouldBe List(FailedOnSecret(at(2, 11), "transformer 'refuses'"))
    errors("v: x\na: !\"{$v; nope}\"") shouldBe List(UnknownTransformer(at(2, 11), "nope"))
    errors("v: x\na: \"{$v; refuses}\"") shouldBe List(TransformerFailed(at(2, 10), "refuses", Problem("no arguments")))
  }
}
