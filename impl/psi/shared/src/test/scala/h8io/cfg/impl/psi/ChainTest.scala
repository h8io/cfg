package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import h8io.reflect.Type
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ChainTest extends AnyFlatSpec with Matchers {
  private def at(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  private def transformer[I, O](params: Parameter*)(f: I => Either[TransformerError, O])(implicit i: Type[I],
      o: Type[O]): Transformer[I, O] =
    new Transformer[I, O] {
      def in: Type[I] = i
      def out: Type[O] = o
      def parameters: Seq[Parameter] = params
      def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, I => Either[TransformerError, O]] = Right(f)
    }

  private val lengthOf = transformer[String, Int]()(text => Right(text.length))
  private val twice = transformer[Int, Int]()(n => Right(n * 2))
  private val hex = transformer[Int, String]()(n => Right(Integer.toHexString(n)))
  private val upper = transformer[String, String]()(text => Right(text.toUpperCase))
  private val shown = transformer[Any, String]() {
    case scalar: Node.IScalar[?] => Right("<" + scalar.value + ">")
    case other => Right("<" + other.toString + ">")
  }
  private val same = transformer[Node.Some, Node.Some]()(Right(_))
  private val failing = transformer[Int, Int]()(_ => Left(Problem("no")))
  private val decimal = transformer[Node.Some, Int]() {
    case scalar: Node.IScalar[?] => Right(scalar.value.toInt)
    case _ => Left(Problem("no number"))
  }
  private val fromHex = transformer[Node.Some, Int]() {
    case scalar: Node.IScalar[?] => Right(Integer.parseInt(scalar.value, 16))
    case _ => Left(Problem("no number"))
  }
  private val dec = transformer[Int, String]()(n => Right(n.toString))

  private def built(builder: PsiBuilder): PsiLoader = builder.build.fold(e => fail(e.toString), identity)

  private val loader: PsiLoader = built(
    Psi.builder
      .withTransformer("length", lengthOf)
      .withTransformer("twice", twice)
      .withTransformer("hex", hex)
      .withTransformer("upper", upper)
      .withTransformer("shown", shown)
      .withTransformer("same", same)
      .withTransformer("failing", failing)
      .withTransformer("fromHex", fromHex)
      .withSystemProperties(Map.empty))

  private val defaults: PsiLoader = built(
    Psi.builder
      .withTransformer("twice", twice)
      .withTransformer("length", lengthOf)
      .withTransformer("fromHex", fromHex)
      .withDefaultDecoder(decimal)
      .withDefaultEncoder(dec)
      .withSystemProperties(Map.empty))

  private val properties: PsiLoader =
    built(Psi.builder.withTransformer("upper", upper).withSystemProperties(Map("p.a" -> "1")))

  private def value(text: String, loader: PsiLoader): String =
    loader.parse("s", text).fold(errors => fail(errors.toString), _("x")) match {
      case Node.IScalar(_, _, text, _) => text
      case other => fail(other.toString)
    }

  private def errors(text: String, loader: PsiLoader = loader): List[PsiError] =
    loader.parse("s", text).fold(_.errors, root => fail(root.toString))

  "A chain" should "give each link what the one before gave, from a string decoded by the built-in default" in {
    value("a: abcdefgh\nx: \"{$a; length ~> twice ~> hex}\"", loader) shouldBe "10"
    value("a: abc\nx: \"{$a; upper ~> upper}\"", loader) shouldBe "ABC"
    value("a: abc\nx: \"{$a;upper~>upper}\"", loader) shouldBe "ABC"
    value("a: abc\nx: \"{$a;\tupper \t~>\t upper}\"", loader) shouldBe "ABC"
  }

  it should "take what conforms to a link's type, a node to a link of `Any` with no decoder" in {
    value("a: abc\nx: \"{$a; length ~> shown}\"", loader) shouldBe "<3>"
    value("a: abc\nx: \"[{$a; shown}]\"", loader) shouldBe "[<abc>]"
  }

  it should "join what a link before gave, and give what it joined on" in {
    value("h: [a, b]\nx: \"{$h; same ~> join(\",\")}\"", loader) shouldBe "a,b"
    value("h: [a, b]\nx: \"{$h; join(\",\") ~> upper}\"", loader) shouldBe "A,B"
    value("h: [a, b]\nx: \"{$h; join(\"+\") ~> length}\"", defaults) shouldBe "3"
  }

  it should "be written back as written, after a `; `, each next link after a ` ~> `" in {
    val read = Token.Formatting(
      None,
      ::(Token.Join(",", "join(\",\")", at(1, 1)), Token.Handled("upper", "upper", at(1, 1), Right(_)) :: Nil),
      None)
    Token.written(
      Vector(Token.Formatted(Token.Reference(Path(Id.Key("h", Id.Root)), optional = false, at(1, 1)), read)),
      quoted = true) shouldBe "{$h; join(\",\") ~> upper}"
  }

  "Where its types do not meet" should "be an error at the link, with the errors of the syntax" in {
    errors("a: x\nx: \"{$a; length ~> upper}\"\ny: [") shouldBe
      List(ChainMismatch(at(2, 20), "length", "scala.Int", "upper", "java.lang.String"), UnclosedBracket(at(3, 4), '['))
    loader.check("s", "x: \"{$a; join(\",\") ~> twice ~> hex}\"") shouldBe
      List(ChainMismatch(at(1, 23), "join", "java.lang.String", "twice", "scala.Int"))
  }

  "Its ends" should "be closed by the loader's defaults, a decoder before and an encoder after" in {
    value("a: 21\nx: \"{$a; twice}\"", defaults) shouldBe "42"
    value("a: abc\nx: \"{$a; length}\"", defaults) shouldBe "3"
  }

  it should "be found by a type equal to the link's, as an alias or summoned elsewhere" in {
    type Count = Int
    val counted = built(
      Psi.builder
        .withTransformer("twice", twice)
        .withDefaultDecoder(transformer[Node.Some, Count]() {
          case scalar: Node.IScalar[?] => Right(scalar.value.length)
          case _ => Left(Problem("no text"))
        })
        .withDefaultEncoder(transformer[Count, String]()(n => Right("#" + n.toString)))
        .withSystemProperties(Map.empty))
    value("a: abc\nx: \"{$a; twice}\"", counted) shouldBe "#6"
  }

  it should "start from a decoder named in the file, rather than the default" in {
    value("a: ff\nx: \"{$a; fromHex ~> twice}\"", defaults) shouldBe "510"
  }

  it should "be an error at the link where the loader has no default for its type" in {
    errors("a: 1\nx: \"{$a; twice ~> hex}\"") shouldBe List(NoDecoder(at(2, 10), "twice", "scala.Int"))
    errors("a: abc\nx: \"{$a; upper ~> length}\"") shouldBe List(NoEncoder(at(2, 19), "length", "scala.Int"))
    errors("h: [a]\nx: \"{$h; same}\"") shouldBe
      List(NoEncoder(at(2, 10), "same", "h8io.cfg.Node.ISome[h8io.cfg.Id]"))
  }

  "A failure" should "be reported at the link, a default decoder's at the reference with where the node is" in {
    errors("a: 2\nx: \"{$a; fromHex ~> failing ~> hex}\"") shouldBe
      List(TransformerFailed(at(2, 21), "failing", Problem("no")))
    errors("a: [1]\nx: \"{$a; upper}\"") shouldBe
      List(DecoderFailed(at(2, 5), "java.lang.String", at(1, 4), NotScalar))
    errors("x: \"{#prop(p); upper}\"", properties) match {
      case List(DecoderFailed(location, "java.lang.String", DirectiveLocation(_, "prop", _), NotScalar)) =>
        location shouldBe at(1, 5)
      case other => fail(other.toString)
    }
    errors("a: x\nx: \"{$a; join(\",\") ~> upper}\"") shouldBe
      List(TransformerFailed(at(2, 10), "join", JoinNotSequence(at(1, 4))))
  }

  it should "be reported at the last link for a default encoder" in {
    val refusing = transformer[Int, String]()(_ => Left(Problem("no text")))
    val loader = built(Psi.builder.withTransformer("length", lengthOf).withDefaultEncoder(refusing))
    errors("a: abc\nx: \"{$a; length}\"", loader) shouldBe
      List(EncoderFailed(at(2, 10), "scala.Int", Problem("no text")))
  }

  it should "be shown by its name alone when what it was given held a secret, which its error may quote" in {
    errors("a: !'2'\nx: \"{$a; fromHex ~> failing ~> hex}\"") shouldBe
      List(FailedOnSecret(at(2, 21), "transformer 'failing'"))
    errors("a: ![1]\nx: \"{$a; upper}\"") shouldBe
      List(FailedOnSecret(at(2, 5), "the default decoder of java.lang.String"))
    val refusing = transformer[Int, String]()(_ => Left(Problem("no text")))
    val loader = built(Psi.builder.withTransformer("length", lengthOf).withDefaultEncoder(refusing))
    errors("a: !'abc'\nx: \"{$a; length}\"", loader) shouldBe
      List(FailedOnSecret(at(2, 10), "the default encoder of scala.Int"))
    errors("a: !x\nx: \"{$a; join(\",\")}\"".replace("!x", "!'x'")) shouldBe
      List(FailedOnSecret(at(2, 10), "transformer 'join'"))
    errors("a: !'x'\nx: \"{$a; join(\",\") ~> upper}\"") shouldBe
      List(FailedOnSecret(at(2, 10), "transformer 'join'"))
  }

  it should "be shown by its name alone inside a value marked secret, whose arguments are secret too" in {
    errors("a: 2\nx: !\"{$a; fromHex ~> failing ~> hex}\"") shouldBe
      List(FailedOnSecret(at(2, 22), "transformer 'failing'"))
    errors("a: [1]\nx: !\"{$a; upper}\"") shouldBe
      List(FailedOnSecret(at(2, 6), "the default decoder of java.lang.String"))
    val refusing = transformer[Int, String]()(_ => Left(Problem("no text")))
    val encoding = built(Psi.builder.withTransformer("length", lengthOf).withDefaultEncoder(refusing))
    errors("a: abc\nx: !\"{$a; length}\"", encoding) shouldBe
      List(FailedOnSecret(at(2, 11), "the default encoder of scala.Int"))
    errors("a: x\nx: !\"{$a; join(\",\") ~> upper}\"") shouldBe
      List(FailedOnSecret(at(2, 11), "transformer 'join'"))
    errors("a: 2\nx: !{ y: \"{$a; fromHex ~> failing ~> hex}\" }") shouldBe
      List(FailedOnSecret(at(2, 27), "transformer 'failing'"))
    val called = built(
      Psi.builder
        .withTransformer("fromHex", fromHex)
        .withTransformer("failing", failing)
        .withTransformer("hex", hex)
        .withSystemProperties(Map("p" -> "2")))
    errors("x: !\"{#prop(p); fromHex ~> failing ~> hex}\"", called) shouldBe
      List(FailedOnSecret(at(1, 28), "transformer 'failing'"))
    errors("a: p\nx: !\"{#prop($a); fromHex ~> failing ~> hex}\"", called) shouldBe
      List(FailedOnSecret(at(2, 29), "transformer 'failing'"))
  }

  "A join before the end of a chain" should "count what it builds, and fail past the limit at its name" in {
    val shrink = transformer[String, String]()(_ => Right(""))
    def limited(characters: Int): PsiLoader =
      built(
        Psi.builder.withTransformer("shrink", shrink).withSizeLimit(100, characters).withSystemProperties(Map.empty))
    val text = "h: [ab, cd]\nx: \"{$h; join(\",\") ~> shrink}\""
    value(text, limited(5)) shouldBe ""
    errors(text, limited(4)) shouldBe List(ConcatenationTooLong(at(2, 10), 4))
  }

  "A join at the end of a formatter" should
    "count its text before it builds it, each part of a string as it is found" in {
      // a sequence of a million scalars, by grafts, joined a hundred times in one string: built before being counted,
      // a hundred texts of a million characters would be held at once
      val levels = (2 to 6).map(n => s"s$n: [" + List.fill(10)(s"$$s${n - 1}*").mkString(", ") + "]")
      val first = "s1: [" + List.fill(10)("a").mkString(", ") + "]"
      val joins = "x: \"" + List.fill(100)("{$s6; join(\"\")}").mkString + "\""
      val text = ((first +: levels) :+ joins).mkString("\n")
      val loader = built(Psi.builder.withSizeLimit(10000000, 1).withSystemProperties(Map.empty))
      errors(text, loader) shouldBe List(ConcatenationTooLong(at(7, 4), 1))
      val parts = built(Psi.builder.withSizeLimit(100, 5).withSystemProperties(Map.empty))
      errors("a: abc\nb: [x, y]\nx: \"{$a}{$b; join(\",\")}\"", parts) shouldBe List(ConcatenationTooLong(at(3, 4), 5))
      value("a: ab\nb: [x, y]\nx: \"{$a}{$b; join(\"\")}\"", parts) shouldBe "abxy"
    }

  "A default" should "be one a type, take no arguments, and be called once with none when the loader is built" in {
    var calls = 0
    val counted = new Transformer[Node.Some, Int] {
      def in: Type[Node.Some] = Transformer.NodeType
      def out: Type[Int] = Type[Int]
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, Int]] = {
        calls += 1
        arguments.isEmpty shouldBe true
        Right(_ => Right(1))
      }
    }
    val loader = built(Psi.builder.withTransformer("twice", twice).withDefaultDecoder(counted).withDefaultEncoder(dec))
    value("a: x\nx: \"{$a; twice}{$a; twice}\"", loader) shouldBe "22"
    calls shouldBe 1
  }

  it should "be refused when the loader is built otherwise, every error at once" in {
    val parameter = Parameter("p", required = false)
    val decoding = new Transformer[Node.Some, Double] {
      def in: Type[Node.Some] = Transformer.NodeType
      def out: Type[Double] = Type[Double]
      def parameters: Seq[Parameter] = Seq(parameter)
      def apply(
          arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, Double]] =
        fail("called")
    }
    val refusingDecoder = refusing[Node.Some, Long]
    val encoding = new Transformer[Double, String] {
      def in: Type[Double] = Type[Double]
      def out: Type[String] = Transformer.StringType
      def parameters: Seq[Parameter] = Seq(parameter)
      def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, Double => Either[TransformerError, String]] =
        fail("called")
    }
    val refusingEncoder = refusing[Long, String]
    Psi.builder
      .withDefaultDecoder(transformer[Node.Some, String]()(_ => Right("")))
      .withDefaultDecoder(decimal)
      .withDefaultDecoder(fromHex)
      .withDefaultDecoder(decoding)
      .withDefaultDecoder(refusingDecoder)
      .withDefaultEncoder(dec)
      .withDefaultEncoder(hex)
      .withDefaultEncoder(encoding)
      .withDefaultEncoder(refusingEncoder)
      .build
      .map(_ => ()) shouldBe
      Left(
        PsiBuildErrors(::(
          DuplicateDecoder("java.lang.String"),
          List(
            DuplicateDecoder("scala.Int"),
            DecoderWithParameters("scala.Double"),
            DecoderRefused("scala.Long", Problem("refused")),
            DuplicateEncoder("scala.Int"),
            EncoderWithParameters("scala.Double"),
            EncoderRefused("scala.Long", Problem("refused"))
          )
        )))
  }

  private def refusing[I, O](implicit i: Type[I], o: Type[O]): Transformer[I, O] =
    new Transformer[I, O] {
      def in: Type[I] = i
      def out: Type[O] = o
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, I => Either[TransformerError, O]] =
        Left(Problem("refused"))
    }
}
