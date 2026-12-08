package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import h8io.cfg.impl.psi.Registering.*
import h8io.reflect.Type
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class TransformerTest extends AnyFlatSpec with Matchers {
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

  /** Gives what it formats, a container as its `toString` shows it, its id in front. */
  private val show: NodeToString =
    transformer() { _ =>
      Right { node =>
        val shown = node match {
          case Node.IScalar(_, _, value, _) => value
          case _: Node.INull[?] => "null"
          case other => other.toString
        }
        Right(node.id.toString + "=" + shown)
      }
    }

  private val upper: NodeToString =
    transformer() { _ =>
      Right {
        case Node.IScalar(_, _, value, _) => Right(value.toUpperCase)
        case _ => Left(Problem("no scalar"))
      }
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
      case Node.IScalar(_, _, value, _) => value
      case other => fail(other.toString)
    }

  "Transformer's types" should "be a node's and a string's, what a chain starts from and ends in" in {
    Transformer.NodeType =:= Type[Node.Some] shouldBe true
    Transformer.StringType =:= Type[String] shouldBe true
    Type[Node.Scalar] <:< Transformer.NodeType shouldBe true
    Transformer.NodeType <:< Transformer.StringType shouldBe false
    val node: Transformer[Node.Some, String] = upper
    (node.in =:= Transformer.NodeType, node.out =:= Transformer.StringType) shouldBe ((true, true))
  }

  "The built-in default decoder of String" should "give a scalar's text, and refuse anything else" in {
    val root = loaded("s: text\nn: null\nm { x: 1 }\nq: [a]")
    BuiltIn.decodeString(root("s")) shouldBe Right("text")
    BuiltIn.decodeString(root("n")) shouldBe Left(NotScalar)
    BuiltIn.decodeString(root("m")) shouldBe Left(NotScalar)
    BuiltIn.decodeString(root("q")) shouldBe Left(NotScalar)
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

  "join's errors" should "be what it joins being no sequence, or an element no scalar, null included" in {
    errors("h: a\nx: \"{$h; join(\",\")}\"") shouldBe
      List(TransformerFailed(at(2, 10), "join", JoinNotSequence(at(1, 4))))
    errors("h: [a, null]\nx: \"{$h; join(\",\")}\"") shouldBe
      List(TransformerFailed(at(2, 10), "join", JoinElementNotScalar(1, at(1, 8))))
    errors("h: [[a]]\nx: \"{$h; join(\",\")}\"") shouldBe
      List(TransformerFailed(at(2, 10), "join", JoinElementNotScalar(0, at(1, 5))))
  }

  "A loader's transformer" should "get what the path finds, resolved, at the position it is defined at" in {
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
    var transformed = 0
    val wrap = transformer(Parameter("left", required = true), Parameter("right", required = false)) { arguments =>
      val sides = arguments.toList.map(value)
      bound = sides :: bound
      Right { node =>
        transformed += 1
        Right(sides.head + value(node) + sides.lastOption.filter(_ => sides.size > 1).getOrElse(""))
      }
    }
    val root = loaded(
      "a: x\nb: \"{$a; wrap(\"<\", right: '>')}\"\nc: \"{$a; wrap(1)}{$a; wrap(left: '[')}\"",
      loader("wrap" -> wrap))
    value(root("b")) shouldBe "<x>"
    value(root("c")) shouldBe "1x[x"
    bound.reverse shouldBe List(List("<", ">"), List("1"), List("["))
    transformed shouldBe 3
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

  "A transformer that fails" should "be reported at its name, for its arguments with the syntax's errors" in {
    val refusing = transformer()(_ => Left(Problem("no arguments")))
    errors("a: \"{$x; refusing}\"\nb: [", loader("refusing" -> refusing)) shouldBe
      List(TransformerFailed(at(1, 10), "refusing", Problem("no arguments")), UnclosedBracket(at(2, 4), '['))
    errors("a: [x]\nb: \"{$a; upper}\"\nc: $b", loader("upper" -> upper)) shouldBe
      List(TransformerFailed(at(2, 10), "upper", Problem("no scalar")))
  }

  "A transformer's arguments" should "go to its parameters, the handler not called otherwise" in {
    var calls = 0
    val counted = transformer(Parameter("p", required = true)) { _ =>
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

  "An unknown transformer" should "be reported at its name" in {
    errors("a: \"{$x; nope(1)}\"") shouldBe List(UnknownTransformer(at(1, 10), "nope"))
  }

  "A builder" should "check the transformers' names and parameters" in {
    val twice =
      transformer(Parameter("p", required = true), Parameter("p", required = false))(_ => Right(_ => Right("")))
    Psi.builder.withTransformers("join" -> upper, "twice" -> twice, "upper" -> upper, "upper" -> show).build shouldBe
      Left(
        PsiBuildErrors(
          ::(DuplicateTransformer("join"),
            List(DuplicateTransformerParameter("twice", "p"), DuplicateTransformer("upper")))))
  }
}
