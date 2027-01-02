package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class CheckTest extends AnyFlatSpec with Matchers {
  "check" should "find no error in a source with none" in {
    Psi.check("s", "a: 1\nb { c: [x, y] }\n") shouldBe Nil
  }

  it should "find the errors of the syntax, in the order of their lines and columns" in {
    val errors = Psi.check("s", "a: \"x\\q\" y\nb:c\n")
    errors.map(_.location) shouldBe errors.map(_.location).sortBy(l => (l.line, l.column))
    errors.map(_.location.line).distinct shouldBe List(1, 2)
    errors should not be empty
  }

  it should "give the errors parse gives for the syntax" in {
    val text = "a = 1\nb: [x,,y]\n"
    Psi.check("s", text) shouldBe Psi.parse("s", text).fold(_.errors, root => fail(root.toString))
  }

  it should "end on a `)` that starts a line indented wrong, which is text there" in {
    Psi.check("s", "a:\n b: 1\n  )") shouldBe List(UnexpectedIndent(SourceLocation("s", 3, 3)))
  }

  it should "run no directive and resolve no substitution" in {
    Psi.check("s", "#include(file: \"missing\")*\na: $nowhere\nb: #env(name: NO_SUCH_VARIABLE_HERE)\n") shouldBe Nil
  }

  it should "report a marker that is none, and a transformer the loader does not know" in {
    val errors = Psi.check("s", "a: x\nb: \"\"\"|; bang\n  {$a; upper}\n  \"\"\"\n")
    errors.collect {
      case UnknownMarker(location, name) => (location.line, name)
      case UnknownTransformer(location, name) => (location.line, name)
    } shouldBe List(2 -> "|", 2 -> "bang", 3 -> "upper")
  }

  it should "know the transformers of its loader, on a block too" in {
    val transformer = new NodeToString {
      def parameters: Seq[Parameter] = Nil
      def apply(
          arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, String]] =
        Right(_ => Right(""))
    }
    val loader =
      Psi.builder.withTransformer("bang", StringToString.keeps).withTransformer("upper", transformer).build.fold(
        e => fail(e.toString), x => x)
    loader.check("s", "a: x\nb: \"\"\"; bang\n  {$a; upper}\n  \"\"\"\n") shouldBe Nil
  }

  it should "hold the tree to the loader's depth limit" in {
    val loader = Psi.builder.withDepthLimit(2).build.fold(e => fail(e.toString), x => x)
    loader.check("s", "a.b.c.d: 1\n") should not be empty
    Psi.check("s", "a.b.c.d: 1\n") shouldBe Nil
  }

  it should "name the source in its locations" in {
    Psi.check("app.psi", "a:b\n").map(_.location.source) shouldBe List("app.psi")
  }

  it should "not read what is nested in calls in quotes again and again at every level" in {
    val levels = 12
    List(
      ("{#d(\"", "\")}", "a: \"", "\""),
      ("{#d(a: \"", "\")}", "a: \"", "\""),
      ("{#d(\"", "\")}", "a:\n  - \"", "\""),
      ("{#d(\"", "\")}", "#d(\"", "\")*"),
      ("{#d(\"", "\")}", "a: #d(\"\"\"; t\n  ", "\n  \"\"\")"),
      ("{#d(\"", "\"); t}", "a: \"", "\""),
      // broken: a second value with no separator, a wrong bracket, a call and a string never closed
      ("{#d(x \"", "\")}", "a: \"", "\""),
      ("{#d(\"x\" \"", "\")}", "a: \"", "\""),
      ("{#d(!\"x\" \"", "\")}", "a: \"", "\""),
      ("{#d({a: \"x\" \"", "\"})}", "a: \"", "\""),
      ("{#d(\"", "\"]}", "a: \"", "\""),
      ("{#d(\"", "\"", "a: \"", "\""),
      ("{#d(\"", "", "a: \"", "")
    ).foreach { case (open, close, before, after) =>
      var made = 0
      val counted = new StringToString {
        def parameters: Seq[Parameter] = Nil
        def apply(
            arguments: Node.IMap[Id.Root]): Either[TransformerError, String => Either[TransformerError, String]] = {
          made += 1
          Right(Right(_))
        }
      }
      val loader = Psi.builder.withTransformer("t", counted).build.fold(e => fail(e.toString), identity)
      loader.check("s", before + open * levels + "{$x; t}" + close * levels + after + "\n")
      withClue(before + open + close + after)(made should (be >= 1 and be <= levels * levels))
    }
  }

  it should "report once what is wrong in a string read again" in {
    Psi.check("s", "a: \"{#d(\"{#d(\"{$x; nope}\")}\")}\"\n") shouldBe
      List(UnknownTransformer(SourceLocation("s", 1, 20), "nope"))
  }
}
