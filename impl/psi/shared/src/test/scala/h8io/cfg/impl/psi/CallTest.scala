package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Registering.*
import h8io.cfg.{Id, Node, Tag}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Calls in quotes, `{#name(…)}`: what they give, part of a string. */
class CallTest extends AnyFlatSpec with Matchers {
  private def at(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  private def node(text: String): Node.ISome[Id] =
    Psi.parse("d", text).fold(e => fail(e.toString), _("v")) match {
      case some: Node.ISome[?] => some
      case other => fail(other.toString)
    }

  private def giving(called: String, gives: Option[Node.ISome[Id]]): (String, Directive) =
    called -> new Directive {
      def parameters: Seq[Parameter] = Seq(Parameter("n", required = false))
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(gives.fold[Fragment](Fragment.None)(Fragment(_)))
    }

  private def parsing(called: String, text: String): (String, Directive) =
    called -> new Directive {
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(context.parse("p", text))
    }

  /** Gives its argument `n` itself. */
  private val same: (String, Directive) =
    "same" -> new Directive {
      def parameters: Seq[Parameter] = Seq(Parameter("n", required = true))
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        arguments("n") match {
          case node: Node.ISome[?] => Right(Fragment(node))
          case other => fail(other.toString)
        }
    }

  /** Formats a node as Psi writes it, counting its calls. */
  private object Shown extends NodeToString {
    var calls = 0
    val parameters: Seq[Parameter] = Nil
    def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, String]] =
      Right { node =>
        calls += 1
        Right(node match {
          case Node.IScalar(_, _, value, _) => value
          case _: Node.INull[?] => "null"
          case other => other.toString.trim
        })
      }
  }

  private val loader: PsiLoader =
    Psi.builder
      .withTransformers("shown" -> Shown)
      .withSystemProperties(Map.empty)
      .withEnvironment(Map("HOME" -> "/home/app"))
      .withDirectives(
        giving("one", Some(node("v: x"))),
        giving("null", Some(node("v: null"))),
        giving("map", Some(node("v { m: 1 }"))),
        giving("seq", Some(node("v: [1]"))),
        giving("none", None),
        parsing("parsed", "x: 1"),
        parsing("broken", "x: ["),
        parsing("subst", "x: $h"),
        giving("hosts", Some(node("v: [a, b]"))),
        same
      )
      .build
      .fold(e => fail(e.toString), identity)

  private def loaded(text: String): Node.IMap[Id.Root] = loader.parse("s", text).fold(e => fail(e.toString), identity)

  private def errors(text: String): List[PsiError] = loader.parse("s", text).fold(_.errors, _ => Nil)

  private def scalar(node: Node): Node.IScalar[?] =
    node match {
      case scalar: Node.IScalar[?] => scalar
      case other => fail(other.toString)
    }

  "A call in quotes" should "put the scalar it gives in the string, located behind the call" in {
    val root = loaded("a: \"{#env(HOME)}/logs\"\nb: @t \"\"\"\n  [{#one}]\n  \"\"\"")
    scalar(root("a")).value shouldBe "/home/app/logs"
    scalar(root("a")).location shouldBe
      ConcatenationLocation(at(1, 4), ::(DirectiveLocation(at(1, 5), "env", EnvironmentLocation("HOME")), Nil))
    scalar(root("a")).location.description shouldBe "s:1:4 (#env from environment variable HOME)"
    root("b") match {
      case Node.IScalar(_, Some(Tag("t", location)), "[x]", _) => location shouldBe at(2, 4)
      case other => fail(other.toString)
    }
  }

  it should "concatenate with substitutions, and read as the empty string when it gives nothing" in {
    val root = loaded("h: [a, b]\nx: y\na: \"<{#none}{$x}{#none(n: 1)}{$h; join(\",\")}>\"")
    scalar(root("a")).value shouldBe "<ya,b>"
    scalar(root("a")).location match {
      case ConcatenationLocation(_, parts) => parts.map(_.getClass) shouldBe
          List(classOf[ReferenceLocation], classOf[ReferenceLocation])
      case other => fail(other.toString)
    }
  }

  it should "give a scalar, anything else an error at the call with the errors of the syntax" in {
    errors("a: \"{#null}\"\nb: \"{#map}\"\nc: \"{#seq}\"\nd: \"x{#parsed}\"\ne: [") shouldBe
      List(
        DirectiveNotScalar(at(1, 5), "null"),
        DirectiveNotScalar(at(2, 5), "map"),
        DirectiveNotScalar(at(3, 5), "seq"),
        DirectiveNotScalar(at(4, 6), "parsed"),
        UnclosedBracket(at(5, 4), '[')
      )
  }

  it should "report the errors of a source it parsed, and the call's" in {
    errors("a: \"{#broken}\"") shouldBe
      List(DirectiveNotScalar(at(1, 5), "broken"), UnclosedBracket(SourceLocation("p", 1, 4), '['))
  }

  it should "be checked against its directive as every call is" in {
    errors("a: \"{#nope}\"\nb: \"{#one(m: 1)}\"\nc: \"{#env}\"") shouldBe
      List(UnknownDirective(at(1, 5), "nope"), UnknownArgument(at(2, 11), "m"), MissingArgument(at(3, 5), "name"))
  }

  it should "be expanded in a string inside blocks, sequences and blocks with markers" in {
    val root = loaded("a { b: [\"{#one}\", { c: \"{#one}\" }] }\nd: \"\"\"<\n  {#one}\n  \"\"\"")
    root.toString shouldBe "a:\n  b:\n    - x\n    - c: x\nd: x\n"
  }

  "A concatenation" should "not hold a call never expanded, which is a bug of the loader" in {
    val calling = Token.Calling(AST.Call("d", Vector.empty, at(1, 5)))
    the[IllegalStateException] thrownBy
      Resolve(
        Tree.Map(Vector("a"), Map("a" -> Tree.Concatenation(Vector(calling), None, at(1, 4))), None, at(1, 1))) should
      have message "#d at s:1:5 was never expanded"
  }

  "A call in quotes with a formatter" should "format what it gives, whatever node, the text in the string" in {
    val root = loaded(
      "a: \"<{#hosts; join(\",\")}>\"\nb: \"{#null; shown}|{#map; shown}|{#parsed; shown}|{#one; shown}\"")
    scalar(root("a")).value shouldBe "<a,b>"
    scalar(root("b")).value shouldBe "null|m: 1|x: 1|x"
    scalar(root("a")).location match {
      case ConcatenationLocation(_, List(DirectiveLocation(call, "hosts", _))) => call shouldBe at(1, 6)
      case other => fail(other.toString)
    }
  }

  it should "resolve the substitutions of a source it parsed before formatting it" in {
    scalar(loaded("h: y\na: \"{#subst; shown}\"")("a")).value shouldBe "x: y"
  }

  it should "call no transformer on nothing, which reads as the empty string" in {
    Shown.calls = 0
    scalar(loaded("a: \"<{#none; shown}>\"")("a")).value shouldBe "<>"
    scalar(loaded("h: x\na: \"<{#none(n: $h); shown}>\"")("a")).value shouldBe "<>"
    Shown.calls shouldBe 0
  }

  it should "format what a late call gives, once it is made" in {
    scalar(loaded("h: [a, b]\na: \"{#same($h); join(\"+\")}\"")("a")).value shouldBe "a+b"
    scalar(loaded("h: [a, b]\na: \"{#same(n: [$h*, c]); join(\"+\")}\"")("a")).value shouldBe "a+b+c"
  }

  it should "make a call around it late only when what it gave holds a substitution" in {
    scalar(loaded("a: #same(\"{#seq; join(\",\")}\")")("a")).value shouldBe "1"
    scalar(loaded("h: y\na: #same(\"{#subst; shown}\")")("a")).value shouldBe "x: y"
  }

  it should "report a transformer's error once resolved, after the errors of the syntax" in {
    loader.parse("s", "a: \"{#map; join(\",\")}\"").left.map(_.errors.map(_.message)) shouldBe
      Left(List("transformer 'join': what it joins is not a sequence; it is defined at s:1:5 (#map from d:1:3)"))
  }

  it should "report its formatter with the errors of the syntax, and a '*' before it" in {
    errors("a: \"{#seq; nope}\"\nb: \"{#seq*; join(\",\")}\"") shouldBe
      List(UnknownTransformer(at(1, 12), "nope"), FormattedInjection(at(2, 5)))
  }
}
