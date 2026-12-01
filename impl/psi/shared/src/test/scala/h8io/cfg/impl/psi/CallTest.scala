package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Registering.*
import h8io.cfg.{Id, Node}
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

  private val loader: PsiLoader =
    Psi.builder
      .withSystemProperties(Map.empty)
      .withEnvironment(Map("HOME" -> "/home/app"))
      .withDirectives(
        giving("one", Some(node("v: x"))),
        giving("null", Some(node("v: null"))),
        giving("map", Some(node("v { m: 1 }"))),
        giving("seq", Some(node("v: [1]"))),
        giving("none", None),
        parsing("parsed", "x: 1"),
        parsing("broken", "x: [")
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
      case Node.IScalar(_, Some("t"), "[x]", _) => succeed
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
}
