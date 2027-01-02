package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Registering.*
import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class LateCallTest extends AnyFlatSpec with Matchers {

  private def at(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  /** Gives its arguments as a map, `a` and `b`, both optional. */
  private object Echo extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("a", required = false), Parameter("b", required = false))

    var calls = 0

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] = {
      calls += 1
      Right(Fragment(arguments))
    }
  }

  /** Joins the text of its arguments, `a` required and `b` optional; nothing when `a` is `none`. */
  private object Cat extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("a", required = true), Parameter("b", required = false))

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      for {
        a <- Directive.text(arguments, "a")
        b <- Directive.text(arguments, "b")
      } yield
        if (a.contains("none")) Fragment.None
        else Fragment(Node.IScalar.Plain(Id.Root, None, a.mkString + b.mkString, context.location))
  }

  /** Parses its argument `text` as a source. */
  private object Source extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("text", required = true))

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      Directive.text(arguments, "text").map(text => context.parse("t", text.mkString))
  }

  /** Gives its argument `a` itself. */
  private object Same extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("a", required = true))

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      arguments("a") match {
        case node: Node.ISome[?] => Right(Fragment(node))
        case other => fail(other.toString)
      }
  }

  private def builder: PsiBuilder =
    Psi.builder
      .withDirectives("echo" -> Echo, "cat" -> Cat, "source" -> Source, "same" -> Same)
      .withTransformers("fails" -> StringToString(_ => Left(Problem("no"))), "keeps" -> StringToString.keeps)

  private val loader: PsiLoader =
    builder
      .withEnvironment(Map("HOME" -> "/home/x", "HOST" -> "db"))
      .build
      .fold(e => fail(e.toString), identity)

  private def loaded(text: String): Node.IMap[Id.Root] = loader.parse("s", text).fold(e => fail(e.toString), identity)

  private def errors(text: String): List[PsiError] = loader.parse("s", text).fold(_.errors, root => fail(root.toString))

  private def shown(text: String): String = loaded(text).toString

  "A call with a substitution among its arguments" should "be made once substitutions are resolved" in {
    shown("h: x\nk: #cat($h, \"{$h}y\")") shouldBe "h: x\nk: xxy\n"
    shown("h: x\nk: #cat(\"y{$h}\")") shouldBe "h: x\nk: yx\n"
    shown("k: #cat($a.b)\na.b: 1") shouldBe "k: 1\na:\n  b: 1\n"
    shown("k: \"<{#cat($h)}>\"\nh: x") shouldBe "k: <x>\nh: x\n"
  }

  it should "be given what an argument finds as found, a map, a sequence or null" in {
    shown("m { x: 1 }\ns: [1, 2]\nn: null\nk: #echo($m, $s)\nl: #echo($n)") shouldBe
      "m:\n  x: 1\ns:\n  - 1\n  - 2\nn: null\nk:\n  a:\n    x: 1\n  b:\n    - 1\n    - 2\nl:\n  a: null\n"
  }

  it should "pass an argument as a value, a block, a sequence, a tag and a call in it" in {
    shown("k: #echo(a: { x: @t 1, y: [2, 3] }, b: [#cat(z), $h*])\nh: [4]") shouldBe
      "k:\n  a:\n    x: @t 1\n    y:\n      - 2\n      - 3\n  b:\n    - z\n    - 4\nh:\n  - 4\n"
    shown("k: #echo(\"\"\"\n  multi\n  line\n  \"\"\")") shouldBe "k:\n  a: \"multi\\nline\"\n"
    shown("k: #echo(b {\n  x: 1\n  y: 2\n})") shouldBe "k:\n  b:\n    x: 1\n    y: 2\n"
  }

  it should "leave out an argument an optional substitution finds nothing for" in {
    shown("k: #echo($?x, 2)") shouldBe "k:\n  b: 2\n"
    errors("k: #cat($?x)") shouldBe List(MissingArgument(at(1, 4), "a"))
  }

  it should "be made where it stands, in statement position, in a sequence and injected after a key" in {
    shown("m { x: 1 }\nk { #echo($m)*, c: 2 }") shouldBe "m:\n  x: 1\nk:\n  a:\n    x: 1\n  c: 2\n"
    shown("h: x\ns: [#cat($h), - ]".replace(", - ", "")) shouldBe "h: x\ns:\n  - x\n"
    shown("h: x\nk: #echo($h)*") shouldBe "h: x\nk:\n  a: x\n"
  }

  it should "give nothing, leaving out the field or the element, and in a string the empty string" in {
    shown("n: none\nk: #cat($n)\ns: [#cat($n), 1]\nq: \"<{#cat($n)}>\"") shouldBe "n: none\ns:\n  - 1\nq: <>\n"
  }

  it should "merge with what is at its key as a substitution does" in {
    shown("h: x\nk { y: 1 }\nk: #echo($h)") shouldBe "h: x\nk:\n  y: 1\n  a: x\n"
    shown("h: x\nk: 0\nk: #echo($h)") shouldBe "h: x\nk:\n  a: x\n"
    shown("n: none\nk: 0\nk: #cat($n)") shouldBe "n: none\nk: 0\n"
    shown("h: x\nk: 0\nk: #cat($h)") shouldBe "h: x\nk: x\n"
  }

  it should "replace with a `:=` in what it gives what stands before it, as an early call does, injected or not" in {
    def all(source: String, fields: String, expected: String): Unit =
      List("#source('" + fields + "')", "#source($t)", "#source('" + fields + "')*", "#source($t)*").foreach { call =>
        withClue(call) {
          shown("t: '" + fields + "'\n" + source.replace("CALL", call)).linesIterator.drop(1)
            .mkString("\n") shouldBe expected
        }
      }
    all("k { x { old: 1 }, y: 2 }\nk: CALL", "x := { new: 1 }", "k:\n  x:\n    new: 1\n  y: 2")
    all("k { x { old: 1 } }\nk: CALL", "x: { new: 1 }", "k:\n  x:\n    old: 1\n    new: 1")
    all("k { x.z { old: 1 } }\nk: CALL", "x { z := { new: 1 } }", "k:\n  x:\n    z:\n      new: 1")
    all("k { x { old: 1 } }\nk: @u CALL\nk { x { y: 2 } }", "x := { new: 1 }", "k: @u\n  x:\n    new: 1\n    y: 2")
    all("m.x { old: 1 }\nk: $m\nk: CALL", "x := { new: 1 }",
      "m:\n  x:\n    old: 1\nk:\n  x:\n    new: 1")
    all("m.a: 1\nk { x { old: 1 } }\nk: CALL", "$m*, x := { new: 1 }", "m:\n  a: 1\nk:\n  x:\n    new: 1\n  a: 1")
    all("k: CALL", "x: 1, x := { new: 1 }", "k:\n  x:\n    new: 1")
  }

  it should "keep a secret given to it one, and check one it replaces, merged over what is at its key" in {
    shown("s: !\"p\"\nk { x { old: 1 } }\nk: #echo($s)") shouldBe
      "s: !\"***\"\nk:\n  x:\n    old: 1\n  a: !\"***\"\n"
    List("#source('x := 1')", "#source($t)", "#source('x := 1')*", "#source($t)*").foreach { call =>
      withClue(call)(errors("t: 'x := 1'\nk { x: !\"p\" }\nk: " + call) should matchPattern {
        case List(SecretOverridden(_, SourceLocation("s", 2, 9))) =>
      })
    }
  }

  it should "be looked up through, waiting for it" in {
    shown("h: x\nk: #echo($h)\nl: $k.a") shouldBe "h: x\nk:\n  a: x\nl: x\n"
  }

  it should "be made once where it stands, a graft copying what it gave" in {
    Echo.calls = 0
    shown("h: x\nk: #echo($h)\nl: $k\nm: $k") shouldBe "h: x\nk:\n  a: x\nl:\n  a: x\nm:\n  a: x\n"
    Echo.calls shouldBe 1
  }

  it should "make a cycle through its arguments a cycle of substitutions" in {
    errors("a: #cat($b)\nb: \"{$a}x\"") shouldBe List(SubstitutionCycle(at(2, 5), "a"))
  }

  it should "be an error among the fields of the root" in {
    errors("h: x\n#echo($h)*") shouldBe List(LateCallAtRoot(at(2, 1), "echo"))
  }

  it should "be late when a call in its arguments is" in {
    shown("h: x\nk: #cat(#cat($h), y)") shouldBe "h: x\nk: xy\n"
  }

  it should "make a source it parses resolve its substitutions with the rest" in {
    shown("t: 'y: $h'\nh: x\nk: #source($t)") shouldBe "t: \"y: $h\"\nh: x\nk:\n  y: x\n"
  }

  it should "report what its handler reports, in the second batch" in {
    errors("m { x: 1 }\nk: #cat($m)") shouldBe
      List(DirectiveFailed(at(2, 4), "cat", ArgumentNotScalar("a", "a map")))
  }

  it should "report its arguments against its parameters before anything is resolved" in {
    errors("k: #cat(c: $h)\nl: $nowhere") shouldBe
      List(MissingArgument(at(1, 4), "a"), UnknownArgument(at(1, 9), "c"))
  }

  it should "be early or late as its arguments, a substitution standing anywhere in them making it late" in {
    Echo.calls = 0
    shown("k: #echo({ x: #echo(1)* }, \"\"\"<\n  y\n  \"\"\")") shouldBe "k:\n  a:\n    x:\n      a: 1\n  b: y\n"
    shown("m { x: 1 }\nh: x\nk: #echo({ y: $m* }, \"y{$h}\")\nl: #echo({ $m* }, \"\"\"<\n  {$h}\n  \"\"\")") shouldBe
      "m:\n  x: 1\nh: x\nk:\n  a:\n    y:\n      x: 1\n  b: yx\nl:\n  a:\n    x: 1\n  b: x\n"
  }

  it should "inject what it gives among the elements of a sequence" in {
    shown("s: [1, 2]\nt: [0, #same($s)*, 3]") shouldBe "s:\n  - 1\n  - 2\nt:\n  - 0\n  - 1\n  - 2\n  - 3\n"
  }

  it should "stand over what is at its key, injected after it, and give nothing there" in {
    shown("h: x\nk: 0\nk: #echo($h)*") shouldBe "h: x\nk:\n  a: x\n"
    shown("n: none\nk: #cat($n)*") shouldBe "n: none\n"
  }

  it should "be merged under a block that follows it" in {
    shown("h: x\nk: #echo($h)\nk { y: 1 }") shouldBe "h: x\nk:\n  a: x\n  y: 1\n"
    shown("h: x\nk: #cat($h)\nk { y: 1 }") shouldBe "h: x\nk:\n  y: 1\n"
    shown("n: none\nk: #cat($n)\nk { y: 1 }") shouldBe "n: none\nk:\n  y: 1\n"
    errors("m { x: 1 }\nk: #cat($m)\nk { y: 1 }") shouldBe
      List(DirectiveFailed(at(2, 4), "cat", ArgumentNotScalar("a", "a map")))
  }

  it should "be a step of a block merged over what a substitution finds" in {
    shown("m { x: 1 }\nh: x\nk: $m\nk { #echo($h)*, c: 1, #echo(b: $h)* }") shouldBe
      "m:\n  x: 1\nh: x\nk:\n  x: 1\n  a: x\n  c: 1\n  b: x\n"
  }

  it should "be late in a source another late call parses" in {
    shown("t: '#echo($h)*'\nh: x\nk { #source($t)* }") shouldBe "t: \"#echo($h)*\"\nh: x\nk:\n  a: x\n"
  }

  it should "report a block's formatter that fails in an argument of an early call" in {
    errors("k: #echo(\"\"\"; fails\n  v\n  \"\"\")") shouldBe
      List(TransformerFailed(at(1, 15), "fails", Problem("no")))
  }

  it should "count what it gives against the node limit" in {
    val limited = builder.withSizeLimit(6, 100).build.fold(e => fail(e.toString), identity)
    val source = "m { a: 1, b: 2, c: 3, d: 4 }\nh: x\nk: #env(name: $h, default: $m)"
    limited.parse("s", source).left.map(_.errors.map(_.message)) shouldBe
      Left(List("'#env' gives more than 6 nodes, fragments together"))
  }

  it should "take a marked argument as late as what it marks" in {
    shown("h: x\nk: #cat(\"\"\"; keeps\n  {$h}\n  \"\"\")") shouldBe "h: x\nk: x\n"
  }

  it should "report a null given as text, and at the root, say why" in {
    errors("k: #cat(null)") shouldBe List(DirectiveFailed(at(1, 4), "cat", ArgumentNotScalar("a", "null")))
    ArgumentNotScalar("a", "null").message shouldBe "argument 'a' takes a scalar, not null"
    val root = LateCallAtRoot(at(1, 1), "echo")
    root.message shouldBe
      "'#echo' with a substitution among its arguments at the root, which every path goes through, refers to the " +
      "tree it builds"
    root.hint shouldBe Some("call it in a block, or give its arguments without a substitution")
  }

  it should "report every required argument left out, as an early call does" in {
    object Both extends Directive {
      val parameters: Seq[Parameter] = Seq(Parameter("a", required = true), Parameter("b", required = true))

      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(Fragment(arguments))
    }
    val both = Psi.builder.withDirectives("both" -> Both).build.fold(e => fail(e.toString), identity)
    List("#both()", "#both($?x, $?y)").foreach { call =>
      both.parse("s", "k: " + call).fold(_.errors, root => fail(root.toString)) shouldBe
        List(MissingArgument(at(1, 4), "a"), MissingArgument(at(1, 4), "b"))
    }
  }

  "A call that gives nothing" should "hold the place of its key, as a substitution finding nothing does" in
    List("$?no", "#cat(none)", "#cat($n)").foreach { nothing =>
      List(
        "a: 1\nb: 2\na := X\na: 3" -> "a: 3\nb: 2",
        "a: X\nb: 2\na: 3" -> "a: 3\nb: 2",
        "a := X\nb: 2\na := X\na: 3" -> "a: 3\nb: 2",
        "a: X\na: X\nb: 2\na: 3" -> "a: 3\nb: 2",
        "e {}\nm { a: 1, b: 2, a := X, $e*, a: 3 }" -> "e: {}\nm:\n  a: 3\n  b: 2",
        "m { a: 1, b: 2 }\nm { a := X }\nm { a: 3 }" -> "m:\n  a: 3\n  b: 2"
      ).foreach { case (source, expected) =>
        withClue(source + ", " + nothing) {
          shown("n: none\n" + source.replace("X", nothing)).trim shouldBe "n: none\n" + expected
        }
      }
    }

  it should "leave what a substitution finding nothing leaves, early and late" in {
    val absent = List("$?no", "#cat(none)", "#cat($n)", "#env(name: NONE, optional: true)")
    List(
      "a: 1\na: X" -> "a: 1",
      "a: X\na: 1" -> "a: 1",
      "a: 1\na := X" -> "",
      "a: 1\na := X\na: 2" -> "a: 2",
      "a { b: 1 }\na := X*" -> "",
      "a { b: 1 }\na := X\na { c: 2 }" -> "a:\n  c: 2",
      "a := X" -> "",
      "a.b: X" -> "a: {}",
      "a: 1\na.b.c: X" -> "a:\n  b: {}",
      "a { b: 1, c: 2 }\na.b := X" -> "a:\n  c: 2",
      "m { b: 1, c: 2 }\na { $m*, b := X }" -> "m:\n  b: 1\n  c: 2\na:\n  c: 2",
      "m { b: 1, c: 2 }\na: $m\na { b := X }" -> "m:\n  b: 1\n  c: 2\na:\n  c: 2",
      "a: [X, 1]" -> "a:\n  - 1",
      "a: !\"s\"\na: X" -> "a: !\"***\"",
      "a: !\"s\"\na := !X" -> "",
      "a { b: !\"s\", c: 1 }\na: !{ b := X }" -> "a:\n  c: 1"
    ).foreach { case (source, expected) =>
      absent.filterNot(_ == "$?no" && source.contains("X*")).foreach { nothing =>
        withClue(source + ", " + nothing) {
          shown("n: none\n" + source.replace("X", nothing)).trim shouldBe ("n: none\n" + expected).trim
        }
      }
    }
    absent.foreach { nothing =>
      withClue(nothing)(errors("n: none\na: !\"s\"\na := " + nothing) should matchPattern {
        case List(SecretOverridden(SourceLocation("s", 3, 6), SourceLocation("s", 2, 5))) =>
      })
    }
  }

  it should "leave the same in a source a call parses, and an early call it is an argument of early" in {
    shown("a { x: 1, y: 2 }\na: #source('x := #cat(none), z.w: #cat(none)')") shouldBe "a:\n  y: 2\n  z: {}\n"
    // late, it would refer to the tree it stands at the root of
    shown("#echo(a: { x: #cat(none), y: 1 })*") shouldBe "a:\n  y: 1\n"
    // over what is known only once resolved, a secret, nothing shows
    shown("s: v\nk: !$s\nk { p: #cat(none) }") shouldBe "s: v\nk: {}\n"
  }

  it should "count the maps its dotted key makes when a source parsed is used again" in {
    // parses its source once, and gives it again
    var parsed: Option[Fragment] = None
    object Again extends Directive {
      val parameters: Seq[Parameter] = Seq.empty

      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] = {
        if (parsed.isEmpty) parsed = Some(context.parse("t", "x.y.z: #cat(none)"))
        Right(parsed.get)
      }
    }
    def limited(nodes: Int) = {
      parsed = None
      builder.withDirective("again", Again).withSizeLimit(nodes, 1000).build.fold(e => fail(e.toString), identity)
        .parse("s", "a: #again\nb: #again").left.map(_.errors)
    }
    limited(2).map(_.toString) shouldBe Right("a:\n  x:\n    y: {}\nb:\n  x:\n    y: {}\n")
    limited(1) should matchPattern { case Left(List(FragmentTooLarge(_, "again", 1))) => }
  }

  it should "stand beside a secret that is replaced" in {
    errors("x { q: 1 }\na { $x*, b := #cat(none), c: !\"s\" }\na: y") shouldBe
      List(SecretOverridden(at(3, 4), at(2, 31)))
  }

  it should "leave a field whose value fails reported once" in {
    errors("a: !\"s\"\na := #cat()") should matchPattern { case List(_: MissingArgument) => }
  }

  "A source parsed used again" should "count what its late calls and its formatters are given" in {
    def one(f: Node.ISome[Id] => Fragment): Directive =
      new Directive {
        val parameters: Seq[Parameter] = Seq(Parameter("n", required = true))
        def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
          arguments("n") match {
            case node: Node.ISome[?] => Right(f(node))
            case other => fail(other.toString)
          }
      }
    val empty = Psi.parse("e", "").fold(e => fail(e.toString), identity)
    val keeps = new NodeToString {
      val parameters: Seq[Parameter] = Nil
      def apply(
          arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, String]] =
        Right(_ => Right("k"))
    }
    // the lowest node limit under which `text`, parsed once and given twice, loads
    def least(text: String): Int = (0 to 200).find { nodes =>
      var parsed: Option[Fragment] = None
      val again = new Directive {
        val parameters: Seq[Parameter] = Nil
        def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] = {
          if (parsed.isEmpty) parsed = Some(context.parse("t", text))
          Right(parsed.get)
        }
      }
      Psi.builder.withDirective("again", again).withDirective("drop", one(_ => Fragment(empty)))
        .withDirective("echo", one(node => Fragment(node))).withTransformer("keeps", keeps)
        .withTransformer("same", StringToString.keeps).withSizeLimit(nodes, 1000).build
        .fold(e => fail(e.toString), loader => loader).parse("s", "v: 1\na: #again\nb: #again").isRight
    }.getOrElse(fail("never loads: " + text))
    def items(n: Int): String = "[$v" + ", 1" * n + "]"
    // each with how many times an argument's element counts: once for the second use, and where an early call gave it,
    // once as it was built
    val places = Seq[(Int => String, Int)](
      (n => s"#drop(${items(n)})*", 1),
      (n => s"c: #drop(${items(n)})", 1),
      (n => s"c: #drop(${items(n)})*", 1),
      (n => s"c: !#drop(${items(n)})", 1),
      (n => s"c: #drop({ p: #drop(${items(n)}) })", 1),
      (n => s"""c: "{#drop(${items(n)}); keeps}"""", 1),
      (n => s"""c: "x{$$v}{#drop(${items(n)}); keeps}"""", 1),
      (n => s"c: \"\"\"; same\n{#drop(${items(n)}); keeps}\n\"\"\"", 1),
      (n => s"""c: "{#echo([1${", 1" * n}]); keeps}"""", 2)
    )
    for ((text, times) <- places) withClue(text(1))(least(text(11)) - least(text(1)) shouldBe 10 * times)
  }

  "A call in quotes" should "go as deep as a value, the error ending the call, not the source" in {
    val shallow = builder.withDepthLimit(2).build.fold(e => fail(e.toString), identity)
    shallow.parse("s", "k: \"{#cat(" + "[" * 9 + "]" * 9 + ")}\"\nl: [").left.map(_.errors) shouldBe
      Left(List(DepthExceeded(at(1, 12), 2, fatal = false), UnclosedBracket(at(2, 4), '[')))
  }

  it should "be an error left open past the end of its string" in {
    errors("k: \"{#cat(x\"") shouldBe List(InvalidCall(at(1, 10)))
    errors("k: \"{#cat(x, \"") shouldBe List(InvalidCall(at(1, 14)))
  }

  "#env" should "take a default of any value, and a name computed" in {
    shown("k: #env(name: $n)\nn: HOST") shouldBe "k: db\nn: HOST\n"
    shown("k: #env(name: NONE, default: { x: 1 })") shouldBe "k:\n  x: 1\n"
    errors("k: #env(name: [a])") shouldBe
      List(DirectiveFailed(at(1, 4), "env", ArgumentNotScalar("name", "a sequence")))
  }
}
