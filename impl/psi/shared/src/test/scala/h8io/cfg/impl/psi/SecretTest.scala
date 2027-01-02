package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Registering.*
import h8io.cfg.{Id, Node, Tag}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class SecretTest extends AnyFlatSpec with Matchers {
  private def at(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  /** Gives its arguments as a map, `a` and `b`, both optional. */
  private object Echo extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("a", required = false), Parameter("b", required = false))

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      Right(Fragment(arguments))
  }

  /** Gives the text of its argument `a`, plain. */
  private object Plain extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("a", required = true))

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      Directive.text(arguments, "a").map(a => Fragment(Node.IScalar.Plain(Id.Root, None, a.mkString, context.location)))
  }

  /** Gives a secret scalar of its own, whatever it is given. */
  private object Hidden extends Directive {
    val parameters: Seq[Parameter] = Seq.empty

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      Right(Fragment(Node.IScalar.Secret(Id.Root, None, "s3cr3t", context.location)))
  }

  /** Gives its argument `a`, a sequence, as it is. */
  private object Elements extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("a", required = true))

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      Right(Fragment(arguments("a").asInstanceOf[Node.ISome[Id]]))
  }

  /** Parses its argument `text` as a source. */
  private object Parse extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("text", required = true))

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      Directive.text(arguments, "text").map(text => context.parse("t", text.mkString))
  }

  /** Gives the length of a node as written. */
  private object Length extends NodeToString {
    val parameters: Seq[Parameter] = Seq.empty

    def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, String]] =
      Right(node => Right(node.toString.length.toString))
  }

  private val loader: PsiLoader =
    Psi.builder
      .withDirectives("echo" -> Echo, "plain" -> Plain, "hidden" -> Hidden, "elements" -> Elements, "parse" -> Parse)
      .withTransformers(
        "quotes" -> StringToString(text => Left(Problem(text))),
        "same" -> StringToString(Right(_)),
        "length" -> Length
      )
      .withEnvironment(Map("USER" -> "admin"))
      .build
      .fold(e => fail(e.toString), identity)

  private def loaded(text: String): Node.IMap[Id.Root] = loader.parse("s", text).fold(e => fail(e.toString), identity)

  private def errors(text: String): List[PsiError] = loader.parse("s", text).fold(_.errors, root => fail(root.toString))

  /** The paths of the scalars of `node`, each with its text and whether it is secret, in order. */
  private def scalars(node: h8io.cfg.INode[?]): List[(String, String, Boolean)] =
    node match {
      case scalar: Node.IScalar[?] => List((scalar.id.path, scalar.value, scalar.isInstanceOf[Node.IScalar.Secret[?]]))
      case map: Node.IMap[?] => map.iterator.toList.flatMap(scalars)
      case seq: Node.ISeq[?] => seq.iterator.toList.flatMap(scalars)
      case _ => Nil
    }

  /** The paths of the secret scalars of `text`, loaded. */
  private def secrets(text: String): List[String] = scalars(loaded(text)).collect { case (path, _, true) => path }

  "A value written after a '!'" should "be a secret scalar, its text kept and never written out" in {
    loaded("a: !\"p@ss\"")("a") shouldBe Node.IScalar.Secret(Id.Key("a", Id.Root), None, "p@ss", at(1, 5))
    loaded("a: !\"p@ss\"\nb: x").toString shouldBe "a: !\"***\"\nb: x\n"
    loaded("a: [!\"p@ss\"]")("a").toString shouldBe "- !\"***\""
  }

  it should "be in quotes of any kind" in {
    for (value <- List("!\"x\"", "!'x'", "!\"\"\"\n  x\n  \"\"\"", "!'''\n  x\n  '''"))
      scalars(loaded("a: " + value)) shouldBe List(("a", "x", true))
  }

  it should "take the tag written before the '!'" in {
    val a = loaded("a: @t !\"x\"")("a")
    a shouldBe Node.IScalar.Secret(Id.Key("a", Id.Root), Some(Tag("t", at(1, 4))), "x", at(1, 8))
    loaded("a: @t !\"x\"").toString shouldBe "a: @t !\"***\"\n"
  }

  it should "leave a bare value, which it touches, as text" in {
    scalars(loaded("a: !hunter2\nb: x!y\nc: [!]")) shouldBe
      List(("a", "!hunter2", false), ("b", "x!y", false), ("c[0]", "!", false))
  }

  "A map or a sequence written after a '!'" should "have every scalar in it secret, its keys and length shown" in {
    val text = "a: !{ u: x, p: y, n: null, s: [1, { q: 2 }], e: {}, f: [] }"
    scalars(loaded(text)) shouldBe List(("a.u", "x", true), ("a.p", "y", true), ("a.s[0]", "1", true),
      ("a.s[1].q", "2", true))
    loaded(text)("a").asInstanceOf[Node.IMap[?]]("n") shouldBe a[Node.INull[?]]
    loaded(text).toString shouldBe
      "a:\n  u: !\"***\"\n  p: !\"***\"\n  n: null\n  s:\n    - !\"***\"\n    - q: !\"***\"\n  e: {}\n  f: []\n"
    secrets("a: ![x, [y]]") shouldBe List("a[0]", "a[1][0]")
  }

  it should "be a block below a '!' ending the line of its key or its '- '" in {
    secrets("a: !\n  u: x\n  p: y\nb: z") shouldBe List("a.u", "a.p")
    secrets("a:\n  - !\n    u: x\n  - y") shouldBe List("a[0].u")
    secrets("a: @t !\n  - x") shouldBe List("a[0]")
    loaded("a: @t !\n  - x")("a").asInstanceOf[Node.ISome[?]].tag shouldBe Some(Tag("t", at(1, 4)))
  }

  it should "have what its injections and calls bring secret" in {
    secrets("x { u: 1 }\na: !{ $x*, v: 2 }") shouldBe List("a.u", "a.v")
    secrets("a: !{ #echo(a: 1)*, v: 2 }") shouldBe List("a.a", "a.v")
    secrets("s: 1\na: !{ #echo(a: $s)*, v: 2 }") shouldBe List("a.a", "a.v")
  }

  it should "merge with what stands before it field by field, only what it brings secret" in {
    scalars(loaded("a { u: x, v: y }\na: !{ u: z }")) shouldBe List(("a.u", "z", true), ("a.v", "y", false))
    scalars(loaded("a: !{ u: x }\na { v: y }")) shouldBe List(("a.u", "x", true), ("a.v", "y", false))
  }

  "A substitution" should "carry a secret it finds to where it is grafted" in {
    secrets("a: !\"x\"\nb: $a") shouldBe List("a", "b")
    secrets("a: !{ u: x }\nb: $a\nc: $a.u") shouldBe List("a.u", "b.u", "c")
  }

  it should "find what it finds secret when written after a '!', the node it found left as it is" in {
    secrets("a: x\nb: !$a") shouldBe List("b")
    secrets("a { u: x, v: [y] }\nb: !$a\nc: $b.u\nd: $b.v") shouldBe List("b.u", "b.v[0]", "c", "d[0]")
    // looked up through again and again, the same
    secrets("a { u: x }\nb: !$a\nc: $b.u\nd: $b.u") shouldBe List("b.u", "c", "d")
    secrets("a: !$?missing\nb: x") shouldBe Nil
  }

  it should "merge what it finds over what stands before it, only what it finds secret" in {
    scalars(loaded("x { u: 1 }\na { v: 2 }\na: !$x")) shouldBe List(("x.u", "1", false), ("a.v", "2", false),
      ("a.u", "1", true))
    scalars(loaded("x: 1\na: 2\na: !$x")) shouldBe List(("x", "1", false), ("a", "1", true))
    scalars(loaded("a: 2\na: !$?missing")) shouldBe List(("a", "2", false))
    scalars(loaded("x { u: 1 }\na: !$x\na { v: 2 }")) shouldBe List(("x.u", "1", false), ("a.u", "1", true),
      ("a.v", "2", false))
    // what an injection after a key or a late call puts, a sequence or a map, merged over a map
    secrets("x: [1]\na { v: 2 }\na: !$x*") shouldBe List("a[0]")
    secrets("x { u: 1 }\na { v: 2 }\na: !$x*") shouldBe List("a.u")
    secrets("s: 1\na { v: 2 }\na: !#echo(a: $s)") shouldBe List("a.a")
    secrets("s: 1\na { v: 2 }\na: !#plain($s)") shouldBe List("a")
  }

  "An injection written after a '!'" should "put what it finds secret among fields, and the rest as it is" in {
    scalars(loaded("a { u: x }\nb { !$a*, v: y }")("b")) shouldBe List(("b.u", "x", true), ("b.v", "y", false))
    scalars(loaded("a { u: x }\nb:\n  !$a*\n  v: y")("b")) shouldBe List(("b.u", "x", true), ("b.v", "y", false))
    secrets("a { u: x }\nb { !$?missing*, v: y }") shouldBe Nil
  }

  it should "put the elements it finds secret among elements" in {
    scalars(loaded("a: [x, y]\nb: [!$a*, z]")("b")) shouldBe List(("b[0]", "x", true), ("b[1]", "y", true),
      ("b[2]", "z", false))
    secrets("a: [x]\nb:\n  - !$a*\n  - z\nc: $b[1]") shouldBe List("b[0]")
    secrets("b: [!$?missing, z]\nc: $b[0]") shouldBe Nil
    secrets("a: x\nb: [!$?a, z]\nc: $b[1]") shouldBe List("b[0]")
  }

  it should "put what it finds secret after a key" in {
    secrets("a { u: x }\nb: !$a*") shouldBe List("b.u")
    secrets("a: [x]\nb: !$a*") shouldBe List("b[0]")
  }

  "A string" should "be secret whole with a secret part" in {
    secrets("a: !\"x\"\nb: \"u{$a}v\"\nc: \"u{$?missing}\"") shouldBe List("a", "b")
    loaded("a: !\"x\"\nb: \"u{$a}v\"")("b").asInstanceOf[Node.IScalar[?]].value shouldBe "uxv"
    secrets("a: x\nb: !\"u{$a}\"") shouldBe List("b")
  }

  it should "be secret with what a formatter made of a secret" in {
    secrets("a: ![x, y]\nb: \"{$a; join(',')}\"") shouldBe List("a[0]", "a[1]", "b")
    secrets("a: [x, !\"y\"]\nb: \"{$a; join(',')}\"") shouldBe List("a[1]", "b")
    secrets("a: [x, y]\nb: \"{$a; join(',')}\"") shouldBe Nil
  }

  "What a call gives" should "be secret whole when an argument held a secret" in {
    secrets("a: #echo(a: !\"x\", b: y)") shouldBe List("a.a", "a.b")
    secrets("a: #echo(a: x, b: y)") shouldBe Nil
    secrets("s: !\"x\"\na: #echo(a: $s, b: y)") shouldBe List("s", "a.a", "a.b")
  }

  it should "be secret given by a call with a secret argument, early or late, in any place" in {
    // in a value
    secrets("a: #plain(!\"x\")") shouldBe List("a")
    secrets("s: !\"x\"\na: #plain($s)") shouldBe List("s", "a")
    secrets("s: x\na: #plain($s)") shouldBe Nil
    // among fields
    secrets("b { #echo(a: !\"x\")*, v: y }") shouldBe List("b.a")
    secrets("s: !\"x\"\nb { #echo(a: $s)*, v: y }") shouldBe List("s", "b.a")
    // among elements
    secrets("b: [#elements(![x, y])*, z]") shouldBe List("b[0]", "b[1]")
    secrets("s: ![x]\nb: [#elements($s)*, z]") shouldBe List("s[0]", "b[0]")
    // after a key
    secrets("b: #echo(a: !\"x\")*") shouldBe List("b.a")
    secrets("s: !\"x\"\nb: #echo(a: $s)*") shouldBe List("s", "b.a")
    // in quotes
    secrets("a: \"<{#plain(!'x')}>\"") shouldBe List("a")
    secrets("s: !\"x\"\na: \"<{#plain($s)}>\"") shouldBe List("s", "a")
    secrets("a: \"<{#elements(!['x']); join(',')}>\"") shouldBe List("a")
    secrets("s: ![x]\na: \"<{#elements($s); join(',')}>\"") shouldBe List("s[0]", "a")
  }

  it should "be secret when written after a '!', in any place" in {
    secrets("a: !#plain(x)") shouldBe List("a")
    secrets("s: x\na: !#plain($s)") shouldBe List("a")
    secrets("b { !#echo(a: x)*, v: y }") shouldBe List("b.a")
    secrets("s: x\nb { !#echo(a: $s)*, v: y }") shouldBe List("b.a")
    secrets("b: [!#elements([x])*, z]") shouldBe List("b[0]")
    secrets("s: [x]\nb: [!#elements($s)*, z]") shouldBe List("b[0]")
    secrets("b: !#echo(a: x)*") shouldBe List("b.a")
    secrets("b: !#env(USER)") shouldBe List("b")
  }

  it should "be secret when a source a call parses marks it" in {
    secrets("a: #parse(\"b: !{ c: x, d: [y] }\")") shouldBe List("a.b.c", "a.b.d[0]")
    secrets("#parse(\"b: !'x'\")*") shouldBe List("b")
  }

  it should "be secret in a source a call parsed once and gives again, counted again" in {

    /** Gives the same source, parsed once, on every call. */
    object Again extends Directive {
      val parameters: Seq[Parameter] = Seq.empty
      private var parsed: Option[Fragment] = None

      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(parsed.getOrElse {
          val fragment = context.parse("t", "b: !{ c: x }")
          parsed = Some(fragment)
          fragment
        })
    }
    val again = Psi.builder.withDirective("again", Again).build.fold(e => fail(e.toString), identity)
    again.parse("s", "a: #again()\nd: #again()").fold(e => fail(e.toString), root => scalars(root)) shouldBe
      List(("a.b.c", "x", true), ("d.b.c", "x", true))
  }

  it should "be as the handler built it otherwise, a secret it built kept" in {
    secrets("b: #env(USER)") shouldBe Nil
    secrets("a: #hidden()\nb: \"<{#hidden()}>\"") shouldBe List("a", "b")
  }

  "A '!'" should "be refused twice, before a tag, or before a bare value" in {
    errors("a: !!\"x\"") shouldBe List(SecondSecret(at(1, 5)))
    errors("a: !@t \"x\"") shouldBe List(SecretBeforeTag(at(1, 5)))
    errors("a: !!x") shouldBe List(SecretBareValue(at(1, 4), "'***'"))
  }

  "An error inside a value marked secret" should "name no character of it" in {
    errors("a: !\"x\u0001y\"") shouldBe List(CharacterInSecret(at(1, 7), CharacterInSecret.Control))
    errors("a: !\"x\u2028y\"") shouldBe List(CharacterInSecret(at(1, 7), CharacterInSecret.LineBreak))
    errors("a: !\"x\u200By\"") shouldBe List(CharacterInSecret(at(1, 7), CharacterInSecret.Invisible))
    errors("a: ![x\u00A0]") shouldBe List(CharacterInSecret(at(1, 7), CharacterInSecret.Whitespace))
    errors("a: \"x\u0001y\"") shouldBe List(ControlCharacter(at(1, 6), '\u0001'))
  }

  it should "quote no text of it" in {
    errors("a: !\"p\\qs\"") shouldBe List(InvalidEscape(at(1, 7), "***"))
    errors("a: ![x y]") shouldBe List(MissingSeparator(at(1, 8), "'***'"))
    errors("a: !{ b: \"p\" \"q\" }") shouldBe List(MissingSeparator(at(1, 14), "a quoted string \"***\""))
    errors("a: !\n  b: foo bar") shouldBe List(SpaceInValue(at(2, 10), "***"))
    errors("a: !\"{#plain('p' 'q')}\"") shouldBe List(MissingSeparator(at(1, 18), "a quoted string \"***\""))
    errors("a: !{ b: 1 [] }") shouldBe List(MissingSeparator(at(1, 12), "'['"))
    errors("a: [x y]") shouldBe List(MissingSeparator(at(1, 7), "'y'"))
    errors("a: !\"x\"\nb: [x y]") shouldBe List(MissingSeparator(at(2, 7), "'y'"))
  }

  it should "quote no key and no name read where its text may stand" in {
    errors("a: !{ \"p\" }") shouldBe List(QuotedKey(at(1, 7), "***"))
    errors("a: !{ b.\"p\": 1 }") shouldBe List(QuotedKey(at(1, 9), "***"))
    errors("a: !{ b.$p: 1 }") shouldBe List(InvalidKey(at(1, 9), "***"))
    errors("a: !{ p!: 1 }") shouldBe List(InvalidKey(at(1, 7), "***"))
    errors("a: !{ b p }") shouldBe List(ExpectedColon(at(1, 9), "'***'"))
    errors("a: !{ b #p }") shouldBe List(ExpectedColon(at(1, 9), "'#***'"))
    errors("a: !{ b: 1 @p }") shouldBe List(MissingSeparator(at(1, 12), "'@***'"))
    errors("a: !{ b: 1 $p* }") shouldBe List(MissingSeparator(at(1, 12), "'***'"))
  }

  it should "quote no marker of a block" in {
    List("$%", "007", "9 9", "<9").foreach { markers =>
      val found = errors("a: !\"\"\"" + markers + "\n         p\n         \"\"\"")
      withClue(markers)(found should not be empty)
      withClue(markers)(found.foreach(_ shouldBe a[InvalidMarker]))
    }
    errors("a: \"\"\"$%\np\n\"\"\"") shouldBe List(UnknownMarker(at(1, 7), "$%"))
  }

  "An error after a value marked secret" should "quote nothing up to the end of the line" in {
    errors("a: !\"p\"q\"") shouldBe
      List(MissingSeparator(at(1, 8), "'***'"), QuoteInUnquotedScalar(at(1, 9)))
    errors("a: !\"p\" q") shouldBe List(MissingSeparator(at(1, 9), "'***'"))
    errors("a: !'p' \"q\"") shouldBe List(MissingSeparator(at(1, 9), "a quoted string \"***\""))
    errors("a: !\"p\"#q") shouldBe List(MissingSeparator(at(1, 8), "'#***'"))
    errors("a: !\"p\"@q") shouldBe List(MissingSeparator(at(1, 8), "'@***'"))
    errors("a: !{ b: 1 } q") shouldBe List(MissingSeparator(at(1, 14), "'***'"))
    errors("a: [!\"p\" q]") shouldBe List(MissingSeparator(at(1, 10), "'***'"))
    errors("a: [!\"p\" \"\\q\"]") shouldBe
      List(MissingSeparator(at(1, 10), "a quoted string \"***\""), InvalidEscape(at(1, 11), "***"))
    errors("a: !\"p\"\u00A0") shouldBe List(CharacterInSecret(at(1, 8), CharacterInSecret.Whitespace))
    errors("a: !\"\"\"\n  p\n  \"\"\" q") shouldBe List(MissingSeparator(at(3, 7), "'***'"))
  }

  it should "quote nothing past a separator on that line either, nor after a value that is wrong itself" in {
    errors("a: !\"p\"q,r!: s") shouldBe List(MissingSeparator(at(1, 8), "'***'"), InvalidKey(at(1, 10), "***"))
    errors("a: !\"p\", b: !\"q\", c: r s") shouldBe List(SpaceInValue(at(1, 24), "***"))
    errors("a: !!p q, r s") shouldBe List(SecretBareValue(at(1, 4), "'***'"), ExpectedColon(at(1, 13), "'***'"))
  }

  it should "quote nothing after one among the arguments of a call in quotes" in {
    errors("a: [\"{#plain(!'p')}\", q r]") shouldBe List(MissingSeparator(at(1, 25), "'***'"))
    errors("a: \"{#plain(!'p'q)}\"") shouldBe List(MissingSeparator(at(1, 17), "'***'"))
  }

  it should "quote nothing of the rest of a string that holds such a call" in {
    errors("a: \"{#plain(!'p')}\\q\"") shouldBe List(InvalidEscape(at(1, 19), "***"))
    errors("a: \"{#plain(!'p')}\u0001\"") shouldBe List(CharacterInSecret(at(1, 19), CharacterInSecret.Control))
    errors("\"{#plain(!'p')}q\": 1") shouldBe List(QuotedKey(at(1, 1), "***"))
    errors("a: \"\\q{#plain(!'p')}\"") shouldBe List(InvalidEscape(at(1, 5), "\\q"))
    errors("a: \"\"\"\n  {#plain(!'p')}\\q\n  \\r\\s\n  \"\"\"") shouldBe
      List(InvalidEscape(at(2, 17), "***"), InvalidEscape(at(3, 5), "\\s"))
  }

  it should "quote what a comment that starts there holds on the lines after it" in {
    errors("a: !\"p\" /*\u0001\n  \u0001\n*/") shouldBe
      List(CharacterInSecret(at(1, 11), CharacterInSecret.Control), ControlCharacter(at(2, 3), '\u0001'))
    errors("a: !\"p\"\n/** \u0001 */ b: 1") shouldBe List(ControlCharacter(at(2, 5), '\u0001'))
  }

  it should "quote nothing of a block that starts there, on any line of it" in {
    errors("a: !\"p\", b: \"\"\"\n  \\q\n  \"\"\"") shouldBe List(InvalidEscape(at(2, 3), "***"))
  }

  it should "quote what stands on the lines after it" in {
    errors("a: !\"p\"\nb!: 1") shouldBe List(InvalidKey(at(2, 1), "b!"))
    errors("a: !\n  b: \"p\"\nc!: 1") shouldBe List(InvalidKey(at(3, 1), "c!"))
    errors("a: !{\n  b: 1\n}\nc d") shouldBe List(ExpectedColon(at(4, 3), "'d'"))
  }

  "A call or an injection marked among fields" should "have its errors quote nothing, up to the end of the line" in {
    errors("a { !#plain(\"x\" p)* }") shouldBe List(MissingSeparator(at(1, 17), "'***'"))
    errors("a { !#plain(a: { \"p\" })* }") shouldBe List(QuotedKey(at(1, 18), "***"))
    errors("a { !#plain(\"\\q\")* }") shouldBe List(InvalidEscape(at(1, 14), "***"))
    errors("a { !#echo(x)* p }") shouldBe List(MissingSeparator(at(1, 16), "'***'"))
    errors("a { !$b* p }") shouldBe List(MissingSeparator(at(1, 10), "'***'"))
    errors("a {\n  !\n  b!: 1\n}") should contain(InvalidKey(at(3, 3), "b!"))
  }

  "A formatter in an argument of a call marked" should "fail by its name alone, whatever it is given" in {
    List(
      "#plain(\"{$x; quotes}\")",
      "#plain(\"{#plain(1); quotes}\")",
      "#plain(\"\"\"; quotes\n  p\n  \"\"\")",
      "#echo(\"\"\"; quotes\n  p\n  \"\"\", $x)",
      "#plain(a: { b: [\"{$x; quotes}\"] })"
    ).foreach { call =>
      List("a: !" + call, "a { !" + call + "* }", "a: !{ b: " + call + " }", "a: ![" + call + "]").foreach { source =>
        withClue(source)(errors(source + "\nx: 1") should matchPattern {
          case List(FailedOnSecret(_, "transformer 'quotes'")) =>
        })
      }
    }
    errors("a: #plain(\"{$x; quotes}\")\nx: 1") should matchPattern { case List(_: TransformerFailed) => }
  }

  "A formatter in a source a call marked reads" should "fail by its name alone" in
    List("#parse('y: 1, b: \"{$a.y; quotes}\"')", "#parse($t)").foreach { call =>
      List(call, call + "*").foreach { call =>
        withClue(call)(errors("a: !" + call + "\nt: 'y: 1, b: \"{$a.y; quotes}\"'") should matchPattern {
          case List(FailedOnSecret(_, "transformer 'quotes'")) =>
        })
      }
    }

  "A secret given by a call injected after a key" should "be replaced by a secret, as with no '*'" in {
    List("#parse('p: !\"x\"')", "#parse('p: !\"x\"')*").foreach { call =>
      List("k := { p: y }", "k: y", "k: [y]", "k: { p: y }").foreach { later =>
        withClue(call + ", " + later)(errors("k: " + call + "\n" + later) should matchPattern {
          case List(_: SecretOverridden) =>
        })
      }
      secrets("k: " + call + "\nk := !{ p: y }") shouldBe List("k.p")
    }
    errors("k { p: !\"x\" }\nk { #parse('p: #echo(a: 1)*')* }") should matchPattern {
      case List(_: SecretOverridden) =>
    }
    secrets("k { p: !\"x\" }\nk { #parse('p: !#echo(a: 1)*')* }") shouldBe List("k.p.a")
    // over what is known only once resolved, the block kept as written
    List("", "*").foreach { star =>
      secrets("s: v\nk: !$s\nk { p: #parse('q: !\"1\"')" + star + " }") shouldBe List("k.p.q")
      errors("s: v\nk: !$s\nk { p: #parse('q: 1')" + star + " }") should matchPattern {
        case List(_: SecretOverridden) =>
      }
      // and in a map a substitution finds, not resolved yet
      secrets("s: v\nm { p: #parse('q: !\"1\"')" + star + " }\nk: !$s\nk: $m") shouldBe List("m.p.q", "k.p.q")
      errors("s: v\nm { p: #parse('q: 1')" + star + " }\nk: !$s\nk: $m") should matchPattern {
        case List(_: SecretOverridden) =>
      }
    }
  }

  "A value a call marked gives" should "be merged over what is at its key, which stays as it was" in
    List("#parse('b: 1')", "#parse($t)", "#parse('b: 1')*", "#parse($t)*").foreach { call =>
      withClue(call)(scalars(loaded("a { c: 2 }\na: !" + call + "\nt: 'b: 1'")) shouldBe
        List(("a.c", "2", false), ("a.b", "1", true), ("t", "b: 1", false)))
    }

  it should "have one part refer to another, as one not marked does" in {
    List("#parse('b: 1, c: $a.b')", "#parse($t)", "#parse('b: 1, c: $a.b')*", "#parse($t)*").foreach { call =>
      withClue(call)(scalars(loaded("a: !" + call + "\nt: 'b: 1, c: $a.b'\nd: $a.b")) shouldBe
        List(("a.b", "1", true), ("a.c", "1", true), ("t", "b: 1, c: $a.b", false), ("d", "1", true)))
    }
    errors("a: !#parse($t)\nt: 'b: $a.b'") should matchPattern { case List(_: SubstitutionCycle) => }
  }

  "An argument" should "take no '*' after a '!' either" in {
    errors("m { x: 1 }\na: #plain(!$m*)") shouldBe List(InjectedArgument(at(2, 12)))
    errors("a: #plain(a: !#plain(1)*)") shouldBe List(InjectedArgument(at(1, 15)))
    secrets("m { x: 1 }\na: #echo({ !$m* })") shouldBe List("a.a.x")
  }

  "A map or a sequence" should "be no Product, its fields showing the secrets in it, and equal by what it holds" in {
    val source = "a { b: !\"x\" }\nc: [!\"y\"]"
    List("a", "c").foreach { key =>
      val node: Any = loaded(source)(key)
      node.isInstanceOf[Product] shouldBe false
      node shouldBe loaded(source)(key)
      node.hashCode shouldBe loaded(source)(key).hashCode
      node should not be loaded("a { b: !\"z\" }\nc: [!\"z\"]")(key)
      node should not be "a"
    }
  }

  "A secret replaced through layers" should "be told by the steps of what replaces it too" in {
    errors("p: !\"a\"\np: $?absent\np: { k: x }") shouldBe List(SecretOverridden(at(3, 4), at(1, 5)))
    errors("x: a\np: !$x\np: { k: x }") shouldBe List(SecretOverridden(at(3, 4), at(2, 5)))
    secrets("p: !\"a\"\np: $?absent\np: !{ k: x }") shouldBe List("p.k")
    secrets("p: !\"a\"\np: $?absent\np: { k: !'0', !#echo(a: x)*, j: !{ i: !\"1\" }, s: ![!\"2\"], n: null }") shouldBe
      List("p.k", "p.a", "p.j.i", "p.s[0]")
  }

  "A '!' inside a value marked secret" should "mark it once, an injection among elements still one" in {
    loaded("a: [x, y]\nb: ![!$a*, z]").toString shouldBe
      "a:\n  - x\n  - y\nb:\n  - !\"***\"\n  - !\"***\"\n  - !\"***\"\n"
    secrets("b: !{ c: !\"x\" }") shouldBe List("b.c")
  }

  "A call inside a value marked secret" should "be as one given a secret: fail by its name, and hide where it read" in {
    def where(node: h8io.cfg.INode[?]): String =
      node match {
        case some: Node.ISome[?] => some.location.description
        case other => fail(other.toString)
      }
    errors("a: !{ b: #env(foo, optional: maybe) }") shouldBe List(FailedOnSecret(at(1, 10), "'#env'"))
    errors("a: !{ b: #env(NOPE) }") shouldBe List(FailedOnSecret(at(1, 10), "'#env'"))
    errors("m { x: 1 }\na: !{ b: #plain(a: $m) }") shouldBe List(FailedOnSecret(at(2, 10), "'#plain'"))
    errors("a: ![#plain(a: { x: 1 })*]") shouldBe List(FailedOnSecret(at(1, 6), "'#plain'"))
    errors("c { !#plain(a: { x: 1 })* }") shouldBe List(FailedOnSecret(at(1, 6), "'#plain'"))
    HiddenOrigin.toString shouldBe "***"
    where(loaded("a: !#env(USER)")("a")) shouldBe "s:1:5 (#env from ***)"
    where(loaded("a: #env(USER)")("a")) shouldBe "s:1:4 (#env from environment variable USER)"
    loaded("a: #echo(a: !'x')")("a") match {
      case m: Node.IMap[?] => where(m("a")) should (include("***") and not include "1:13")
      case other => fail(other.toString)
    }
    loaded("a: ![#elements(a: [x])*]")("a") match {
      case s: Node.ISeq[?] => where(s(0)) shouldBe "s:1:6 (#elements from ***)"
      case other => fail(other.toString)
    }
    where(loaded("a: \"<{#plain(a: !'x')}>\"")("a")) should include("***")
  }

  "A handler given a secret" should "fail by its name alone" in {
    errors("a: #plain(a: !{ x: 1 })") shouldBe List(FailedOnSecret(at(1, 4), "'#plain'"))
    errors("p: !{ x: 1 }\na: #plain(a: $p)") shouldBe List(FailedOnSecret(at(2, 4), "'#plain'"))
    errors("a: #parse(!\"b: c d\")") shouldBe List(FailedOnSecret(at(1, 4), "'#parse'"))
    errors("a: #parse(\"b: c d\")") shouldBe List(SpaceInValue(SourceLocation("t", 1, 6), "d"))
    secrets("a: #parse(!\"b: c\")") shouldBe List("a.b")
    errors("a: #plain(a: { x: 1 })") match {
      case List(DirectiveFailed(location, "plain", _)) => location shouldBe at(1, 4)
      case other => fail(other.toString)
    }
  }

  it should "be found where nothing else may stand, and told by its sign" in {
    errors("a.!\"x\": 1").map(_.message) shouldBe List("expected a key, found '!'")
    errors("b: @t\n  @u !\"x\"") shouldBe List(SecondTag(at(2, 3)))
    errors("b: [!#missing()*]") shouldBe List(UnknownDirective(at(1, 6), "missing"))
  }

  it should
    "count a line it ends, its value in a block below, as a level, so that no chain of them overflows the stack" in {
      val deep = (1 to 2000).map(i => "  " * i + "- !").mkString("\n") + "\n" + "  " * 2001 + "- x"
      errors("a:\n" + deep).map(_.getClass) shouldBe List(classOf[DepthExceeded])
    }

  it should "mark among fields only an injection" in {
    errors("b { !\"x\" }") shouldBe List(SecretAmongFields(at(1, 5)))
    errors("b { !#plain(x) }") shouldBe List(UnmarkedInjection(at(1, 6)))
    errors("b:\n  !\"x\"\n  v: y") shouldBe List(ValueAmongFields(at(2, 3)))
  }

  "A secret replaced" should "be replaced by a value marked secret, or null" in {
    secrets("p: !\"a\"\np: !\"b\"") shouldBe List("p")
    loaded("p: !\"a\"\np: null")("p") shouldBe a[Node.INull[?]]
    secrets("p: !\"a\"\np := !\"b\"\nq: ![1]\nq: ![2]\nr: !{ s: 1 }\nr: !{ s: 2 }") shouldBe List("p", "q[0]", "r.s")
    errors("p: !\"a\"\np: \"b\"") shouldBe List(SecretOverridden(at(2, 4), at(1, 5)))
    errors("p: !\"a\"\np := b") shouldBe List(SecretOverridden(at(2, 6), at(1, 5)))
    errors("p: ![a]\np: [b]") shouldBe List(SecretOverridden(at(2, 4), at(1, 6)))
    errors("x: 1\np: !\"a{$x}\"\np: b") shouldBe List(SecretOverridden(at(3, 4), at(2, 5)))
  }

  it should "be checked key by key in a map merged into a map, and as a whole otherwise" in {
    secrets("db: !{ u: x, p: y }\ndb { h: z }") shouldBe List("db.u", "db.p")
    errors("db: !{ u: x, p: y }\ndb { p: w }") shouldBe List(SecretOverridden(at(2, 9), at(1, 17)))
    errors("db: !{ u: x }\ndb := { h: z }") shouldBe List(SecretOverridden(at(2, 7), at(1, 11)))
    errors("db: !{ u: x }\ndb: [1]") shouldBe List(SecretOverridden(at(2, 5), at(1, 11)))
    errors("a { b { c: !\"x\" } }\na: y") shouldBe List(SecretOverridden(at(2, 4), at(1, 13)))
    errors("a { b: [1, !\"x\"] }\na: y") shouldBe List(SecretOverridden(at(2, 4), at(1, 13)))
    errors("x { q: 1 }\na { $x*, b: !\"s\" }\na: y") shouldBe List(SecretOverridden(at(3, 4), at(2, 14)))
    errors("x { q: 1 }\na { $x*, b { c: !\"s\" } }\na: y") shouldBe List(SecretOverridden(at(3, 4), at(2, 18)))
    errors("x { q: 1 }\na { $x*, b: [!\"s\"] }\na: y") shouldBe List(SecretOverridden(at(3, 4), at(2, 15)))
    errors("x { q: 1 }\na { $x*, !$x* }\na: y") shouldBe List(SecretOverridden(at(3, 4), at(2, 11)))
    errors("x { q: 1 }\na { $x*, !#echo(a: 1)* }\na: y") shouldBe
      List(SecretOverridden(at(3, 4), DirectiveLocation(at(2, 11), "echo", HiddenOrigin)))
    errors("x { q: 1 }\na { $x*, b: #echo(a: !'1')* }\na: y") shouldBe
      List(SecretOverridden(at(3, 4), DirectiveLocation(at(2, 13), "echo", HiddenOrigin)))
    secrets("x { q: 1 }\na { $x*, b: x }\na: y") shouldBe Nil
  }

  it should "be checked in a string a call in it gave a secret, as where the call stands alone" in {
    val calls = List("\"{#plain(!'s')}\"", "\"a{#hidden}b\"", "\"{#echo(a: !'1'); length}\"", "\"{#hidden; same}\"",
      "\"\"\"<; same\n  {#hidden}\n  \"\"\"")
    calls.foreach { call =>
      withClue(call) {
        secrets("p: " + call) shouldBe List("p")
        errors("p: " + call + "\np: y") should matchPattern { case List(SecretOverridden(_, _)) => }
        errors("a { p: [" + (if (call.startsWith("\"\"\"")) "!'x'" else call) + "] }\na: y") should matchPattern {
          case List(SecretOverridden(_, _)) =>
        }
        // a secret itself, it replaces one
        secrets("p: !\"s\"\np: " + call) shouldBe List("p")
        secrets("v: 1\np: !$v\np: " + call) shouldBe List("p")
      }
    }
    secrets("p: \"{#plain(s)}{#plain(s); same}\"\np: y") shouldBe Nil
  }

  it should "be checked as written, not by what a substitution finds" in {
    errors("x: !\"s\"\np: !\"a\"\np: $x") shouldBe List(SecretOverridden(at(3, 4), at(2, 5)))
    secrets("x: !\"s\"\np: !\"a\"\np: !$x") shouldBe List("x", "p")
    // a secret only by what it found is not checked
    secrets("x: !\"s\"\np: $x\np: y") shouldBe List("x")
  }

  it should "be checked once a substitution, an injection or a call after it is resolved" in {
    secrets("p: !\"a\"\np: $?missing") shouldBe List("p")
    errors("y: v\np: !\"a\"\np: $?y") shouldBe List(SecretOverridden(at(3, 4), at(2, 5)))
    loaded("y: null\np: !\"a\"\np: $?y")("p") shouldBe a[Node.INull[?]]
    // what it finds secret, written with no '!'
    errors("y: !\"v\"\np: !\"a\"\np: $?y") shouldBe List(SecretOverridden(at(3, 4), at(2, 5)))
    errors("x { p: w }\ndb: !{ p: y }\ndb: $x") shouldBe List(SecretOverridden(at(3, 5), at(2, 11)))
    secrets("x { p: w }\ndb: !{ p: y }\ndb: !$x") shouldBe List("db.p")
    errors("x: v\ndb: !{ p: y }\ndb: $x") shouldBe List(SecretOverridden(at(3, 5), at(2, 11)))
    errors("x: s\ny { u: 1 }\na: !$x\na: $y") shouldBe List(SecretOverridden(at(4, 4), at(3, 5)))
    secrets("x: s\ny { u: 1 }\na: !$x\na: !$y") shouldBe List("a.u")
    secrets("a: !\"s\"\na: $?y*") shouldBe List("a")
    errors("y: [1]\na: !\"s\"\na: $?y*") shouldBe List(SecretOverridden(at(3, 4), at(2, 5)))
    errors("y: v\na: !\"s\"\na: #plain($y)") shouldBe List(SecretOverridden(at(3, 4), at(2, 5)))
    secrets("y: v\na: !\"s\"\na: !#plain($y)") shouldBe List("a")
    errors("x { p: w }\ndb: !{ p: y }\ndb { $x* }") shouldBe List(SecretOverridden(at(3, 6), at(2, 11)))
    secrets("x { p: w }\ndb: !{ p: y }\ndb { !$x* }") shouldBe List("x.p", "db.p").tail
  }

  it should "be checked wherever values merge, in an argument and in what follows an injection" in {
    errors("a: #echo(a: { p: !\"x\", p: y })") shouldBe List(SecretOverridden(at(1, 27), at(1, 19)))
    errors("x { q: 1 }\ndb { $x*, p: !\"s\", p: t }") shouldBe List(SecretOverridden(at(2, 23), at(2, 15)))
  }
}
