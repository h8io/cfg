package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Registering.*
import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class RelativeTest extends AnyFlatSpec with Matchers {

  private def at(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  /** Gives its arguments as a map, `a` and `b`, both optional. */
  private object Echo extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("a", required = false), Parameter("b", required = false))

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      Right(Fragment(arguments))
  }

  /** Parses its argument `text` as a source, `b` taken and dropped, so that a substitution there makes it late. */
  private object Source extends Directive {
    val parameters: Seq[Parameter] = Seq(Parameter("text", required = true), Parameter("b", required = false))

    def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
      Directive.text(arguments, "text").map(text => context.parse("t", text.mkString))
  }

  /** Writes what it formats as Psi on one line, `id` the path of its node. */
  private object Shows extends NodeFormatter {
    val parameters: Seq[Parameter] = Nil

    def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, String]] =
      Right(node => Right(Message.path(node.id) + "=" + node.toString.trim.replace("\n", ";")))
  }

  private object Keeps extends Marker {
    val parameters: Seq[Parameter] = Nil

    def apply(arguments: Node.IMap[Id.Root], value: String): Either[MarkerError, String] = Right(value)
  }

  private val loader: PsiLoader =
    Psi.builder
      .withDirectives("echo" -> Echo, "source" -> Source)
      .withTransformer("shows", Shows)
      .withMarker("keeps", Keeps)
      .build
      .fold(e => fail(e.toString), identity)

  private def shown(text: String): String = loader.parse("s", text).fold(e => fail(e.toString), _.toString)

  private def errors(text: String): List[PsiError] = loader.parse("s", text).fold(_.errors, root => fail(root.toString))

  "A relative path" should "start at the block it stands in, each further dot a level up" in {
    shown("a:\n  x: 9\n  b:\n    y: 1\n    z: $.y\n    w: $..x\nx: $.a.x") shouldBe
      "a:\n  x: 9\n  b:\n    y: 1\n    z: 1\n    w: 9\nx: 9\n"
  }

  it should "count a dotted key's blocks, sugar for nested ones" in {
    shown("a.b.c: $.x\na.b.x: 1\na.x: 2") shouldBe "a:\n  b:\n    c: 1\n    x: 1\n  x: 2\n"
  }

  it should "start in a sequence at the sequence, an element beside it, and in a block in it at that block" in {
    shown("s: [1, $.[0], { v: $..[0], w: $.v }, [$..[0]], $.[-3]]") shouldBe
      "s:\n  - 1\n  - 1\n  - v: 1\n    w: 1\n  - - 1\n  - v: 1\n    w: 1\n"
  }

  it should "find the element it stands in wherever that ends up, whatever stands before it" in {
    shown("a: [$b*, $?c, { x: 1, y: $.x }, $.[2].y]\nb: [p, q]") shouldBe
      "a:\n  - p\n  - q\n  - x: 1\n    y: 1\n  - 1\nb:\n  - p\n  - q\n"
  }

  it should "start where it is written in a copy: a graft takes what it found there" in {
    shown("a { x: 1, y: $.x }\nb: $a\nb { x: 2 }") shouldBe "a:\n  x: 1\n  y: 1\nb:\n  x: 2\n  y: 1\n"
  }

  it should "inject among fields from the block it stands in, and after a key from beside it" in {
    shown("a {\n  m { p: 1 }\n  s: [1, 2]\n  b { $..m*, q: 2 }\n  c: $.m*\n  d: $.s*\n  e: $?.n*\n}") shouldBe
      "a:\n  m:\n    p: 1\n  s:\n    - 1\n    - 2\n  b:\n    p: 1\n    q: 2\n  c:\n    p: 1\n  d:\n    - 1\n    - 2\n"
  }

  it should "merge as layers do, from beside them" in {
    shown("a {\n  m { p: 1 }\n  b: $.m\n}\na { b { q: 2 } }\nc { d: $?.none }\nc { d: 3 }") shouldBe
      "a:\n  m:\n    p: 1\n  b:\n    p: 1\n    q: 2\nc:\n  d: 3\n"
  }

  it should "build a string, quoted or not, formatted too, its node at the path it led to" in {
    shown("a {\n  h: db\n  s: [x, y]\n  u: jdbc:$.h/x\n  v: \"{$.h}:{$?.p}\"\n  w: \"{$.s ~> join(\",\")}\"\n" +
      "  f: \"{$..a.s ~> shows}\"\n  g: \"\"\"keeps\n    {$.h}\n    \"\"\"\n}") shouldBe
      "a:\n  h: db\n  s:\n    - x\n    - y\n  u: jdbc:db/x\n  v: db:\n  w: \"x,y\"\n  f: \"a.s=- x;- y\"\n  g: db\n"
  }

  it should "be left out when optional and finding nothing" in {
    shown("a { b: $?.c, d: [$?..e, 1] }") shouldBe "a:\n  d:\n    - 1\n"
  }

  it should "take a key as a key, whatever it holds, even what the loader names its own positions with" in {
    shown("`\\u0000#x` { a: 1, b: $.a }") shouldBe "`\\u0000#x`:\n  a: 1\n  b: 1\n"
    shown("`\\u0000{#x` { c { e: $...a } }\na: 1") shouldBe "`\\u0000{#x`:\n  c:\n    e: 1\na: 1\n"
    errors("`\\u0000#x` { b: $.c }") shouldBe List(UnresolvedSubstitution(at(1, 17), ".c", Some("`\\u0000#x`.c")))
  }

  "A late call's arguments" should "start where the call stands, among fields in the block" in {
    shown("y: 0\na {\n  x: 1\n  f: #echo($.x)\n  #echo(b: $..y)*\n  g: #echo($.x)*\n  s: [#echo($..x)]\n}") shouldBe
      "y: 0\na:\n  x: 1\n  f:\n    a: 1\n  b: 0\n  g:\n    a: 1\n  s:\n    - a: 1\n"
    // what it gives is merged into the block, which a lookup through it waits for, as from the root
    errors("a {\n  x: 1\n  #echo(b: $.x)*\n}") shouldBe List(SubstitutionCycle(at(3, 12), ".x", Some("a.x")))
  }

  they should "start in a block of an argument at that block, and go up from it to where the call stands" in {
    shown("a {\n  x: 1\n  f: #echo(a { p: 2, q: $.p, r: $..x })\n}") shouldBe
      "a:\n  x: 1\n  f:\n    a:\n      p: 2\n      q: 2\n      r: 1\n"
  }

  they should "start in a string where the string stands" in {
    shown("a {\n  x: 1\n  f: \"{#echo($.x) ~> shows}\"\n}") shouldBe "a:\n  x: 1\n  f: \"=a: 1\"\n"
  }

  "What a call gives" should "start where it is put" in {
    shown("a {\n  x: 1\n  t: 'y: $..x'\n  f: #source($.t)\n  g: #source(text: 'z: $..x')\n}") shouldBe
      "a:\n  x: 1\n  t: \"y: $..x\"\n  f:\n    y: 1\n  g:\n    z: 1\n"
  }

  it should "go up from what it gave in a string to where the string stands" in {
    shown("a {\n  x: 1\n  f: \"{#source(text: 'p: $..x') ~> shows}\"\n}") shouldBe "a:\n  x: 1\n  f: \"=p: 1\"\n"
  }

  it should "start in a string, formatted, at what it gave" in {
    shown("a {\n  x: 1\n  f: \"{#source(text: 'p: 2, q: $.p') ~> shows}\"\n}") shouldBe
      "a:\n  x: 1\n  f: \"=p: 2;q: 2\"\n"
  }

  "An error" should "name a relative path as written and where it led" in {
    errors("a { b: $.c }") shouldBe List(UnresolvedSubstitution(at(1, 8), ".c", Some("a.c")))
    errors("a { b: $.b }") shouldBe List(SubstitutionCycle(at(1, 8), ".b", Some("a.b")))
    errors("a: [x, $.[-1]]") shouldBe List(SubstitutionCycle(at(1, 8), ".[-1]", Some("a[-1]")))
    errors("a: [x, $.[-1]*]") shouldBe List(CycleFromEnd(at(1, 8), ".[-1]", Some("a[-1]")))
    errors("a { $.b* }") shouldBe List(SubstitutionCycle(at(1, 5), ".b", Some("a.b")))
  }

  it should "say where it led in its message" in {
    UnresolvedSubstitution(at(1, 8), ".c", Some("a.c")).message shouldBe "nothing at '.c' (a.c) to substitute"
    SubstitutionCycle(at(1, 8), ".b", Some("a.b")).message shouldBe "'$.b' (a.b) leads back to itself"
    CycleFromEnd(at(1, 8), ".[-1]", Some("a[-1]")).message shouldBe
      "'$.[-1]' (a[-1]) counts from the end of a sequence that needs it to know where its end is"
    UnresolvedSubstitution(at(1, 8), "c").message shouldBe "nothing at 'c' to substitute"
    PastRoot(at(1, 4), "..x").message shouldBe "'$..x' goes up past the root"
  }

  it should "name only as written what led among a call's arguments, where no path from the root goes" in {
    errors("a: #echo(a { q: $.p })") shouldBe List(UnresolvedSubstitution(at(1, 17), ".p"))
  }

  "A path going up past the root" should "be an error with those of the directives, wherever it stands" in {
    errors("a: $..x\nb: [$...x]\nc { $...x* }\nd: $..x*\ne: \"{$..x}\"\nf: \"{$..x ~> join(\",\")}\"") shouldBe
      List(
        PastRoot(at(1, 4), "..x"),
        PastRoot(at(2, 5), "...x"),
        PastRoot(at(3, 5), "...x"),
        PastRoot(at(4, 4), "..x"),
        PastRoot(at(5, 5), "..x"),
        PastRoot(at(6, 5), "..x"))
    errors("a: #echo($..x)\nb: #echo($..x)*\nc { #echo($...x)* }\nd: \"{#echo($..x)}\"") shouldBe
      List(
        PastRoot(at(1, 10), "..x"), PastRoot(at(2, 10), "..x"), PastRoot(at(3, 11), "...x"), PastRoot(at(4, 12), "..x"))
    errors("a: #echo(a { b: $...x })\nb: \"\"\"keeps\n  {$..x}\n  \"\"\"") shouldBe
      List(PastRoot(at(1, 17), "...x"), PastRoot(at(3, 3), "..x"))
  }

  it should "be found with the syntax errors, before any substitution is resolved" in {
    errors("a: $..x\nb: $nowhere\nc: $") shouldBe List(PastRoot(at(1, 4), "..x"), StrayDollar(at(3, 4)))
  }

  it should "be found once made in what a late call gives, and in what an early one gives where it is put" in {
    val inside = SourceLocation("t", 1, 4)
    errors("t: 'y: $...x'\nk: #source($t)") shouldBe List(PastRoot(inside, "...x"))
    errors("k: #source(text: 'y: $...x')") shouldBe List(PastRoot(inside, "...x"))
    errors("k: \"{#source(text: 'y: $...x') ~> shows}\"") shouldBe List(PastRoot(inside, "...x"))
    errors("k { #source(text: 'y: $...x')* }") shouldBe List(PastRoot(inside, "...x"))
  }

  it should "not be told by a check of the source alone, which does not know where it will stand" in {
    loader.check("s", "a: $...x") shouldBe Nil
  }

  "Dots" should "need a key or an index after them" in {
    errors("a: $.\nb: $../x\nc: \"{$.}\"\nd: $.[07]") shouldBe
      List(StrayDollar(at(1, 4)), StrayDollar(at(2, 4)), InvalidSubstitution(at(3, 5)), StrayDollar(at(4, 4)),
        UnmatchedBracket(at(4, 9), ']', fatal = false))
  }
}
