package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node, Tag}
import h8io.cfg.impl.psi.Registering.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class InjectionTest extends AnyFlatSpec with Matchers {
  private def at(line: Int, column: Int): SourceLocation = SourceLocation("s", line, column)

  private def loader(depth: Int = PsiLoader.DefaultDepthLimit, nodes: Int = PsiLoader.DefaultNodeLimit): PsiLoader =
    Psi.builder.withDepthLimit(depth).withSizeLimit(nodes, PsiLoader.DefaultCharacterLimit).build
      .fold(e => fail(e.toString), identity)

  private def loaded(text: String): Node.IMap[Id.Root] = loader().parse("s", text).fold(e => fail(e.toString), identity)

  private def errors(text: String, by: PsiLoader = loader()): List[PsiError] =
    by.parse("s", text).fold(_.errors, root => fail(root.toString))

  private def value(node: Node): String =
    node match {
      case Node.IScalar(_, _, text, _) => text
      case other => fail(other.toString)
    }

  /** The node at `key` as Psi. */
  private def shown(text: String, key: String): String = loaded(text)(key).toString

  "A marked substitution alone among the fields of a block" should
    "merge the fields of the map there, as written there" in {
      shown("a {\n  x: 1\n  y: 2\n}\nb {\n  $a*\n  x: 3\n  z: 4\n}", "b") shouldBe "x: 3\ny: 2\nz: 4"
      // what stands before it, it overrides
      shown("a { x: 1, y: 2 }\nb { x: 3, $a* }", "b") shouldBe "x: 1\ny: 2"
      // in a block opened by indentation too
      shown("a { x: 1, y: 2 }\nb:\n  $a*\n  x: 3", "b") shouldBe "x: 3\ny: 2"
      shown("a { x: 1, y: 2 }\nb:\n  x: 3\n  $a*", "b") shouldBe "x: 1\ny: 2"
    }

  it should "be written with braces or without, optional or not" in {
    for (injection <- List("$a*", "$a*", "$?a*", "$?a*"))
      shown("a { x: 1 }\nb { " + injection + ", y: 2 }", "b") shouldBe "x: 1\ny: 2"
  }

  it should "keep where each field came from, its own tags and none of the map's" in {
    loaded("a: @t { x: @u 1 }\nb { $a* }")("b") match {
      case map: Node.IMap[?] =>
        map.tag shouldBe None
        map("x") shouldBe
          Node.IScalar.Plain(Id.Key("x", Id.Key("b", Id.Root)), Some(Tag("u", at(1, 12))), "1",
            ReferenceLocation(at(2, 5), "a.x", at(1, 15)))
      case other => fail(other.toString)
    }
  }

  it should "merge deep, as ':' does, and replace where ':=' does" in {
    val a = "a { c { p: 1, q: 2 } }\n"
    shown(a + "b { $a*, c { q: 3 } }", "b") shouldBe "c:\n  p: 1\n  q: 3"
    shown(a + "b { $a*, c := { q: 3 } }", "b") shouldBe "c:\n  q: 3"
    // a block written before it merges with the one it brings in
    shown(a + "b { c { r: 0 }, $a* }", "b") shouldBe "c:\n  r: 0\n  p: 1\n  q: 2"
    // a value that is no map replaces one, and the other way round
    shown(a + "b { c: 5, $a* }", "b") shouldBe "c:\n  p: 1\n  q: 2"
  }

  it should "take the map as it ends up, merged from every source, and what is merged after the injection too" in {
    shown("a { x: 1 }\nb { $a* }\na.y: 2\nb { z: 3 }\nb.x: 4", "b") shouldBe "x: 4\ny: 2\nz: 3"
  }

  it should "inject a map that holds injections of its own, and one into a block that holds its own" in {
    shown("a { x: 1 }\nm { $a*, y: 2 }\nn { $m*, z: 3 }", "n") shouldBe "x: 1\ny: 2\nz: 3"
    // `c` has an injection of its own when `$a*` brings a `c` in, which is merged after it
    shown("a { c { u: 1 } }\nd { c { v: 2 } }\nb { c { $d.c* }, $a* }", "b") shouldBe "c:\n  v: 2\n  u: 1"
  }

  it should "not stand at the root, which every path goes through, nor refer to the block it stands in" in {
    errors("a { x: 1 }\n$a*\nb: 2\n$?c*") shouldBe List(InjectionAtRoot(at(2, 1)), InjectionAtRoot(at(4, 1)))
    errors("m { a { x: 1 }, $m.a* }") shouldBe List(SubstitutionCycle(at(1, 17), "m.a"))
  }

  it should "be looked into by a path, and find nothing when optional and missing" in {
    value(loaded("a { x: 1 }\nb { $a* }\nc: $b.x")("c")) shouldBe "1"
    // a field may refer to another of the same block, the injection merged before either is resolved
    shown("a { x: 1 }\nm { $a*, y: $m.x }", "m") shouldBe "x: 1\ny: 1"
    shown("b { $?nope*, y: 1 }", "b") shouldBe "y: 1"
  }

  it should "take no tags, which would have no node to go to" in {
    errors("a { x: 1 }\nb:\n  @t $a*\n  y: 2") shouldBe List(TaggedInjection(at(3, 3)))
    errors("a { x: 1 }\nb:\n  y: 2\n  @t $a*") shouldBe List(TaggedInjection(at(4, 3)))
    // in braces a tag is no key
    errors("a { x: 1 }\nb { @t $a* }") shouldBe List(TagBeforeKey(at(2, 5)))
  }

  "A substitution or a call alone among the fields of a block, unmarked" should "be an error" in {
    errors("a { x: 1 }\nb { $a, y: 2 }") shouldBe List(UnmarkedInjection(at(2, 5)))
    errors("a { x: 1 }\nb:\n  $a\n  y: 2") shouldBe List(UnmarkedInjection(at(3, 3)))
    errors("a { x: 1 }\nb:\n  y: 2\n  $a") shouldBe List(UnmarkedInjection(at(4, 3)))
    errors("a { x: 1 }\nb:\n  $a\n  $a") shouldBe List(UnmarkedInjection(at(3, 3)), UnmarkedInjection(at(4, 3)))
    errors("b { #include(file: x), y: 2 }") shouldBe List(UnmarkedInjection(at(1, 5)))
    errors("b:\n  y: 2\n  #include") shouldBe List(UnmarkedInjection(at(3, 3)))
    // a formatted substitution stands in quotes, which hold a string, never a key
    errors("h: [x]\nb { \"{$h; join(\",\")}\" }") shouldBe List(QuotedKey(at(2, 5), "{$h; join(\",\")}"))
    errors("h: [x]\nb:\n  y: 2\n  \"{$h; join(\",\")}\"") shouldBe List(ValueAmongFields(at(4, 3)))
  }

  "A substitution in brackets" should "be one element, whatever it finds" in {
    shown("a: [x, y]\nb: [a, $a, z]", "b") shouldBe "- a\n- - x\n  - y\n- z"
    shown("a: x\nb: [a, $a, z]", "b") shouldBe "- a\n- x\n- z"
    shown("a { x: 1 }\nb: [$a]", "b") shouldBe "- x: 1"
    shown("a: @u x\nb: [@t $a]", "b") shouldBe "- @t x"
    shown("b: [a, $?nope, $?nope, z]", "b") shouldBe "- a\n- z"
  }

  it should "put the elements of a sequence there when marked" in {
    shown("a: [x, y]\nb: [a, $a*, z]", "b") shouldBe "- a\n- x\n- y\n- z"
    shown("a: [x, y]\nb: [a, $a*, z]", "b") shouldBe "- a\n- x\n- y\n- z"
    shown("a: []\nb: [a, $a*, z]", "b") shouldBe "- a\n- z"
    shown("b: [a, $?nope*, $?nope*, z]", "b") shouldBe "- a\n- z"
  }

  it should "be an error marked when it finds no sequence, or has a tag" in {
    errors("a: x\nb: [a, $a*]") shouldBe List(InjectionNotSequence(at(2, 8), "a", at(1, 4)))
    errors("a { x: 1 }\nb: [$a*]") shouldBe List(InjectionNotSequence(at(2, 5), "a", at(1, 3)))
    errors("a: [1]\nb: [@t $a*]") shouldBe List(TaggedInjection(at(2, 8)))
  }

  "A substitution after a '- '" should "be one element, whatever it finds" in {
    shown("a: [x, y]\nb:\n  - a\n  - $a\n  - z", "b") shouldBe "- a\n- - x\n  - y\n- z"
    shown("a: [x, y]\nb:\n  -\n    $a", "b") shouldBe "- - x\n  - y"
  }

  it should "put the elements of a sequence there when marked, on the dash's line or below it" in {
    shown("a: [x, y]\nb:\n  - a\n  - $a*\n  - z", "b") shouldBe "- a\n- x\n- y\n- z"
    shown("a: [x, y]\nb:\n  - $a*\n  - $?nope*\n  -\n    $a*", "b") shouldBe "- x\n- y\n- x\n- y"
  }

  it should "be an error marked when it finds no sequence, or has a tag" in {
    errors("a: x\nb:\n  - p\n  - $a*") shouldBe List(InjectionNotSequence(at(4, 5), "a", at(1, 4)))
    errors("a: [1]\nb:\n  - p\n  - @t $a*") shouldBe List(TaggedInjection(at(4, 8)))
  }

  "A line among '- ' elements with no '- '" should "be an error, marked or not" in {
    errors("a: [x]\nb:\n  - p\n  $a*") shouldBe List(UndashedElement(at(4, 3)))
    errors("a: [x]\nb:\n  $a\n  - p") shouldBe List(UndashedElement(at(3, 3)))
    errors("b:\n  - p\n  q") shouldBe List(UndashedElement(at(3, 3)))
    errors("b:\n  - p\n  #include") shouldBe List(UndashedElement(at(3, 3)))
  }

  "A substitution alone after a key, on its line or below it" should "be the key's value, whole" in {
    loaded("a: @u x\nb:\n  @t $a")("b") shouldBe Node.IScalar.Plain(Id.Key("b", Id.Root), Some(Tag("t", at(3, 3))), "x",
      ReferenceLocation(at(3, 6), "a", at(1, 7)))
    shown("a: [x]\nb:\n  $a", "b") shouldBe "- x"
    shown("a: @u { x: 1 }\nb:\n  $a", "b") shouldBe "@u\n  x: 1"
  }

  "A marked substitution after a key" should "make a node of what it finds, a map or a sequence, its tags left" in {
    shown("a: @u { x: @v 1 }\nb: $a*", "b") shouldBe "x: @v 1"
    shown("a: @u [@v x, y]\nb: $a*", "b") shouldBe "- @v x\n- y"
    shown("a: @u { x: 1 }\nb: @t $a*", "b") shouldBe "@t\n  x: 1"
    shown("a: @u { x: 1 }\nb:\n  @t $a*", "b") shouldBe "@t\n  x: 1"
    shown("a: @u { x: 1 }\nb: @t\n  $a*", "b") shouldBe "@t\n  x: 1"
    shown("a: [x]\nb:\n  $a*", "b") shouldBe "- x"
    val nothing = loaded("b: $?nope*\nc: 1")
    nothing("b") shouldBe Node.INone(Id.Key("b", Id.Root), nothing.location)
  }

  it should "be looked into by a path, and merge with what is written elsewhere at its key once resolved" in {
    value(loaded("a { x: 1 }\nb: $a*\nd: $b.x")("d")) shouldBe "1"
    value(loaded("a: [x, y]\nb: $a*\nd: $b[1]")("d")) shouldBe "y"
    shown("a { x: 1 }\nb: $a*\nb.y: 2", "b") shouldBe "x: 1\ny: 2"
    shown("a { x: 1 }\nb { y: 2 }\nb: $a*", "b") shouldBe "y: 2\nx: 1"
    // over a substitution, it waits for both, finding nothing leaving what is below it
    shown("a { x: 1 }\nb: $a\nb: $?nope*", "b") shouldBe "x: 1"
    errors("a { x: 1 }\nb: $a\nb: $nope*") shouldBe List(UnresolvedSubstitution(at(3, 4), "nope"))
    shown("a { c { p: 1 } }\nx { q: 2 }\nb {\n  c: $x*\n  $a*\n}", "b") shouldBe "c:\n  q: 2\n  p: 1"
  }

  it should "be an error when it finds neither a map nor a sequence, or itself" in {
    errors("a: x\nb: $a*") shouldBe List(InjectionNotContainer(at(2, 4), "a", at(1, 4)))
    errors("b: $nope*") shouldBe List(UnresolvedSubstitution(at(1, 4), "nope"))
    errors("b: $b*") shouldBe List(SubstitutionCycle(at(1, 4), "b"))
    // the tag after the key and one before the value are two on one value
    errors("a { x: 1 }\nb: @s\n  @t $a*") shouldBe List(SecondTag(at(3, 3)))
  }

  "Marked injections alone in a block, two or more" should "be fields' places, merging the maps they find" in {
    shown("a { x: 1, y: 2 }\nc { y: 3 }\nb:\n  $a*\n  $c*", "b") shouldBe "x: 1\ny: 3"
    shown("a { x: 1 }\nb: @t\n  $?nope*\n  $a*\n  $?nope*", "b") shouldBe "@t\n  x: 1"
    shown("a { x: 1 }\nc { y: 2 }\nb:\n  - p\n  -\n    $a*\n    $c*", "b") shouldBe "- p\n- x: 1\n  y: 2"
    // with none finding anything the map is empty
    shown("b:\n  $?nope*\n  $?none*\nc: 1", "b") shouldBe "{}"
  }

  it should "each find a map, and stand with no value among them" in {
    errors("a { x: 1 }\nc: [1]\nb:\n  $a*\n  $c*") shouldBe List(InjectionNotMap(at(5, 3), "c", at(2, 4)))
    errors("a { x: 1 }\nb:\n  $a*\n  x") shouldBe List(ValueAmongFields(at(4, 3)))
    errors("a { x: 1 }\nb:\n  $a*\n  $a") shouldBe List(UnmarkedInjection(at(4, 3)))
    errors("b:\n  $nope*\n  $none*") shouldBe
      List(UnresolvedSubstitution(at(2, 3), "nope"), UnresolvedSubstitution(at(3, 3), "none"))
    errors("b:\n  $b*\n  $b*") shouldBe List(SubstitutionCycle(at(2, 3), "b"), SubstitutionCycle(at(3, 3), "b"))
    // a sequence of several is written with dashes
    shown("a: [x, y]\nc: [z]\nb:\n  - $a*\n  - $c*", "b") shouldBe "- x\n- y\n- z"
  }

  "An index into a sequence" should "count what its injections put, and resolve only what stands before" in {
    val text = "a: [x, y]\nb: [p, $a*, $?nope, $?none*, q, $c]\nc: r\n"
    value(loaded(text + "d: $b[2]")("d")) shouldBe "y"
    value(loaded(text + "d: $b[3]")("d")) shouldBe "q"
    value(loaded(text + "d: $b[4]")("d")) shouldBe "r"
    errors(text + "d: $b[5]") shouldBe List(UnresolvedSubstitution(at(4, 4), "b[5]"))
    errors("a: x\nb:\n  - $a*\n  - q\nd: $b[0]") shouldBe List(InjectionNotSequence(at(3, 5), "a", at(1, 4)))
    // an element refers to one before it in its own sequence
    shown("a: [x, $a[0]]", "a") shouldBe "- x\n- x"
    shown("a: [[x, y], $a[0]*]", "a") shouldBe "- - x\n  - y\n- x\n- y"
    shown("a: [x, $b*, $a[0]]\nb: [y]", "a") shouldBe "- x\n- y\n- x"
    // an unmarked element is one, never resolved to count
    value(loaded("a: [x, $b, y]\nb: [p, q]\nc: $a[2]")("c")) shouldBe "y"
  }

  "A '*' after a substitution" should "mark a whole value, element or field line only" in {
    errors("a: x\nb: x$a*") shouldBe List(MarkedInString(at(2, 5)))
    errors("a: x\nb: $a*.log") shouldBe List(MarkedInString(at(2, 4)))
    errors("a: x\nb: $a*$a*") shouldBe List(MarkedInString(at(2, 4)), MarkedInString(at(2, 7)))
    errors("a: x\nb: \"{$a*}\"") shouldBe List(MarkedInString(at(2, 5)))
    errors("a: [x]\nb: \"{$a*; join(\",\")}\"") shouldBe List(FormattedInjection(at(2, 5)))
    // in quotes, after the braces, it is text after the substitution
    value(loaded("a: x\nb: \"{$a}*\"")("b")) shouldBe "x*"
    value(loaded("a: x\nb: \"{$a}*.log\"")("b")) shouldBe "x*.log"
    // in quotes a `$` alone is text
    value(loaded("b: \"$a*\"")("b")) shouldBe "$a*"
    // and among fields a scalar holding more than the substitution is no injection
    errors("a { x: 1 }\nb { $a/x* }") shouldBe List(MisplacedInjection(at(2, 5)))
    // nor are braces outside quotes, which open nothing there, the only error
    errors("a { x: 1 }\nb { ${a}* }\nc.${a}: 1") shouldBe
      List(BracedSubstitution(at(2, 5)), BracedSubstitution(at(3, 3)))
  }

  "A directive" should "inject marked as a substitution does, and stand as one node unmarked" in {
    val seq = Psi.parse("d", "s: [p, @u q]").fold(e => fail(e.toString), _("s")) match {
      case seq: Node.ISeq[?] => seq
      case other => fail(other.toString)
    }
    val scalar = Psi.parse("d", "s: v").fold(e => fail(e.toString), _("s")) match {
      case scalar: Node.IScalar[?] => scalar
      case other => fail(other.toString)
    }
    val map = Psi.parse("d", "s { m: 1 }").fold(e => fail(e.toString), _("s")) match {
      case map: Node.IMap[?] => map
      case other => fail(other.toString)
    }
    def giving(called: String, node: Option[Node.ISome[Id]]): (String, Directive) =
      called -> new Directive {
        def parameters: Seq[Parameter] = Nil
        def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
          Right(node.fold[Fragment](Fragment.None)(Fragment(_)))
      }
    def parsing(called: String, text: String): (String, Directive) =
      called -> new Directive {
        def parameters: Seq[Parameter] = Nil
        def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
          Right(context.parse("p", text))
      }
    val by = Psi.builder
      .withDirectives(
        giving("seq", Some(seq)),
        giving("one", Some(scalar)),
        giving("map", Some(map)),
        giving("none", None),
        parsing("parsed", "x: 1"),
        parsing("blocks", "c: #map*\nd: #seq*"),
        parsing("base", "x: 1"),
        parsing("other", "y: $a.x")
      )
      .build
      .fold(e => fail(e.toString), identity)
    def loaded(text: String): Node.IMap[Id.Root] = by.parse("s", text).fold(e => fail(e.toString), identity)
    def shown(text: String): String = loaded(text)("b").toString
    // what it puts stands where it does, under the depth limit
    val nested = Psi.parse("d", "s: [[p]]").fold(e => fail(e.toString), _("s")) match {
      case found: Node.ISeq[?] => found
      case other => fail(other.toString)
    }
    def deep(text: String): List[PsiError] =
      Psi.builder.withDirectives(giving("seq", Some(nested))).withDepthLimit(1).build
        .fold(e => fail(e.toString), identity)
        .parse("s", text)
        .fold(_.errors, root => fail(root.toString))
    deep("b: [#seq*]") shouldBe List(DepthExceeded(at(1, 5), 1, fatal = false))
    deep("b:\n  - #seq*\n  - #seq*") shouldBe
      List(DepthExceeded(at(2, 5), 1, fatal = false), DepthExceeded(at(3, 5), 1, fatal = false))
    // in brackets and after a `- `, marked, the elements of a sequence it gives
    shown("b: [a, #seq*, z]") shouldBe "- a\n- p\n- @u q\n- z"
    shown("b: [a, #seq()*, z]") shouldBe "- a\n- p\n- @u q\n- z"
    shown("b: [a, #none*, z]") shouldBe "- a\n- z"
    shown("b:\n  - a\n  - #seq*\n  -\n    #seq*") shouldBe "- a\n- p\n- @u q\n- p\n- @u q"
    // unmarked, one element, whatever it gives
    shown("b: [a, #seq, z]") shouldBe "- a\n- - p\n  - @u q\n- z"
    shown("b: [a, @t #one, z]") shouldBe "- a\n- @t v\n- z"
    shown("b: [#parsed]") shouldBe "- x: 1"
    shown("b: [a, #none, z]") shouldBe "- a\n- z"
    shown("b:\n  - #seq\n  -\n    #seq") shouldBe "- - p\n  - @u q\n- - p\n  - @u q"
    // after a key, a graft unmarked, and marked a node of what it gives, the tag written before it its own
    shown("b: #seq") shouldBe "- p\n- @u q"
    shown("b: @t #seq*") shouldBe "@t\n  - p\n  - @u q"
    shown("b: #parsed*") shouldBe "x: 1"
    shown("b:\n  #map*") shouldBe "m: 1"
    val nothing = loaded("b: #none*\nc: 1")
    nothing("b") shouldBe Node.INone(Id.Key("b", Id.Root), nothing.location)
    // among fields, marked, the fields of a map, which refer to each other once merged
    shown("a { y: 2 }\nb:\n  #parsed*\n  $a*\n  #map*") shouldBe "x: 1\ny: 2\nm: 1"
    loaded("a:\n  #base*\n  #other*")("a").toString shouldBe "x: 1\ny: 1"
    shown("b { #none*, y: 2 }") shouldBe "y: 2"
    // what a call gave in a source it parsed waits there too
    shown("b: #blocks") shouldBe "c:\n  m: 1\nd:\n  - p\n  - @u q"
    def errors(text: String): List[PsiError] = by.parse("s", text).fold(_.errors, root => fail(root.toString))
    errors("b: [@t #seq*]") shouldBe List(TaggedInjection(at(1, 8)))
    errors("b:\n  - @t #seq*") shouldBe List(TaggedInjection(at(2, 8)))
    errors("b:\n  - p\n  - #one*") shouldBe List(DirectiveNotSequence(at(3, 5), "one"))
    errors("b: [#parsed*]") shouldBe List(DirectiveNotSequence(at(1, 5), "parsed"))
    errors("b:\n  #map*\n  #seq*") shouldBe List(DirectiveNotMap(at(3, 3), "seq"))
    errors("b: #one*") shouldBe List(DirectiveNotContainer(at(1, 4), "one"))
    errors("b:\n  #one*") shouldBe List(DirectiveNotContainer(at(2, 3), "one"))
    errors("a: [1]\nb:\n  #map*\n  $a*") shouldBe List(InjectionNotMap(at(4, 3), "a", at(1, 4)))
    // a `*` apart from the call is a second value
    errors("b: [#seq *]") shouldBe List(MissingSeparator(at(1, 10), "'*'"))
  }

  "Injections into one block" should "each report their own errors" in {
    errors("b { $missing1*, x: 1, $missing2* }") shouldBe
      List(UnresolvedSubstitution(at(1, 5), "missing1"), UnresolvedSubstitution(at(1, 23), "missing2"))
    // the injections after one that failed still report theirs, and nothing is merged past what it would have brought
    errors("x { q: 1 }\nb { $missing*, $x*, $nope* }") shouldBe
      List(UnresolvedSubstitution(at(2, 5), "missing"), UnresolvedSubstitution(at(2, 21), "nope"))
    errors("x { q: 1 }\nb { c: $x, $missing*, c { r: 2 } }") shouldBe
      List(UnresolvedSubstitution(at(2, 12), "missing"))
    errors("a { c { u: 1 } }\nb { c { $missing* }, $a* }") shouldBe List(UnresolvedSubstitution(at(2, 9), "missing"))
  }

  it should "leave the fields after one that failed to report their own errors" in {
    errors("b { $missing*, x := $other }") shouldBe
      List(UnresolvedSubstitution(at(1, 5), "missing"), UnresolvedSubstitution(at(1, 21), "other"))
    errors("b { $missing*, x { y: $other } }") shouldBe
      List(UnresolvedSubstitution(at(1, 5), "missing"), UnresolvedSubstitution(at(1, 23), "other"))
    // a field referring into the map, which failed, fails with it
    errors("b { $missing*, x: $b.y, y: 1 }") shouldBe List(UnresolvedSubstitution(at(1, 5), "missing"))
    // the fields between two injections are merged apart: what the one between would have brought is unknown
    errors("a { x { p: 1 } }\nb { $missing*, x: $a, $a*, x { q: 2 } }") shouldBe
      List(UnresolvedSubstitution(at(2, 5), "missing"))
    // what is written after it merges as it is written, its errors included
    errors("b { $missing*, x: $a, x { q: 2 } }") shouldBe
      List(UnresolvedSubstitution(at(1, 5), "missing"), UnresolvedSubstitution(at(1, 19), "a"))
    // each group at the same keys, apart: what one resolved is not taken for another's
    errors("a { $first*, x: $one, $second*, x: $two }") shouldBe
      List(
        UnresolvedSubstitution(at(1, 5), "first"),
        UnresolvedSubstitution(at(1, 17), "one"),
        UnresolvedSubstitution(at(1, 23), "second"),
        UnresolvedSubstitution(at(1, 36), "two")
      )
    errors("a { $first*, x { y: $one }, $second*, x { y: $two } }") shouldBe
      List(
        UnresolvedSubstitution(at(1, 5), "first"),
        UnresolvedSubstitution(at(1, 21), "one"),
        UnresolvedSubstitution(at(1, 29), "second"),
        UnresolvedSubstitution(at(1, 46), "two")
      )
    // what a group resolved elsewhere is kept, and counted once: `o`, resolved there first, copies 3 nodes, and each `x`
    // 3 more
    val counted = "a { $first*, x: $o, $second*, x: $o }\np: [1, 2]\no: $p"
    errors(counted, loader(nodes = 9)) shouldBe
      List(UnresolvedSubstitution(at(1, 5), "first"), UnresolvedSubstitution(at(1, 21), "second"))
    errors(counted, loader(nodes = 8)) shouldBe
      List(
        UnresolvedSubstitution(at(1, 5), "first"),
        UnresolvedSubstitution(at(1, 21), "second"),
        ResolutionTooLarge(at(1, 34), "o", 8))
    // and so is it from a group within a group
    errors("a { $first*, x { $f*, y: $o, $s*, y: $o }, $second* }\np: [1]\no: $p", loader(nodes = 6)) shouldBe
      List(
        UnresolvedSubstitution(at(1, 5), "first"),
        UnresolvedSubstitution(at(1, 18), "f"),
        UnresolvedSubstitution(at(1, 30), "s"),
        UnresolvedSubstitution(at(1, 44), "second")
      )
  }

  "A block with an injection of its own, merged with one an injection brings" should "keep where each came from" in {
    loaded("a { c { u: 1 } }\nd { c { v: 2 } }\nb { c { $d.c* }, $a* }")("b") match {
      case b: Node.IMap[?] =>
        b("c") match {
          case c: Node.IMap[?] =>
            c.location shouldBe MergedLocation(ReferenceLocation(at(3, 18), "a.c", at(1, 7)), ::(at(3, 7), Nil))
          case other => fail(other.toString)
        }
      case other => fail(other.toString)
    }
  }

  "An injection of a field's fields that is no map" should "be an error naming what it found" in {
    errors("a: 5\nb { $a* }") shouldBe List(InjectionNotMap(at(2, 5), "a", at(1, 4)))
    errors("b { $nope* }") shouldBe List(UnresolvedSubstitution(at(1, 5), "nope"))
    errors("b { $b* }") shouldBe List(SubstitutionCycle(at(1, 5), "b"))
  }

  "An injection among the fields of a block with more than the substitution written" should "be an error" in {
    errors("a { x: 1 }\nb { $a: 1 }") shouldBe List(MisplacedInjection(at(2, 5)))
    errors("a { x: 1 }\nb { $a/x }") shouldBe List(MisplacedInjection(at(2, 5)))
    // nor is a key ever computed
    errors("a.$b: 1") shouldBe List(InvalidKey(at(1, 3), "$" + "b:"))
    // a quoted one, which is no key, is written back as it was
    errors("\"{$a}{$b}\": 1") shouldBe List(QuotedKey(at(1, 1), "{$a}{$b}"))
  }

  "What an injection brings in" should "merge with a substitution once it is resolved" in {
    shown("a { c { p: 1 } }\nx { q: 2 }\nb { c: $x, $a* }", "b") shouldBe "c:\n  q: 2\n  p: 1"
    // what is written after the injection merges as it is written
    shown("a { c { p: 1 } }\nx { q: 2 }\nb { $a*, c: $x, c { r: 3 } }", "b") shouldBe "c:\n  p: 1\n  q: 2\n  r: 3"
  }

  it should "fit under the depth limit, and count as the nodes it copies" in {
    // resolved for `r` first, a path looked up with no step for its levels, the injection's map lands 6 levels down
    val deep = "r: $x1.x2.x3.x4.x5.c\nx1 { x2 { x3 { x4 { x5 { c "
    errors(deep + "{ $a* } } } } } }\na { p { q: 1 } }", loader(depth = 6)) shouldBe
      List(DepthExceeded(at(2, 30), 6, fatal = false))
    errors(deep + ": [$a*] } } } } }\na: [[1]]", loader(depth = 6)) shouldBe
      List(DepthExceeded(at(2, 31), 6, fatal = false))
    errors("a { x: 1, y: 2 }\nb { $a* }", loader(nodes = 1)) shouldBe List(ResolutionTooLarge(at(2, 5), "a", 1))
    errors("a: [1, 2]\nb: [$a*]", loader(nodes = 1)) shouldBe List(ResolutionTooLarge(at(2, 5), "a", 1))
    errors("a: [1, 2]\nb:\n  - $a*\n  - $a*", loader(nodes = 2)) shouldBe List(ResolutionTooLarge(at(4, 5), "a", 2))
    errors("a: [1, 2]\nb: $a*", loader(nodes = 1)) shouldBe List(ResolutionTooLarge(at(2, 4), "a", 1))
  }

  "A tree with injections" should "be written back as it is written" in {
    def merged(text: String): String = {
      val parsed = Parser.parse(Source("s", text), 0, PsiLoader.DefaultDepthLimit, Transformers.builtIn)
      parsed.errors shouldBe Nil
      Render.document(Merge(::((parsed.value, at(1, 1)), Nil)).value)
    }
    merged("a: [1]\nb: [$a*, @t $?c, { x: $?d }, [$e]]") shouldBe
      "a:\n  - 1\nb:\n  - $a*\n  - @t $?c\n  - x: $?d\n  - - $e\n"
    merged("b:\n  - $a*\n  - 1\n  - $c") shouldBe "b:\n  - $a*\n  - 1\n  - $c\n"
    merged("b: @t $a*\nc: $?d*") shouldBe "b: @t $a*\nc: $?d*\n"
  }

  "Its errors" should "say what is wrong, and what to do" in {
    (MisplacedInjection(at(1, 1)).message, MisplacedInjection(at(1, 1)).hint) shouldBe
      (("an injection stands alone among the fields of a block", Some("write a key and ':' before a value")))
    (InjectionAtRoot(at(1, 1)).message, InjectionAtRoot(at(1, 1)).hint) shouldBe
      ((
        "an injection at the root, which every path goes through, refers to the tree it builds",
        Some("inject into a block, or include the source at the root with #include")))
    InjectionNotMap(at(1, 1), "a", at(2, 3)).message shouldBe
      "'$" + "a' injected among fields is not a map; it is defined at s:2:3"
    (TaggedInjection(at(1, 1)).message, TaggedInjection(at(1, 1)).hint) shouldBe
      ((
        "a tag before an injection, whose fields or elements keep their own tags",
        Some("remove the tag, or the '*' to put the node itself")))
    (InjectionNotSequence(at(1, 1), "a", at(2, 3)).message, InjectionNotSequence(at(1, 1), "a", at(2, 3)).hint) shouldBe
      ((
        "'$" + "a' injected among elements is not a sequence; it is defined at s:2:3",
        Some("remove the '*' to put it as one element")))
    (DirectiveNotSequence(at(1, 1), "d").message, DirectiveNotSequence(at(1, 1), "d").hint) shouldBe
      ((
        "'#d' injected among elements gave something other than a sequence",
        Some("remove the '*' to put what it gives as one element")))
    val neither = InjectionNotContainer(at(1, 1), "a", at(2, 3))
    (neither.message, neither.hint) shouldBe
      ((
        "'$" + "a' injected after a key is neither a map nor a sequence; it is defined at s:2:3",
        Some("remove the '*' to graft it whole")))
    (DirectiveNotContainer(at(1, 1), "d").message, DirectiveNotContainer(at(1, 1), "d").hint) shouldBe
      ((
        "'#d' injected after a key gave neither a map nor a sequence",
        Some("remove the '*' to take what it gives whole")))
    (UnmarkedInjection(at(1, 1)).message, UnmarkedInjection(at(1, 1)).hint) shouldBe
      ((
        "a substitution or a call alone among fields, with no '*' to inject it",
        Some("write '*' after it to put its fields here, or a key and ':' before it")))
    (UndashedElement(at(1, 1)).message, UndashedElement(at(1, 1)).hint) shouldBe
      ((
        "an element of a sequence written without '- '",
        Some("write '- ' before it: '- $" + "a' is one element, '- $" + "a*' the elements of a")))
    (MarkedInString(at(1, 1)).message, MarkedInString(at(1, 1)).hint) shouldBe
      ((
        "a '*' marks an injection, and a string cannot hold one",
        Some("write '$" + "a*' alone outside quotes to inject, or '\"{$" +
          "a}*\"' for the text '*' after a substitution")))
    (FormattedInjection(at(1, 1)).message, FormattedInjection(at(1, 1)).hint) shouldBe
      (("a formatted substitution or call cannot inject: a string is no fields or elements",
        Some("remove the '*', or the formatter")))
  }
}
