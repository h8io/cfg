package h8io.cfg.impl.psi

import h8io.cfg.{Id, Tag}
import h8io.cfg.impl.psi.Token.{Reference, Text}
import h8io.cfg.impl.psi.Tree.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.immutable

class MergeTest extends AnyFlatSpec with Matchers {
  private def document(name: String, text: String): (AST.Document, SourceLocation) = {
    val parsed = Parser.parse(Source(name, text), 0, PsiLoader.DefaultDepthLimit,
      Transformers.builtIn)
    parsed.errors shouldBe Nil
    (parsed.value, SourceLocation(name, 1, 1))
  }

  private def merge(texts: String*): Result[Tree.Map] = {
    val documents = texts.toList.zipWithIndex.map { case (text, i) => document("s" + i.toString, text) }
    Merge(::(documents.head, documents.tail))
  }

  /** The root of sources that merge with no error. */
  private def root(texts: String*): Tree.Map = {
    val merged = merge(texts*)
    merged.errors shouldBe Nil
    merged.value
  }

  private def loc(line: Int, column: Int, source: String = "s0"): SourceLocation = SourceLocation(source, line, column)

  private def str(value: String, line: Int, column: Int): Scalar = Scalar(value, None, loc(line, column))

  private def map(sites: SourceLocation*)(entries: (String, Value)*): Tree.Map = tagged(None)(sites*)(entries*)

  /** The tag `name`, its `@` at `line` and `column`. */
  private def tag(name: String, line: Int, column: Int): Option[Tag] = Some(Tag(name, loc(line, column)))

  private def tagged(tag: Option[Tag])(sites: SourceLocation*)(entries: (String, Value)*): Tree.Map =
    Tree.Map(
      entries.map(_._1).toVector,
      immutable.Map(entries*),
      tag,
      sites.tail.toList match {
        case Nil => sites.head
        case first :: rest => MergedLocation(sites.head, ::[PsiLocation](first, rest))
      }
    )

  private def top(entries: (String, Value)*): Tree.Map = map(loc(1, 1))(entries*)

  /** A block merged over what may turn out no map, kept as written, its statements merged once that is resolved. */
  private def written(site: SourceLocation)(statements: AST.Statement*): Tree.Map =
    Tree.Map(Vector.empty, immutable.Map.empty, None, site, Vector(Step.Statements(statements.toVector)))

  /** `key: value`, as parsed. */
  private def field(key: String, line: Int, column: Int, value: AST.Value): AST.Field =
    AST.Field(::(AST.Key(key, loc(line, column)), Nil), AST.Operator.Merge, value, None)

  "Merge" should "read a source with no duplicate keys as written, its keys in order" in {
    root("b: 1\na: null\nc: [x, {d: 2}]\ne {}") shouldBe
      top(
        "b" -> str("1", 1, 4),
        "a" -> Null(None, loc(2, 4)),
        "c" -> Sequence(Vector(str("x", 3, 5), map(loc(3, 8))("d" -> str("2", 3, 12))), None, loc(3, 4)),
        "e" -> map(loc(4, 3))()
      )
  }

  it should "merge maps at a duplicate key, every block in its sites, the latest first" in {
    val merged = root("a { x: 1 }\nb: 0\na: { y: 2, x: 3 }")
    merged shouldBe
      top("a" -> map(loc(3, 4), loc(1, 3))("x" -> str("3", 3, 15), "y" -> str("2", 3, 9)), "b" -> str("0", 2, 4))
    merged.entries("a").location shouldBe MergedLocation(loc(3, 4), ::(loc(1, 3), Nil))
    merged.location shouldBe loc(1, 1)
  }

  it should "replace anything but a map with the last value, keeping the key's place" in {
    root("a: 1\nb: [1]\na: 2\nb: [2, 3]") shouldBe
      top("a" -> str("2", 3, 4), "b" -> Sequence(Vector(str("2", 4, 5), str("3", 4, 8)), None, loc(4, 4)))
    root("a { x: 1 }\na: 2\nb: 3\nb { y: 4 }") shouldBe
      top("a" -> str("2", 2, 4), "b" -> map(loc(4, 3))("y" -> str("4", 4, 8)))
  }

  it should "take null as any value that is not a map" in {
    root("a { x: 1 }\na: null\nb: null\nb { y: 2 }") shouldBe
      top("a" -> Null(None, loc(2, 4)), "b" -> map(loc(4, 3))("y" -> str("2", 4, 8)))
  }

  it should "read a dotted key as nested blocks, each standing at its key" in {
    root("a.b.c: 1\na.b.d: 2\na { e: 3 }") shouldBe
      top(
        "a" -> map(loc(3, 3), loc(2, 1), loc(1, 1))(
          "b" -> map(loc(2, 3), loc(1, 3))("c" -> str("1", 1, 8), "d" -> str("2", 2, 8)),
          "e" -> str("3", 3, 8)))
  }

  "`:=`" should "replace whatever its key held, keeping the key's place" in {
    root("p { min: 1, max: 10 }\nq: 0\np := { max: 4 }") shouldBe
      top("p" -> map(loc(3, 6))("max" -> str("4", 3, 13)), "q" -> str("0", 2, 4))
    root("a: 1\na := 2\nb := 3") shouldBe top("a" -> str("2", 2, 6), "b" -> str("3", 3, 6))
  }

  it should "apply to the last key of a dotted key only" in {
    root("a { x: 1, b { y: 2 } }\na.b := { z: 3 }") shouldBe
      top(
        "a" -> map(loc(2, 1), loc(1, 3))(
          "x" -> str("1", 1, 8),
          "b" -> map(loc(2, 8))("z" -> str("3", 2, 13))))
  }

  it should "replace inside a block merged into an earlier one" in {
    root("a { b { x: 1 }, c: 2 }\na { b := { y: 3 } }") shouldBe
      top(
        "a" -> map(loc(2, 3), loc(1, 3))(
          "b" -> map(loc(2, 10))("y" -> str("3", 2, 15)),
          "c" -> str("2", 1, 20)))
  }

  "A tag" should "be the later one when maps merge, if one is written there, and the earlier otherwise" in {
    root("r: @o { a: 1 }\nr { b: 2 }") shouldBe
      top("r" -> tagged(tag("o", 1, 4))(loc(2, 3), loc(1, 7))("a" -> str("1", 1, 12), "b" -> str("2", 2, 8)))
    root("r: @o { a: 1 }\nr { b: 2 }\nr: @s { c: 3 }") shouldBe
      top(
        "r" -> tagged(tag("s", 3, 4))(loc(3, 7), loc(2, 3), loc(1, 7))(
          "a" -> str("1", 1, 12),
          "b" -> str("2", 2, 8),
          "c" -> str("3", 3, 12)))
  }

  it should "be only the one of a value that replaces another, a map replaced with `:=` included" in {
    root("a: @x 1\na: 2\nb: @x { c: 1 }\nb := @y { d: 2 }") shouldBe
      top("a" -> str("2", 2, 4), "b" -> tagged(tag("y", 4, 6))(loc(4, 9))("d" -> str("2", 4, 14)))
  }

  "A substitution" should "be kept unresolved, alone or in a concatenation" in {
    root("a: @t $b.c\nd: x$?e") shouldBe
      top(
        "a" -> Substitution(Path(Id.Key("c", Id.Key("b", Id.Root))), optional = false, tag("t", 1, 4), loc(1, 7)),
        "d" -> Concatenation(
          Vector(Text("x"), Reference(Path(Id.Key("e", Id.Root)), optional = true, loc(2, 5))),
          None,
          loc(2, 4))
      )
  }

  it should "be replaced with `:`, and replace, where neither side is a map or a substitution" in {
    root("a: $x\na: 5\nb: 5\nb: $x\nc: \"{$x}\"\nc { }") shouldBe
      top(
        "a" -> str("5", 2, 4),
        "b" -> Substitution(Path(Id.Key("x", Id.Root)), optional = false, None, loc(4, 4)),
        "c" -> map(loc(6, 3))())
  }

  private def sub(path: String, line: Int, column: Int, optional: Boolean = false): Substitution =
    Substitution(Path(Id.Key(path, Id.Root)), optional, None, loc(line, column))

  it should "keep a map and a substitution merged either way as layers, for resolution, `:=` replacing" in {
    root("a: $s\nb { p: 1 }\nc: $?s\nd: 1\na { p: 1 }\nb: $s\nc: $t\nd := $s") shouldBe
      top(
        "a" -> Layers(Vector(sub("s", 1, 4), written(loc(5, 3))(field("p", 5, 5, AST.Scalar("1", None, loc(5, 8)))))),
        "b" -> Layers(Vector(map(loc(2, 3))("p" -> str("1", 2, 8)), sub("s", 6, 4))),
        "c" -> Layers(Vector(sub("s", 3, 4, optional = true), sub("t", 7, 4))),
        "d" -> sub("s", 8, 6)
      )
    root("a: $s\na := { p: 1 }") shouldBe top("a" -> map(loc(2, 6))("p" -> str("1", 2, 11)))
  }

  it should "keep them at any depth, with the blocks of a dotted key too" in {
    root("g { h: $x, i: 1 }\ng { h { j: 1 } }\nk: $x\nk.l: 1") shouldBe
      top(
        "g" -> map(loc(2, 3), loc(1, 3))(
          "h" ->
            Layers(Vector(sub("x", 1, 8), written(loc(2, 7))(field("j", 2, 9, AST.Scalar("1", None, loc(2, 12)))))),
          "i" -> str("1", 1, 15)),
        "k" -> Layers(Vector(sub("x", 3, 4), written(loc(4, 1))(field("l", 4, 3, AST.Scalar("1", None, loc(4, 6))))))
      )
  }

  it should "keep a block merged over what may turn out no map as written, an injection in it a step of its own" in {
    root("a: $x\na { $y*, p := 1, $z* }") shouldBe
      top("a" -> Layers(Vector(
        sub("x", 1, 4),
        Tree.Map(
          Vector.empty,
          immutable.Map.empty,
          None,
          loc(2, 3),
          Vector(
            Step.Injection(Path(Id.Key("y", Id.Root)), optional = false, loc(2, 5)),
            Step.Statements(Vector(
              AST.Field(
                ::(AST.Key("p", loc(2, 10)), Nil), AST.Operator.Replace, AST.Scalar("1", None, loc(2, 15)), None))),
            Step.Injection(Path(Id.Key("z", Id.Root)), optional = false, loc(2, 18))
          )
        )
      )))
  }

  it should "keep layers inside a layer, and add to the layers of a key" in {
    root("a: $x\na {\n  b: $y\n  b {}\n}\na: $z") shouldBe
      top(
        "a" -> Layers(Vector(
          sub("x", 1, 4),
          written(loc(2, 3))(
            field("b", 3, 3, AST.Substitution(Path(Id.Key("y", Id.Root)), optional = false, None, loc(3, 6))),
            field("b", 4, 3, AST.Block(Vector.empty, None, loc(4, 5)))),
          sub("z", 6, 4)
        )))
    root("a { x: 1 }\na { y: 2 }\na: $s") shouldBe
      top(
        "a" -> Layers(Vector(map(loc(2, 3), loc(1, 3))("x" -> str("1", 1, 8), "y" -> str("2", 2, 8)), sub("s", 3, 4))))
  }

  "Sources" should "merge in order as one, a `:=` in a later one replacing what an earlier one held" in {
    val merged = root("pool { min: 1, max: 10, idle: 30s }\nport: 1", "pool := { max: 4 }\nport: 2\nhost: h")
    merged shouldBe
      map(loc(1, 1, "s1"), loc(1, 1))(
        "pool" -> map(loc(1, 9, "s1"))("max" -> Scalar("4", None, loc(1, 16, "s1"))),
        "port" -> Scalar("2", None, loc(2, 7, "s1")),
        "host" -> Scalar("h", None, loc(3, 7, "s1"))
      )
    merged.location shouldBe MergedLocation(loc(1, 1, "s1"), ::(loc(1, 1), Nil))
  }

  it should "merge maps across sources" in {
    root("a { x: 1 }", "a { y: 2 }", "") shouldBe
      map(loc(1, 1, "s2"), loc(1, 1, "s1"), loc(1, 1))(
        "a" -> map(loc(1, 3, "s1"), loc(1, 3))("x" -> str("1", 1, 8), "y" -> Scalar("2", None, loc(1, 8, "s1"))))
  }

  "A directive" should "be a bug of the loader when it reaches merging unexpanded" in {
    the[IllegalStateException] thrownBy merge("#x(1)*") should have message "#x at s0:1:1 was never expanded"
    the[IllegalStateException] thrownBy merge("a: [#y]") should have message "#y at s0:1:5 was never expanded"
    the[IllegalStateException] thrownBy merge("a: #z*") should have message "#z at s0:1:4 was never expanded"
    the[IllegalStateException] thrownBy merge("a:\n  #z*\n  $b*") should have message "#z at s0:2:3 was never expanded"
  }

  "Merge.hidden" should "make every scalar a value holds or will hold secret, at any depth, null aside" in {
    val at = loc(1, 1)
    val call = AST.Call("d", Vector.empty, at)
    val x = Path(0, Id.Key("x", Id.Root))
    val formatting = Token.Formatting(None, ::(Token.Join(", ", "join(', ')", at), Nil), None)
    val sub = Tree.Substitution(x, optional = false, None, at)
    val written = AST.Field(::(AST.Key("v", at), Nil), AST.Operator.Merge, AST.Scalar("y", None, at), None)
    val map = Tree.Map(
      Vector("c", "f", "s", "l", "k", "m", "n"),
      immutable.Map(
        "c" -> Tree.Concatenation(Vector(Token.Text("x")), None, at),
        "f" -> Tree.FormattedBlock(Scalar("x", None, at), formatting),
        "s" -> Tree.Sequence(Vector(Tree.Injection(x, optional = false, at), Tree.CalledElements(call)),
          None, at),
        "l" -> Tree.Layers(Tree.Kept(Scalar("x", None, at)), sub),
        "k" -> Tree.Secret(sub),
        "m" -> Tree.Called(call, None),
        "n" -> Tree.Null(None, at)
      ),
      None,
      at,
      Vector(
        Tree.Step.Injection(x, optional = false, at),
        Tree.Step.Call(call),
        Tree.Step.Statements(Vector(written)),
        Tree.Step.Graft(Tree.Map(Vector("g"), immutable.Map("g" -> Scalar("x", None, at)), None, at))
      )
    )
    Merge.hidden(map: Tree.Value) shouldBe map.copy(
      entries = immutable.Map(
        "c" -> Tree.Concatenation(Vector(Token.Text("x")), None, at, secret = true),
        "f" -> Tree.FormattedBlock(Scalar("x", None, at, secret = true), formatting),
        "s" -> Tree.Sequence(
          Vector(Tree.Injection(x, optional = false, at, secret = true),
            Tree.CalledElements(call, secret = true)),
          None, at),
        "l" -> Tree.Layers(Tree.Kept(Scalar("x", None, at, secret = true)), Tree.Secret(sub)),
        "k" -> Tree.Secret(sub),
        "m" -> Tree.Secret(Tree.Called(call, None)),
        "n" -> Tree.Null(None, at)
      ),
      steps = Vector(
        Tree.Step.Injection(x, optional = false, at, secret = true),
        Tree.Step.Call(call, secret = true),
        Tree.Step.Statements(Vector(written.copy(value = AST.Secret(written.value)))),
        Tree.Step.Graft(Tree.Map(Vector("g"), immutable.Map("g" -> Scalar("x", None, at, secret = true)), None, at))
      )
    )
    Tree.Secret(sub).location shouldBe at
    AST.Secret(AST.Scalar("x", Some(Tag("t", at)), at)).location shouldBe at
  }

  "Merge.secretAt" should "find a secret written as one wherever it stands, and Merge.site its place" in {
    val at = loc(1, 1)
    val call = AST.Call("d", Vector.empty, at)
    val x = Path(0, Id.Key("x", Id.Root))
    def stepped(statement: AST.Statement): Tree.Map =
      Tree.Map(Vector.empty, immutable.Map.empty, None, at,
        Vector(Tree.Step.Statements(Vector(statement))))
    Merge.secretAt(Tree.Injection(x, optional = false, at, secret = true)) shouldBe Some(at)
    Merge.secretAt(Tree.Injection(x, optional = false, at)) shouldBe None
    Merge.secretAt(Tree.CalledElements(call, secret = true)) shouldBe Some(at)
    Merge.secretAt(Tree.Secret(Tree.Substitution(x, optional = false, None, at))) shouldBe Some(at)
    Merge.secretAt(stepped(AST.InjectionStatement(x, optional = false, at, None, secret = true))) shouldBe Some(at)
    Merge.secretAt(stepped(AST.DirectiveStatement(call, None, secret = true))) shouldBe Some(at)
    Merge.secretAt(stepped(AST.DirectiveStatement(call, None))) shouldBe None
    def steps(step: Tree.Step): Tree.Map = Tree.Map(Vector.empty, immutable.Map.empty, None, at, Vector(step))
    Merge.secretAt(steps(Tree.Step.Call(call, secret = true))) shouldBe Some(at)
    Merge.secretAt(steps(Tree.Step.Call(call))) shouldBe None
    Merge.secretAt(steps(Tree.Step.Injection(x, optional = false, at, secret = true))) shouldBe Some(at)
    Merge.secretAt(
      steps(Tree.Step.Graft(Tree.Map(Vector("g"), immutable.Map("g" -> Scalar("s", None, at, secret = true)),
        None, at)))) shouldBe Some(at)
    val sub = Tree.Substitution(x, optional = false, None, at)
    Merge.hides(Tree.Null(None, at)) shouldBe true
    Merge.hides(Tree.Secret(sub)) shouldBe true
    Merge.hides(sub) shouldBe false
    Merge.hides(Tree.Sequence(Vector(Scalar("a", None, at, secret = true)), None, at)) shouldBe true
    Merge.hides(Tree.Sequence(Vector(Scalar("a", None, at)), None, at)) shouldBe false
    Merge.hides(Tree.Concatenation(Vector(Text("a")), None, at, secret = true)) shouldBe true
    // a map's steps too: what is written in them, each kept secret or not
    val key = ::(AST.Key("k", at), Nil)
    def field(value: AST.Value): AST.Statement = AST.Field(key, AST.Operator.Merge, value, None)
    def statements(statements: AST.Statement*): Tree.Map = steps(Tree.Step.Statements(statements.toVector))
    for (hidden <- List(
        steps(Tree.Step.Injection(x, optional = false, at, secret = true)),
        steps(Tree.Step.Call(call, secret = true)),
        steps(Tree.Step.Graft(Tree.Map(Vector("g"), immutable.Map("g" -> Scalar("s", None, at, secret = true)),
          None, at))),
        statements(field(AST.Secret(AST.Scalar("s", None, at))), field(AST.Null(None, at))),
        statements(field(AST.Block(Vector(field(AST.Secret(AST.Scalar("s", None, at)))), None, at))),
        statements(field(AST.Sequence(Vector(AST.Element(AST.Secret(AST.Scalar("s", None, at)), None)), None, at))),
        statements(AST.InjectionStatement(x, optional = false, at, None, secret = true)),
        statements(AST.DirectiveStatement(call, None, secret = true))
      ))
      Merge.hides(hidden) shouldBe true
    for (shown <- List(
        steps(Tree.Step.Injection(x, optional = false, at)),
        steps(Tree.Step.Call(call)),
        statements(field(AST.Scalar("s", None, at))),
        statements(AST.InjectionStatement(x, optional = false, at, None)),
        statements(AST.DirectiveStatement(call, None))
      ))
      Merge.hides(shown) shouldBe false
    Merge.site(ConcatenationLocation(at, ::(loc(2, 2), Nil))) shouldBe at
    Merge.site(MergedLocation(ReferenceLocation(at, "x", loc(2, 2)), ::(loc(3, 3), Nil))) shouldBe at
    for (nowhere <- List(NoSourceLocation, SystemPropertyLocation("p"), EnvironmentLocation("e")))
      Merge.site(nowhere) shouldBe SourceLocation("", 1, 1)
  }
}
