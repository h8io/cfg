package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node, Tag}
import h8io.cfg.impl.psi.Token.{Called, Calling, Formatted, Gave, Join, Reference, Text}
import org.scalacheck.Arbitrary.arbitrary
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

import java.nio.CharBuffer
import java.nio.charset.{CodingErrorAction, StandardCharsets}
import scala.collection.immutable

class RenderTest extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks {
  private val nowhere = SourceLocation("", 1, 1)

  /** The merged tree of `text`, with no error. */
  private def tree(text: String): Tree.Map = {
    val parsed = Parser.parse(Source("s", text), 0, PsiLoader.DefaultDepthLimit, Transformers.builtIn)
    parsed.errors shouldBe Nil
    val merged = Merge(::((parsed.value, nowhere), Nil))
    merged.errors shouldBe Nil
    merged.value
  }

  /** `tag` located where every value is, to compare trees by what they hold. */
  private def unplaced(tag: Option[Tag]): Option[Tag] = tag.map(_.copy(location = nowhere))

  /** `value` with every location the same, its tags' included, to compare trees by what they hold. */
  private def located(value: Tree.Value): Tree.Value =
    value match {
      case Tree.Scalar(text, tags, _, secret) => Tree.Scalar(text, unplaced(tags), nowhere, secret)
      case Tree.Null(tags, _) => Tree.Null(unplaced(tags), nowhere)
      case Tree.Sequence(elements, tags, _) => Tree.Sequence(elements.map(located), unplaced(tags), nowhere)
      case Tree.Substitution(path, optional, tags, _) => Tree.Substitution(path, optional, unplaced(tags), nowhere)
      case Tree.Injection(path, optional, _, secret) => Tree.Injection(path, optional, nowhere, secret)
      case Tree.Secret(marked) => Tree.Secret(located(marked).asInstanceOf[Tree.Layer])
      case Tree.Contents(AST.Injected.Referring(r), tags, _) =>
        Tree.Contents(AST.Injected.Referring(reference(r)), unplaced(tags), nowhere)
      case Tree.Concatenation(parts, tags, _, secret) =>
        Tree.Concatenation(
          parts.map {
            case r: Reference => reference(r)
            case f: Formatted => formatted(f)
            case c: Called => c.copy(location = c.location.copy(at = nowhere, origin = nowhere))
            case c: Calling => c
            case g: Gave => g
            case text: Text => text
          },
          unplaced(tags),
          nowhere,
          secret
        )
      case Tree.Layers(layers) => Tree.Layers(layers.map(layer => located(layer).asInstanceOf[Tree.Layer]))
      case Tree.Kept(value) => Tree.Kept(located(value))
      case written: Tree.Map =>
        // a block merged over what may turn out no map is kept as written: its statements are what it holds
        val map = written.steps.foldLeft(written.copy(steps = Vector.empty)) {
          case (map, Tree.Step.Statements(statements)) => new Merge().block(map, statements)
          case (_, step) => fail(step.toString)
        }
        Tree.Map(map.keys, map.entries.map { case (k, v) => k -> located(v) }, unplaced(map.tag), nowhere)
      // no block's formatter, and no call, in these trees
      case other @ (_: Tree.FormattedBlock | _: Tree.Contents | _: Tree.Called | _: Tree.CalledElements) =>
        fail(other.toString)
    }

  private def reference(reference: Reference): Reference = reference.copy(location = nowhere)

  // read with no loader's transformer, these trees hold chains of the built-in one alone
  private def formatted(formatted: Formatted): Formatted =
    Formatted(
      reference(formatted.reference),
      formatted.formatting.copy(links = formatted.formatting.links.map {
        case join: Join => join.copy(location = nowhere)
        case other => fail(other.toString)
      } match {
        case first :: rest => ::(first, rest)
        case Nil => fail("no link")
      })
    )

  private def roundTrip(text: String): Unit = {
    val read = tree(text)
    located(tree(Render.document(read))) shouldBe located(read)
  }

  "Render" should "write a field per line, a map's fields in a block below its key, indented" in {
    Render.document(tree("a: 1\nb { c: x, d { } }\ne: null")) shouldBe "a: 1\nb:\n  c: x\n  d: {}\ne: null\n"
    Render.document(tree("")) shouldBe ""
  }

  it should "write a tag after a `:`, the block of a map below it, and the tag of every value" in {
    Render.document(tree("m: @z { k: @t v }\nn: @n null\no: @o []")) shouldBe
      "m: @z\n  k: @t v\nn: @n null\no: @o []\n"
  }

  it should "write a sequence as `- ` elements, the first line of a map or sequence on the line of its `- `" in {
    Render.document(
      tree("a:\n  - 1\n  - x\n  - null\n  - $b\n  - $c*\nc: [1, [2, 3], {d: 3, e: 4}, {}, [], @t {e: 4}, @u [5]]")) shouldBe
      "a:\n  - 1\n  - x\n  - null\n  - $b\n  - $c*\nc:\n  - 1\n  - - 2\n    - 3\n  - d: 3\n    e: 4\n  - {}\n" +
      "  - []\n  - @t\n    e: 4\n  - @u\n    - 5\n"
    Render.document(tree("a: [[[{b: 1, c: 2}]]]")) shouldBe "a:\n  - - - b: 1\n        c: 2\n"
  }

  it should "quote an element that would read as a field, or as a `- `" in {
    Render.document(tree("a: [\"x:\", \"y{\", \"b.c:=\", \"-\", \"x:y\", @t \"z:\"]")) shouldBe
      "a:\n  - \"x:\"\n  - \"y{\"\n  - \"b.c:=\"\n  - \"-\"\n  - x:y\n  - @t \"z:\"\n"
  }

  it should "quote keys and tags as Id.path does" in {
    Render.document(tree("`a b`: @`t:x` 1\n`1`.`` : 2")) shouldBe "`a b`: @`t:x` 1\n`1`:\n  ``: 2\n"
  }

  it should "write a scalar bare only when it reads back as itself" in {
    Render.value(Tree.Scalar("http://h:8080/x?y=1", None, nowhere)) shouldBe "http://h:8080/x?y=1"
    Render.value(Tree.Scalar("it's", None, nowhere)) shouldBe "it's"
    for (text <- List("", "null", "a b", "a,b", "a}", "'a'", "@a", "#a", "{a", "[a", "a\"b", "a`b", "//a", "a$b"))
      Render.value(Tree.Scalar(text, None, nowhere)) should startWith("\"")
  }

  it should "escape in quotes what may not stand raw there, and a literal `{$` or `{#`" in {
    Render.value(Tree.Scalar("q\"b\\d$x{$y}${z}{#w}{x}\b\f\n\r\t{", None, nowhere)) shouldBe
      "\"q\\\"b\\\\d$x\\{$y}${z}\\{#w}{x}\\b\\f\\n\\r\\t{\""
    Render.value(Tree.Scalar("a\u0001\u200B\u0085\u2028\u2029\uD800z\uDC00", None, nowhere)) shouldBe
      "\"a\\u0001\\u200B\\u0085\\u2028\\u2029\\uD800z\\uDC00\""
    Render.value(Tree.Scalar("\uD83D\uDE00 \u00A0", None, nowhere)) shouldBe "\"\uD83D\uDE00 \u00A0\""
  }

  it should "quote a scalar with half a surrogate pair, which no encoding writes, escaping that half" in {
    Render.value(Tree.Scalar("\uD800", None, nowhere)) shouldBe "\"\\uD800\""
    Render.value(Tree.Scalar("a\uDC00", None, nowhere)) shouldBe "\"a\\uDC00\""
    Render.value(Tree.Scalar("a\uD83D\uDE00", None, nowhere)) shouldBe "a\uD83D\uDE00"
  }

  it should "write a secret scalar as `!\"***\"`, never its text, and a `!` before what will be secret" in {
    Render.document(tree("a: !\"x\"\nb: @t !'y'\nc: [!\"z:\"]")) shouldBe
      "a: !\"***\"\nb: @t !\"***\"\nc:\n  - !\"***\"\n"
    Render.document(tree("a: !$b\nc: !\"{$d}\"\ne: [!$f*]\ng: !$h*")) shouldBe
      "a: !$b\nc: !\"{$d}\"\ne:\n  - !$f*\ng: !$h*\n"
  }

  it should "write substitutions, and concatenations in quotes" in {
    Render.document(tree("a: $b.c[0]\nd: @t $?e\nf: x$g/y\nh: \"{$i}\\\"\"")) shouldBe
      "a: $b.c[0]\nd: @t $?e\nf: \"x{$g}/y\"\nh: \"{$i}\\\"\"\n"
  }

  it should "read back every example as the tree it was written from" in {
    roundTrip("a: 1\nb { c: x, d { } }\ne: null\nm: @z { k: @t v }\nc: [1, [2], {d: 3}, {}, @t {e: 4}]")
    roundTrip("a: [\"x:\", @t \"z:\", \"-\", [[{b: 1, c: [@t {d: 2}]}]], @u [], $x]")
    roundTrip("`a b`: @`t:x` \"q\\\"b\\\\d$x${y}\\{#z}\"\nf: x$g/y\nh: \"{$i}\"\ns: \"\"")
    roundTrip("a: @t \"{$?h; join(\", \")}\"\nb: \"<{$h; join(\"}\\\"\")}>\"\nc: [\"{$h; join(x)}\"]")
    roundTrip("a: [$b*, @t $c, $?d*]\ne: @t $f*\ng: $?h*\ni:\n  - $j*\n  - $k")
    // a value below an optional substitution, which it stands for when that finds nothing
    roundTrip("a: 1\na: $?x\nb: [c]\nb: $?y*\nb: $?z")
  }

  it should "write an injection with its '*', after a key on its line and among elements after a `- `" in {
    Render.document(tree("a: [$b*, $c]\nd: @t $?e*")) shouldBe "a:\n  - $b*\n  - $c\nd: @t $?e*\n"
  }

  it should "write a formatted substitution with its call as written" in {
    Render.document(tree("a: @t \"{$?h; join(\", \")}\"\nb: \"x{$h; join(';')}\"")) shouldBe
      "a: @t \"{$?h; join(\", \")}\"\nb: \"x{$h; join(';')}\"\n"
  }

  private val strings: Gen[String] =
    Gen.oneOf(
      arbitrary[String],
      Gen.alphaNumStr,
      // ScalaCheck's own strings have no surrogates: whole range, and words with half a pair or both
      Gen.stringOf(Gen.choose(Char.MinValue, Char.MaxValue)),
      Gen.oneOf("null", "", "a b", "$x", ")", ")x", "{$x}", "{#x}", "\uD800", "a\uDC00", "\uDC00\uD800", "\uD83D\uDE00")
    )

  private val tagOptions: Gen[Option[Tag]] =
    Gen.frequency(3 -> Gen.const(None), 1 -> strings.map(name => Some(Tag(name, nowhere))))

  /** A path, from the root or relative, a relative one starting with an index or a key. */
  private val path: Gen[Path] = {
    val step = Gen.oneOf(strings.map(Left(_)), Gen.choose(0, Int.MaxValue).map(Right(_)))
    for {
      up <- Gen.frequency(3 -> Gen.const(0), 1 -> Gen.choose(1, 3))
      first <- if (up == 0) strings.map(Left(_)) else step
      steps <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, step))
    } yield Path(
      up,
      steps.foldLeft[Id.Branch](first.fold(Id.Key(_, Id.Root), Id.Index(_, Id.Root))) {
        case (parent, Left(key)) => Id.Key(key, parent)
        case (parent, Right(index)) => Id.Index(index, parent)
      }
    )
  }

  /** Parts as the lexer gives them: no empty text, no two texts in a row, a reference among them. */
  private val parts: Gen[Vector[Token.Part]] =
    Gen.listOf(Gen.oneOf(
      Gen.alphaNumStr.suchThat(_.nonEmpty).map(Text(_)),
      strings.suchThat(_.nonEmpty).map(Text(_)),
      path.map(Reference(_, optional = false, nowhere)),
      path.map(Reference(_, optional = true,
        nowhere))
    ))
      .map(_.foldLeft(Vector.empty[Token.Part]) {
        case (init :+ Text(a), Text(b)) => init :+ Text(a + b)
        case (all, part) => all :+ part
      })
      .suchThat(_.exists(_.isInstanceOf[Reference]))

  /** A value, an `element` one that a sequence can hold: no injection after a key, which an element is not. */
  private def values(depth: Int, element: Boolean = false): Gen[Tree.Value] = {
    val leaves = Gen.oneOf(
      for {
        t <- strings
        g <- tagOptions
      } yield Tree.Scalar(t, g, nowhere),
      tagOptions.map(Tree.Null(_, nowhere)),
      for {
        p <- path
        o <- arbitrary[Boolean]
        g <- tagOptions
      } yield Tree.Substitution(p, o, g, nowhere),
      for {
        p <- parts
        g <- tagOptions
      } yield Tree.Concatenation(p, g, nowhere)
    )
    // a sequence of `- ` elements, an injection among them
    val sequences = for {
      n <- Gen.choose(0, 4)
      es <- Gen.listOfN(
        n,
        Gen.frequency(
          4 -> values(depth - 1, element = true),
          1 -> references.map(r => Tree.Injection(r.path, r.optional, nowhere))))
      g <- tagOptions
    } yield Tree.Sequence(es.toVector, g, nowhere)
    if (depth == 0) leaves
    else if (element) Gen.frequency(3 -> leaves, 1 -> maps(depth - 1), 1 -> sequences)
    else Gen.frequency(3 -> leaves, 1 -> maps(depth - 1), 1 -> sequences, 1 -> contents)
  }

  private val references: Gen[Reference] =
    for {
      p <- path
      o <- arbitrary[Boolean]
    } yield Reference(p, o, nowhere)

  private val contents: Gen[Tree.Contents] =
    for {
      r <- references
      g <- tagOptions
    } yield Tree.Contents(AST.Injected.Referring(r), g, nowhere)

  /** What a key written again holds: a map, a substitution or an injection after a key, no two maps in a row, which
    * would merge into one.
    */
  private def layers(depth: Int): Gen[Tree.Layers] = {
    val substitutions = for {
      r <- references
      g <- tagOptions
    } yield Tree.Substitution(r.path, r.optional, g, nowhere)
    val layer: Gen[Tree.Layer] = Gen.oneOf(substitutions, contents, maps(depth - 1))
    for {
      n <- Gen.choose(2, 3)
      ls <- Gen.listOfN(n, layer)
      fill <- substitutions
    } yield Tree.Layers(ls.foldLeft(Vector.empty[Tree.Layer]) {
      case (all @ (_ :+ (_: Tree.Map)), _: Tree.Map) => all :+ fill
      case (all, l) => all :+ l
    })
  }

  private def maps(depth: Int): Gen[Tree.Map] =
    for {
      n <- Gen.choose(0, 4)
      entries <- Gen.listOfN(
        n, Gen.zip(strings, if (depth == 0) values(0) else Gen.frequency(5 -> values(depth), 1 -> layers(depth))))
      g <- tagOptions
    } yield {
      val unique = entries.foldLeft(Vector.empty[(String, Tree.Value)]) { case (all, (k, v)) =>
        if (all.exists(_._1 == k)) all else all :+ (k -> v)
      }
      Tree.Map(unique.map(_._1), immutable.Map(unique*), g, nowhere)
    }

  it should "write any tree so that it parses and merges back to the same tree" in
    forAll(maps(3).map(_.copy(tag = None)), minSuccessful(1000)) { (root: Tree.Map) =>
      val written = Render.document(root)
      // through bytes, as a file is: what no encoding writes fails here, not in a user's file
      val bytes = StandardCharsets.UTF_8
        .newEncoder()
        .onMalformedInput(CodingErrorAction.REPORT)
        .onUnmappableCharacter(CodingErrorAction.REPORT)
        .encode(CharBuffer.wrap(written))
      val source = Source.decode("s", java.util.Arrays.copyOfRange(bytes.array, 0, bytes.limit))
      val parsed =
        Parser.parse(
          source.fold(e => fail(e.toString), identity), 0, PsiLoader.DefaultDepthLimit, Transformers.builtIn)
      withClue(written) {
        parsed.errors shouldBe Nil
        val merged = Merge(::((parsed.value, nowhere), Nil))
        merged.errors shouldBe Nil
        located(merged.value) shouldBe located(root)
      }
    }

  it should "not write layers alone, which a key written again for each writes" in {
    val nowhere = SourceLocation("s", 1, 1)
    val sub = Tree.Substitution(Path(Id.Key("a", Id.Root)), optional = false, None, nowhere)
    the[IllegalStateException] thrownBy Render.value(Tree.Layers(sub, sub)) should have message
      "Layers at s:1:1 with no key to write again"
    the[IllegalStateException] thrownBy
      Render.value(Tree.Kept(Tree.Scalar("v", Some(Tag("t", nowhere)), nowhere))) should
      have message "Layers at s:1:1 with no key to write again"
  }

  it should "write what a call in quotes gave as text, and not a call never expanded" in {
    val nowhere = SourceLocation("s", 1, 1)
    val called = Called("{$b", DirectiveLocation(nowhere, "d", nowhere))
    Render.value(Tree.Concatenation(Vector(Text("a"), called), None, nowhere)) shouldBe "\"a\\{$b\""
    val calling = Calling(AST.Call("d", Vector.empty, nowhere))
    the[IllegalStateException] thrownBy Render.value(Tree.Concatenation(Vector(calling), None, nowhere)) should
      have message "'#d' at s:1:1 was never expanded"
    val gave = Gave(AST.Call("d", Vector.empty, nowhere), AST.Null(None, nowhere),
      Token.Formatting(None, ::(Join(",", "join(\",\")", nowhere), Nil), None))
    the[IllegalStateException] thrownBy Render.value(Tree.Concatenation(Vector(gave), None, nowhere)) should
      have message "'#d' at s:1:1 was never formatted"
  }

  it should "not write what a call gave or will give, which has no source" in {
    val nowhere = SourceLocation("s", 1, 1)
    val call = AST.Call("d", Vector.empty, nowhere)
    val gave = AST.Injected.Given(call, AST.Null(None, nowhere))
    the[IllegalStateException] thrownBy Render.value(Tree.Contents(gave, None, nowhere)) should
      have message "A call's node at s:1:1 with no source"
    the[IllegalStateException] thrownBy Render.value(Tree.Called(call, None)) should
      have message "A call's node at s:1:1 with no source"
    the[IllegalStateException] thrownBy Render.value(Tree.CalledElements(call)) should
      have message "A call's node at s:1:1 with no source"
  }

  "toString" should "write the root as a document and any other node alone, a block below its tags" in {
    val root = Psi.parse("s", "a { b: [1, {c: 2}] }\nd: @t {}\ne: @u { f: 3 }\ng: @v [4]")
      .fold(e => fail(e.toString), identity)
    root.toString shouldBe "a:\n  b:\n    - 1\n    - c: 2\nd: @t {}\ne: @u\n  f: 3\ng: @v\n  - 4\n"
    root("a").toString shouldBe "b:\n  - 1\n  - c: 2"
    root("a") match {
      case map: Node.IMap[?] => map("b").toString shouldBe "- 1\n- c: 2"
      case other => fail(other.toString)
    }
    root("d").toString shouldBe "@t {}"
    root("e").toString shouldBe "@u\n  f: 3"
    root("g").toString shouldBe "@v\n  - 4"
  }
}
