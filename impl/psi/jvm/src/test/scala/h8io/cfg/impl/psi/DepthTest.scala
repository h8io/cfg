package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import h8io.cfg.impl.psi.Registering.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class DepthTest extends AnyFlatSpec with Matchers {
  private def at(line: Int, column: Int, source: String = "s"): SourceLocation = SourceLocation(source, line, column)

  private def beyond(line: Int, column: Int, source: String = "s"): DepthExceeded =
    DepthExceeded(at(line, column, source), 3, fatal = true)

  private def directive(directiveName: String)(body: DirectiveContext => Fragment): (String, Directive) =
    directiveName -> new Directive {
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(body(context))
    }

  private def loader(limit: Int, directives: (String, Directive)*): PsiLoader =
    Psi.builder
      .withDirectives(directives*)
      .withSystemProperties(Map.empty)
      .withDepthLimit(limit)
      .build
      .fold(e => fail(e.toString), identity)

  private def errors(text: String, directives: (String, Directive)*): List[PsiError] =
    loader(3, directives*).parse("s", text).fold(_.errors, root => fail(root.toString))

  private def loads(text: String, directives: (String, Directive)*): Boolean =
    loader(3, directives*).parse("s", text).isRight

  private def parsed(text: String): Result[AST.Document] =
    Parser.parse(Source("s", text), 0, 3, Transformers.builtIn)

  "A depth limit" should "be at least 1" in {
    Psi.builder.withDepthLimit(0).build shouldBe Left(PsiBuildErrors(::(InvalidDepthLimit(0), Nil)))
    Psi.builder.withDepthLimit(1).build.isRight shouldBe true
  }

  "A source's text" should "open as many levels as the limit, and end where it opens one more" in {
    loads("a { b { c { } } }") shouldBe true
    errors("a { b { c { d { } } } }") shouldBe List(beyond(1, 15))
    loads("a: [[[]]]") shouldBe true
    errors("a: [[[[]]]]") shouldBe List(beyond(1, 7))
    errors("a: [[[[") shouldBe List(beyond(1, 7))
  }

  it should "count each key after a dot as a level, and the parentheses of a directive's arguments" in {
    loads("a.b.c.d: 1") shouldBe true
    errors("a.b.c.d.e: 1") shouldBe List(beyond(1, 8))
    errors("a.b { c: [ [1] ] }") shouldBe List(beyond(1, 12))
    loads("a.b { c := [1] }\nd: 1") shouldBe true
    errors("a { b { c { d: #x(1) } } }") shouldBe List(beyond(1, 18))
  }

  it should "keep what was read before it ended" in {
    parsed("x: 1\na: [[[[]]]]\nb: 2") shouldBe
      Result(
        AST.Document(Vector(AST.Field(::(AST.Key("x", at(1, 1)), Nil), AST.Operator.Merge,
          AST.Scalar("1", None, at(1, 4)), None))),
        List(beyond(2, 7)))
  }

  it should "end where skipping a broken item opens one more" in {
    errors("a: 1 [[[[]]]]") shouldBe List(MissingSeparator(at(1, 6), "'['"), beyond(1, 9))
    errors("a: 1 #x((((") shouldBe List(MissingSeparator(at(1, 6), "'#x'"), beyond(1, 11))
  }

  "Two or more injections alone in a block opened by indentation" should "open a level, a map's, as a field does" in {
    // the map they make was a level the parser never counted: at the limit, resolution stopped where no substitution
    // was being followed, with nothing reported, and the load gave back its tree unresolved
    val injections = "m { c: $v }\nn {}\nv: x\na:\n  b:\n    c:\n"
    errors(injections + "      d:\n        $m*\n        $n*") shouldBe List(beyond(9, 9))
    loads("m { c: 1 }\nn {}\na:\n  $m*\n  $n*") shouldBe true
  }

  "A source a directive parses" should "be read from the depth of the call" in {
    val text = directive("t")(context => context.parse("t", "c { d { } }"))
    errors("a { b { #t* } }", text) shouldBe List(beyond(1, 3, "t"))
    errors("a { b: #t }", text) shouldBe List(beyond(1, 7, "t"))
    loads("a: #t", text) shouldBe true
  }

  it should "stand a level below its call among fields, as it does as a value" in {
    val text = directive("t")(context => context.parse("t", "c { d { } }"))
    errors("#t*", directive("t")(context => context.parse("t", "c { d { e { } } }"))) shouldBe List(beyond(1, 11, "t"))
    errors("a { #t* }", text) shouldBe List(beyond(1, 7, "t"))
    loads("#t*", text) shouldBe true
  }

  "A chain of sources included among fields" should
    "give errors, never overflow a stack of 1 MB, at the default limit" in {
      val dir = java.nio.file.Files.createTempDirectory("psi")
      def write(name: String, text: String) =
        java.nio.file.Files.write(dir.resolve(name), text.getBytes(java.nio.charset.StandardCharsets.UTF_8))
      (0 until 63).foreach(i => write("i" + i.toString + ".psi", "#include(file: i" + (i + 1).toString + ")*\n"))
      write("i63.psi", (0 until 255).map(i => "  " * i + "k" + i.toString + ":\n").mkString + "  " * 255 + "v\n")
      val loader = Psi.builder.withSystemProperties(Map.empty).build.fold(e => fail(e.toString), identity)
      var loaded: Either[Throwable, List[PsiError]] = Left(new IllegalStateException("never run"))
      val thread = new Thread(
        null,
        { () =>
          loaded =
            try Right(loader(dir.resolve("i0.psi").toUri.toURL).fold(_.errors, root => fail(root.toString)))
            catch { case e: Throwable => Left(e) }
        },
        "1 MB",
        1L << 20
      )
      thread.start()
      thread.join()
      loaded.map(_.map(_.getClass)) shouldBe Right(List(classOf[DepthExceeded]))
    }

  "A source as deep as the default limit" should "load on a stack of 1 MB, however its levels are written" in {
    // a block opened by indentation is the costliest level to parse, and `- k:` opens two on each line; a chain of
    // substitutions each referring to a key written after it is the costliest to resolve with no call, and a chain of
    // late calls, each call's argument the next link, the costliest load of all. The most each takes is with the code
    // compiled by C1 with profiling, a few loads after the JVM started: at a limit of 128, about 370 KB for a map of
    // maps, 420 KB for the chain of substitutions and about twice what that takes for the chain of late calls, 660 KB
    // where it took 350 KB in the same measure. Measured with coverage, as CI runs it, every frame is larger
    val sources = List(
      "maps" -> ((0 until 129).map(i => "  " * i + "k:\n").mkString + "  " * 129 + "v\n"),
      "elements of maps" ->
        ("a:\n" + (0 until 64).map(i => "    " * i + "  - k:\n").mkString + "    " * 64 + "  v\n"),
      "braces" -> ("a: " + "{ a: " * 127 + "{ }" + " }" * 127),
      "a chain of substitutions" ->
        ("a0: x" :: (1 to 128).map(i => "a" + i.toString + ": $a" + (i - 1).toString).toList).reverse
          .mkString("\n"),
      "a chain of late calls" ->
        ("a0: x" :: (1 to 128).map(i => "a" + i.toString + ": #env(name: $a" + (i - 1).toString + ")").toList).reverse
          .mkString("\n"),
      "nested late calls" -> ("y: x\na: " + "#env(name: " * 128 + "$y" + ")" * 128)
    )
    val loader = Psi.builder
      .withSystemProperties(Map.empty)
      .withEnvironment(Map("x" -> "x"))
      .build
      .fold(e => fail(e.toString), identity)
    val loaded = sources.map { case (name, text) =>
      var result: Either[Throwable, Boolean] = Left(new IllegalStateException("never run"))
      val thread = new Thread(
        null,
        { () =>
          result =
            try Right(loader.parse("s", text).isRight)
            catch { case e: Throwable => Left(e) }
        },
        "1 MB",
        1L << 20
      )
      thread.start()
      thread.join()
      name -> result.map(_.toString)
    }
    loaded shouldBe sources.map { case (name, _) => name -> Right("true") }
  }

  "A fragment" should "fail its call where it does not fit" in {
    var cached = Option.empty[Fragment]
    val cache = directive("cache") { context =>
      if (cached.isEmpty) cached = Some(context.parse("t", "c { }"))
      cached.getOrElse(Fragment.None)
    }
    errors("x: #cache\na { b { y: #cache } }", cache) shouldBe
      List(DepthExceeded(at(2, 12), 3, fatal = false))
    errors("a { b { c { #cache* } } }", cache) shouldBe List(DepthExceeded(at(1, 13), 3, fatal = false))
  }

  it should "fail its call where what its late calls are given, or what a formatter in it is, does not fit" in {
    val echo = new Directive {
      val parameters: Seq[Parameter] = Seq(Parameter("n", required = true))
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        arguments("n") match {
          case node: Node.ISome[?] => Right(Fragment(node))
          case other => fail(other.toString)
        }
    }
    val keeps = new NodeToString {
      val parameters: Seq[Parameter] = Nil
      def apply(
          arguments: Node.IMap[Id.Root]): Either[TransformerError, Node.Some => Either[TransformerError, String]] =
        Right(_ => Right("k"))
    }
    val inner = Seq(
      "#echo({ p: { q: $v } })*",
      "c: #echo({ p: { q: $v } })",
      "c: #echo({ p: { q: $v } })*",
      "c: !#echo({ p: { q: $v } })",
      "c: [#echo([[$v]])*]",
      "c: \"{#echo([[$v]]); keeps}\"",
      "c: \"{#echo([[v]]); keeps}\"",
      "c: \"\"\"; same\n{#echo([[v]]); keeps}\n\"\"\""
    )
    for (text <- inner) withClue(text) {
      var cached = Option.empty[Fragment]
      val cache = directive("cache") { context =>
        if (cached.isEmpty) cached = Some(context.parse("t", text))
        cached.getOrElse(Fragment.None)
      }
      def load(source: String) =
        Psi.builder.withDirective("echo", echo).withDirective(cache._1, cache._2)
          .withTransformer("keeps", keeps)
          .withTransformer("same", StringToString.keeps)
          .withDepthLimit(6).build.fold(e => fail(e.toString), identity).parse("s", "v: 1\n" + source)
      // used again as deep as it was parsed, it fits still
      load("x: #cache").map(_.toString.nonEmpty) shouldBe Right(true)
      load("x: #cache\ny: #cache").map(_.toString.nonEmpty) shouldBe Right(true)
      load("x { y { z { u { w: #cache } } } }").left.map(_.errors) shouldBe
        Left(List(DepthExceeded(at(2, 20), 6, fatal = false)))
    }
  }

  it should "fail its call when built from a node too deep for where it lands" in {
    val node = Psi.parse("n", "p { q { r { } } }").fold(e => fail(e.toString), identity)
    val built = directive("built")(_ => Fragment(node))
    loads("#built*", built) shouldBe true
    errors("a { b { #built* } }", built) shouldBe List(DepthExceeded(at(1, 9), 3, fatal = false))
    errors("v: #built", built) shouldBe List(DepthExceeded(at(1, 4), 3, fatal = false))
    val list = Psi.parse("n", "l: [[[]]]").fold(e => fail(e.toString), identity)("l") match {
      case seq: Node.ISeq[?] => seq
      case other => fail(other.toString)
    }
    val listed = directive("listed")(_ => Fragment(list))
    loads("v: #listed", listed) shouldBe true
    errors("a { v: #listed }", listed) shouldBe List(DepthExceeded(at(1, 8), 3, fatal = false))
  }

  "A substitution" should "fail where the value it grafts does not fit, resolved from higher up" in {
    // `z` is resolved first for `r`, a path being looked up with no step for its levels, and grafts `b` 3 levels down
    errors("r: $x.y.w.z\nb { c: 1 }\nx { y { w { z: $b } } }") shouldBe
      List(DepthExceeded(at(3, 16), 3, fatal = false))
  }

  "Resolution" should "fail, once, at the innermost substitution when it goes past the limit" in {
    loads("a: $b\nb: $c\nc: $d\nd: 1") shouldBe true
    errors("a: $b\nb: $c\nc: $d\nd: $e\ne: 1") shouldBe List(ResolutionTooDeep(at(4, 4), "e", 3))
  }

  it should "count the levels it descends with the substitutions it follows" in {
    loads("m { n { o: $p } }\np: 1") shouldBe true
    errors("m { n { o: $p } }\np { q: 1 }") shouldBe List(ResolutionTooDeep(at(1, 12), "p", 3))
    // a path is looked up with no step for its levels
    loads("m { n { o: \"{$p.q}\" } }\np { q: 1 }") shouldBe true
    errors("m { n { o: \"{$p}\" } }\np: $r\nr: 1") shouldBe List(ResolutionTooDeep(at(2, 4), "r", 3))
  }

  it should "report the innermost substitution once, however many of its branches go past the limit" in {
    errors("a: $b\nb { c { d {}, e {}, f {} } }") shouldBe List(ResolutionTooDeep(at(1, 4), "b", 3))
  }

  it should "go past the limit or not whatever order the keys are written in" in {
    def chain(n: Int, link: String => String): List[String] =
      "a0: x" :: (1 to n).map(i => "a" + i.toString + ": " + link("a" + (i - 1).toString)).toList
    def graft(key: String) = "$" + key
    def concatenation(key: String) = "\"{$" + key + "}-\""
    for (link <- List(graft _, concatenation _)) {
      val (forward, reverse) = (chain(3, link), chain(4, link))
      loads(forward.mkString("\n")) shouldBe true
      loads(forward.reverse.mkString("\n")) shouldBe true
      // where it goes past is where the order resolves it: the last link written in order, the first in reverse
      val column = if (link("a") == graft("a")) 5 else 6
      errors(reverse.mkString("\n")) shouldBe List(ResolutionTooDeep(at(5, column), "a3", 3))
      errors(reverse.reverse.mkString("\n")) shouldBe List(ResolutionTooDeep(at(4, column), "a0", 3))
    }
  }

  it should "count a substitution resolved before as deep as resolving it went, where it stands in the tree too" in {
    // `a` resolved first, from the root, 2 steps deep: grafted 2 levels down it goes past, as it does in reverse
    errors("b { c: 1 }\na: $b\nx { y: $a }") shouldBe List(ResolutionTooDeep(at(3, 8), "a", 3))
    errors("x { y: $a }\na: $b\nb { c: 1 }") shouldBe List(ResolutionTooDeep(at(2, 4), "b", 3))
    // `p` resolved for `r` first, 1 step deep, then reached where it stands, 2 levels deep
    val first = "r: $x.y.p\nx { y { p: $c1 } }\nc1: $c0\nc0: v"
    val last = "x { y { p: $c1 } }\nc1: $c0\nc0: v\nr: $x.y.p"
    loader(4).parse("s", first).isRight shouldBe true
    loader(4).parse("s", last).isRight shouldBe true
    errors(first) shouldBe List(ResolutionTooDeep(at(2, 12), "c1", 3))
    errors(last) shouldBe List(ResolutionTooDeep(at(2, 5), "c0", 3))
  }

  "An index looked up again" should "go past the limit where walking to it would, whatever order the keys are in" in {
    // resolving `$t*` takes steps: a lookup from deep in a chain goes past the limit, whether a shallow one found the
    // element before it or not
    val sequence = "t: [a]\ns: [$t*, b]\n"
    val chain = "c1: $c2\nc2: $c3\nc3: $c4\nc4: $s[1]\n"
    def result(limit: Int, text: String) =
      Psi.builder
        .withDepthLimit(limit)
        .withSystemProperties(Map.empty)
        .build
        .fold(e => fail(e.toString), identity)
        .parse("s", text)
        .left
        .map(_.errors)
    result(5, sequence + "a: $s[1]\n" + chain) shouldBe Left(List(ResolutionTooDeep(at(7, 5), "s[1]", 5)))
    result(5, sequence + chain + "a: $s[1]\n") shouldBe Left(List(ResolutionTooDeep(at(6, 5), "s[1]", 5)))
    result(6, sequence + "a: $s[1]\n" + chain).isRight shouldBe true
    result(6, sequence + chain + "a: $s[1]\n").isRight shouldBe true
  }

  "An index from the end" should "count as deep as walking to the end, injections after its element included" in {
    val sequence = "t: [a]\ns: [b, $t*]\n"
    def result(limit: Int, index: String) =
      Psi.builder
        .withDepthLimit(limit)
        .withSystemProperties(Map.empty)
        .build
        .fold(e => fail(e.toString), identity)
        .parse("s", sequence + "c1: $c2\nc2: $c3\nc3: $c4\nc4: $s[" + index + "]\n")
        .left
        .map(_.errors)
    result(5, "0").isRight shouldBe true
    result(5, "-2") shouldBe Left(List(ResolutionTooDeep(at(6, 5), "s[-2]", 5)))
    result(6, "-2").isRight shouldBe true
  }

  "A chain of substitutions" should "go 128 links at the default limit, and no further, in either order" in {
    def chain(n: Int): List[String] =
      "a0: x" :: (1 to n).map(i => "a" + i.toString + ": $a" + (i - 1).toString).toList
    for {
      n <- List(128, 129, 100000)
      order <- List(chain(n), chain(n).reverse)
    }
      Psi.parse("s", order.mkString("\n")).isRight shouldBe n == 128
  }

  "A path of any length" should "be followed, rendered and described with no recursion" in {
    val path = Seq.fill(100000)("x").mkString(".")
    Psi.parse("s", "a: $?" + path).map(_.size) shouldBe Right(0)
    Psi.parse("s", "a: $" + path).left.map(_.errors.map(_.message)) shouldBe
      Left(List("nothing at '" + "x." * 10 + "…' to substitute"))
    Psi.parse("s", "a: x $" + path).left.map(_.errors.map(_.message)) shouldBe
      Left(List("a value right after another; values never join"))
    Psi.parse("s", "a \"{$" + path + "}\"").left.map(_.errors.map(_.message)) shouldBe
      Left(List("expected ':', ':=' or '{' after a key, found a quoted string \"{$" + "x." * 8 + "x…"))
  }

  "Input of any depth" should "give errors, never overflow the stack, at the default limit" in {
    val n = 100000
    val inputs = List(
      "a: " + "[" * n + "]" * n,
      "a " + "{ a " * n + "{}" + " }" * n,
      "a: " + "[" * n,
      Seq.fill(n)("a").mkString(".") + ": 1",
      "#x(" + "(" * n,
      "a: 1 " + "[" * n,
      (1 to n).map(i => "a" + i.toString + ": $a" + (i + 1).toString).mkString("\n"),
      // tags alone on their line, their value below: read past with no recursion
      "a:\n  " + "@t " * n + "1",
      "a:\n  - " + "@t " * n + "1",
      "a:\n  " + "@t " * n + "\n    1"
    )
    inputs.map(text => Psi.parse("s", text).isLeft) shouldBe inputs.map(_ => true)
  }

  "The report of an error at the end of a chain of substitutions written in order" should
    "not overflow the stack" in {
      val n = 100000
      val text =
        ("a0: null" +: (1 to n).map(i => "a" + i.toString + ": $a" + (i - 1).toString) :+
          ("b: \"{$a" + n.toString + "}\"")).mkString("\n")
      // a limit as high as the chain: written in order, each link finds the one before resolved, and nothing recurses
      val loader =
        Psi.builder.withDepthLimit(n + 1).withSystemProperties(Map.empty).build.fold(e => fail(e.toString), identity)
      // the stack a thread gets by default on most platforms, which the test runner's may well exceed
      var report: Either[Throwable, String] = Left(new IllegalStateException("never run"))
      val thread = new Thread(
        null,
        { () =>
          report =
            try Right(loader.parse("s", text).fold(_.message, root => fail(root.toString)))
            catch { case e: StackOverflowError => Left(e) }
        },
        "1 MB",
        1L << 20
      )
      thread.start()
      thread.join()
      report.map(_.length > PsiLocation.DescriptionLimit) shouldBe Right(true)
    }
}
