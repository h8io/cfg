package h8io.cfg.impl.psi

import com.sun.net.httpserver.HttpServer
import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.io.{FileNotFoundException, IOException}
import java.nio.charset.StandardCharsets
import java.net.{InetAddress, InetSocketAddress}
import java.nio.file.{Files, Path, Paths}
import java.nio.file.attribute.PosixFilePermissions
import java.util.zip.{ZipEntry, ZipOutputStream}

class IncludeTest extends AnyFlatSpec with Matchers {

  private val loader: PsiLoader =
    Psi.builder.withSystemProperties(Map.empty).build.fold(e => fail(e.toString), identity)

  private def write(dir: Path, name: String, text: String): Path = {
    val path = dir.resolve(name)
    Files.createDirectories(path.getParent)
    Files.write(path, text.getBytes(StandardCharsets.UTF_8))
  }

  private def url(path: Path): String = path.toUri.toURL.toString

  private def loaded(path: Path): Node.IMap[Id.Root] =
    loader(path.toUri.toURL).fold(errors => fail(errors.toString), identity)

  private def errors(path: Path): List[PsiError] = loader(path.toUri.toURL).fold(_.errors, root => fail(root.toString))

  private def scalar(root: Node.IMap[Id.Root], key: String): Node.ISome[Id] =
    root(key) match {
      case some: Node.ISome[?] => some
      case other => fail(other.toString)
    }

  "#include(file: …)" should "read a file relative to the including one, named by the URL it resolves to" in {
    val dir = Files.createTempDirectory("psi")
    val main = write(dir, "main.psi", "a: 0\nb: 0\n#include(file: \"conf.d/extra.psi\")*\nb: 2")
    write(dir, "conf.d/extra.psi", "a: 1\nb: 1\n#include(\"nested\")*\nn: #include(file: 'nested.psi')")
    write(dir, "conf.d/nested.psi", "c: 3")
    val root = loaded(main)
    root("a") shouldBe
      Node.IScalar.Plain(Id.Key("a", Id.Root), None, "1", SourceLocation(url(dir.resolve("conf.d/extra.psi")), 1, 4))
    root("b") shouldBe Node.IScalar.Plain(Id.Key("b", Id.Root), None, "2", SourceLocation(url(main), 4, 4))
    root("c") shouldBe
      Node.IScalar.Plain(Id.Key("c", Id.Root), None, "3", SourceLocation(url(dir.resolve("conf.d/nested.psi")), 1, 4))
    root("n") match {
      case map: Node.IMap[?] =>
        map.location shouldBe SourceLocation(url(dir.resolve("conf.d/nested.psi")), 1, 1)
        map.size shouldBe 1
      case other => fail(other.toString)
    }
  }

  it should "look for a name with no extension as .Ψ, .ψ and .psi, in that order" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "x.Ψ", "v: upper")
    write(dir, "x.ψ", "v: lower")
    write(dir, "x.psi", "v: ascii")
    write(dir, "y.ψ", "v: lower")
    write(dir, "y.psi", "v: ascii")
    write(dir, "z.psi", "v: ascii")
    def value(name: String) =
      scalar(loaded(write(dir, "main.psi", "#include(file: \"" + name + "\")*")), "v").toString
    value("x") should include("upper")
    value("y") should include("lower")
    value("z") should include("ascii")
    write(dir, "with space/w.psi", "v: spaced")
    value("with space/w.psi") should include("spaced")
    write(dir, "conf.d/u.psi", "v: dotted")
    value("conf.d/u") should include("dotted")
    write(dir, "v.psi", "v: root")
    value(dir.resolve("v").toString) should include("root")
    loaded(write(dir, "root.psi", "#include(file: \"/\", optional: true)*")).size shouldBe 0
  }

  it should "read an absolute path, and resolve a relative one in a text source against the working directory" in {
    val file = write(Files.createTempDirectory("psi"), "abs.psi", "v: 1")
    val relative = Paths.get("").toAbsolutePath.relativize(file).toString
    def v(text: String) = loader.parse("s", text).map(scalar(_, "v").toString)
    v("#include(file: \"" + file.toString + "\")*").map(_.contains("1")) shouldBe Right(true)
    v("#include(file: \"" + relative + "\")*").map(_.contains("1")) shouldBe Right(true)
  }

  it should "resolve against an entry of a jar" in {
    val jar = Files.createTempDirectory("psi").resolve("conf.jar")
    val out = new ZipOutputStream(Files.newOutputStream(jar))
    try
      for ((name, text) <- List("conf/a.psi" -> "#include(file: \"b\")*", "conf/b.psi" -> "v: jarred")) {
        out.putNextEntry(new ZipEntry(name))
        out.write(text.getBytes(StandardCharsets.UTF_8))
        out.closeEntry()
      }
    finally out.close()
    val entry = java.net.URI.create("jar:" + jar.toUri.toString + "!/conf/a.psi").toURL
    loader(entry).map(scalar(_, "v")) shouldBe
      Right(Node.IScalar.Plain(
        Id.Key("v", Id.Root), None, "jarred", SourceLocation("jar:" + jar.toUri.toString + "!/conf/b.psi", 1, 4)))
  }

  "#include(resource: …)" should "read from the class path, with the context class loader or Psi's own" in {
    def host(text: String) = loader.parse("s", text).map(_("server").isInstanceOf[Node.IMap[?]])
    host("#include(resource: \"base\")*") shouldBe Right(true)
    val thread = Thread.currentThread
    val context = thread.getContextClassLoader
    thread.setContextClassLoader(null)
    try host("#include(resource: \"base.psi\")*") shouldBe Right(true)
    finally thread.setContextClassLoader(context)
    loader.parse("s", "#include(resource: \"missing\", optional: true)*").map(_.isEmpty) shouldBe Right(true)
  }

  "#include(url: …)" should "read an absolute URL as written, and refuse one that is not" in {
    val file = write(Files.createTempDirectory("psi"), "u.psi", "v: 1")
    loader.parse("s", "#include(url: \"" + url(file) + "\")*").map(_.size) shouldBe Right(1)
    loader.parse("s", "#include(url: \"u.psi\")*\n#include(url: \"a b:c\")*").left.map(_.errors) shouldBe
      Left(
        List(
          DirectiveFailed(SourceLocation("s", 1, 1), "include", IncludeInvalidTarget("u.psi")),
          DirectiveFailed(SourceLocation("s", 2, 1), "include", IncludeInvalidTarget("a b:c"))
        ))
  }

  "An include" should "tolerate only a target not found when optional" in {
    val dir = Files.createTempDirectory("psi")
    val notZip = write(dir, "not.zip", "not a zip")
    val bytes = dir.resolve("bytes.psi")
    Files.write(bytes, Array[Byte]('a', ':', ' ', -1))
    val main = write(
      dir,
      "main.psi",
      "#include(file: \"missing\", optional: true)*\n#include(file: \"missing\")*\n" +
        "#include(url: \"jar:" + url(notZip) + "!/x.psi\", optional: true)*\n" +
        "#include(file: \"bytes.psi\", optional: true)*\n#include(file: \"x\", optional: yes)*\n" +
        "#include(file: \"x\", url: \"y\")*\n#include*\n#include(url: \"a b\")*"
    )
    val location = SourceLocation(url(main), _: Int, 1)
    errors(main) match {
      case List(
            DirectiveFailed(l2, "include", IncludeNotFound("missing")),
            DirectiveFailed(l3, "include", IncludeUnreadable(target, cause)),
            DirectiveFailed(l5, "include", IncludeOptional("yes")),
            DirectiveFailed(l6, "include", IncludeTargets(List("file", "url"))),
            DirectiveFailed(l7, "include", IncludeTargets(Nil)),
            DirectiveFailed(l8, "include", IncludeInvalidTarget("a b")),
            // the included source's, after every error of the source including it
            InvalidEncoding(encoding)
          ) =>
        List(l2, l3, l5, l6, l7, l8) shouldBe List(2, 3, 5, 6, 7, 8).map(location)
        target shouldBe "jar:" + url(notZip) + "!/x.psi"
        cause shouldBe an[IOException]
        cause should not be a[FileNotFoundException]
        encoding shouldBe SourceLocation(url(bytes), 1, 4)
      case other => fail(other.toString)
    }
  }

  it should "not take a file it may not read for one not there" in {
    val dir = Files.createTempDirectory("psi")
    val locked = write(dir, "x.Ψ", "v: locked")
    write(dir, "x.psi", "v: open")
    Files.setPosixFilePermissions(locked, java.util.Collections.emptySet())
    assume(!Files.isReadable(locked), "the tests run with every permission")
    val main = write(dir, "main.psi", "#include(file: \"x\")*\n#include(file: \"x.Ψ\", optional: true)*")
    errors(main) match {
      case List(
            DirectiveFailed(_, "include", IncludeUnreadable("x", _)),
            DirectiveFailed(_, "include", IncludeUnreadable("x.Ψ", _))) => succeed
      case other => fail(other.toString)
    }
  }

  it should "know a jar entry and the jar itself not there" in {
    val dir = Files.createTempDirectory("psi")
    val jar = dir.resolve("c.jar")
    val out = new ZipOutputStream(Files.newOutputStream(jar))
    try {
      out.putNextEntry(new ZipEntry("a.psi"))
      out.write("v: 1".getBytes(StandardCharsets.UTF_8))
      out.closeEntry()
    } finally out.close()
    def entry(name: String) = "jar:" + url(jar) + "!/" + name
    val missingJar = "jar:" + url(dir.resolve("none.jar")) + "!/a.psi"
    loader.parse(
      "s",
      "#include(url: \"" + entry("b.psi") + "\", optional: true)*\n#include(url: \"" + missingJar +
        "\", optional: true)*\nx: #include(url: \"" + entry("a.psi") + "\")"
    ).map(_.size) shouldBe Right(1)
    loader.parse("s", "#include(url: \"" + entry("b.psi") + "\")*").left.map(_.errors) shouldBe
      Left(List(DirectiveFailed(SourceLocation("s", 1, 1), "include", IncludeNotFound(entry("b.psi")))))
  }

  private val jarBytes: Array[Byte] = {
    val bytes = new java.io.ByteArrayOutputStream
    val out = new ZipOutputStream(bytes)
    try {
      out.putNextEntry(new ZipEntry("a.psi"))
      out.write("w: 2".getBytes(StandardCharsets.UTF_8))
      out.closeEntry()
    } finally out.close()
    bytes.toByteArray
  }

  it should "take a page not found for a target not there, and any other failure for one it cannot read" in {
    val server = HttpServer.create(new InetSocketAddress(InetAddress.getLoopbackAddress, 0), 0)
    server.createContext(
      "/",
      { exchange =>
        val (status, body) = exchange.getRequestURI.getPath match {
          case "/ok.psi" => (200, "v: 1")
          case "/fail.psi" => (500, "")
          case "/c.jar" => (200, "")
          case _ => (404, "")
        }
        val bytes = if (exchange.getRequestURI.getPath == "/c.jar") jarBytes else body.getBytes(StandardCharsets.UTF_8)
        exchange.sendResponseHeaders(status, if (bytes.isEmpty) -1L else bytes.length.toLong)
        if (bytes.nonEmpty) exchange.getResponseBody.write(bytes)
        exchange.close()
      }
    )
    server.start()
    try {
      val base = "http://" + server.getAddress.getHostString + ":" + server.getAddress.getPort.toString + "/"
      loader.parse(
        "s",
        "#include(url: \"" + base + "ok.psi\")*\n#include(url: \"" + base + "none.psi\", optional: true)*\n" +
          "#include(url: \"jar:" + base + "c.jar!/a.psi\")*\n#include(url: \"jar:" + base +
          "c.jar!/b.psi\", optional: true)*"
      ).map(_.size) shouldBe Right(2)
      loader.parse("s", "#include(url: \"" + base + "none.psi\")*\n#include(url: \"" + base + "fail.psi\")*") match {
        case Left(PsiErrors(
              ::(
                DirectiveFailed(_, "include", IncludeNotFound(_)),
                List(DirectiveFailed(_, "include", IncludeUnreadable(_, cause)))))) =>
          cause should not be a[FileNotFoundException]
        case other => fail(other.toString)
      }
    } finally server.stop(0)
  }

  it should "take a file URL with a host for no path" in {
    loader.parse("s", "#include(url: \"file://host/x.psi\")*").left.map(_.errors) shouldBe
      Left(List(DirectiveFailed(SourceLocation("s", 1, 1), "include", IncludeInvalidTarget("file://host/x.psi"))))
  }

  it should "be caught in a cycle" in {
    val dir = Files.createTempDirectory("psi")
    val a = write(dir, "a.psi", "#include(file: \"b\")*")
    write(dir, "b.psi", "#include(file: \"a.psi\")*")
    val b = url(dir.resolve("b.psi"))
    errors(a) shouldBe List(DirectiveCycle(SourceLocation(b, 1, 1), ::(url(a), List(b, url(a)))))
  }

  "Errors in an included source" should "come right after those of the source including it" in {
    val dir = Files.createTempDirectory("psi")
    val m = write(dir, "m.psi", "x: $nope1\n#include(file: \"i\")*")
    write(dir, "i.psi", "y: $nope2")
    val n = write(dir, "n.psi", "z: $nope3")
    loader(m.toUri.toURL, n.toUri.toURL).left.map(_.errors) shouldBe
      Left(
        List(
          UnresolvedSubstitution(SourceLocation(url(m), 1, 4), "nope1"),
          UnresolvedSubstitution(SourceLocation(url(dir.resolve("i.psi")), 1, 4), "nope2"),
          UnresolvedSubstitution(SourceLocation(url(n), 1, 4), "nope3")
        ))
  }

  they should "be told apart, and each come after its own includer, when two are included by the same name" in {
    val dir = Files.createTempDirectory("psi")
    val m = write(dir, "m/root.psi", "x: $nope1\n#include(file: \"common.psi\")*")
    val n = write(dir, "n/root.psi", "y: $nope3\n#include(file: \"common.psi\")*")
    write(dir, "m/common.psi", "a: $nope2")
    write(dir, "n/common.psi", "b: $nope4")
    loader(m.toUri.toURL, n.toUri.toURL).left.map(_.errors) shouldBe
      Left(
        List(
          UnresolvedSubstitution(SourceLocation(url(m), 1, 4), "nope1"),
          UnresolvedSubstitution(SourceLocation(url(dir.resolve("m/common.psi")), 1, 4), "nope2"),
          UnresolvedSubstitution(SourceLocation(url(n), 1, 4), "nope3"),
          UnresolvedSubstitution(SourceLocation(url(dir.resolve("n/common.psi")), 1, 4), "nope4")
        ))
  }

  "An include's errors" should "say what went wrong" in {
    IncludeTargets(List("file", "url")).message shouldBe
      "exactly one of file, resource and url is required, given [file, url]"
    IncludeOptional("yes").message shouldBe "optional is true or false, not yes"
    IncludeInvalidTarget("a b").message shouldBe "a b is no path or URL"
    IncludeNotFound("x").message shouldBe "x is not found"
    IncludeUnreadable("x", new IOException("boom")).message shouldBe "x cannot be read: java.io.IOException: boom"
  }

  "#include(file: …)" should "read a relative path with a colon in its first segment, which is no scheme" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "part:one.psi", "a: 1")
    write(dir, "sub/b:c.psi", "b: 2")
    val root = loaded(write(dir, "main.psi", "#include(file: \"part:one.psi\")*\n#include(file: \"sub/b:c.psi\")*"))
    root.iterator.map {
      case Node.IScalar(_, _, text, location) => text -> location
      case other => fail(other.toString)
    }.toList shouldBe
      List("1" -> SourceLocation(url(dir.resolve("part:one.psi")), 1, 4),
        "2" -> SourceLocation(url(dir.resolve("sub/b:c.psi")), 1, 4))
  }

  "#include(…, optional: true)*" should "fail on a target it cannot tell is there, its directory denying access" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "locked/x.psi", "a: 1")
    write(dir, "locked/x.jar", "not a jar")
    val jar = "jar:" + url(dir.resolve("locked/x.jar")) + "!/x.psi"
    val main = write(
      dir,
      "main.psi",
      "#include(file: \"locked/x.psi\", optional: true)*\n#include(url: \"" + jar + "\", optional: true)*")
    val locked = dir.resolve("locked")
    Files.setPosixFilePermissions(locked, PosixFilePermissions.fromString("---------"))
    try {
      assume(!Files.exists(locked.resolve("x.psi")), "access is not denied: running as root")
      errors(main).map {
        case DirectiveFailed(_, "include", IncludeUnreadable(target, _)) => target
        case other => fail(other.toString)
      } shouldBe List("locked/x.psi", jar)
    } finally Files.setPosixFilePermissions(locked, PosixFilePermissions.fromString("rwx------"))
  }

  "An error resolving a source included twice" should "be reported once" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "common.psi", "x: $missing")
    val main = write(dir, "main.psi", "a { #include(file: \"common.psi\")* }\nb { #include(file: \"common.psi\")* }")
    errors(main) shouldBe List(UnresolvedSubstitution(SourceLocation(url(dir.resolve("common.psi")), 1, 4), "missing"))
  }

  "#include(url: …)" should "read a file: URL with a fragment, as a source given so is read" in {
    val dir = Files.createTempDirectory("psi")
    val target = url(write(dir, "a.psi", "v: 1")) + "#fragment*"
    scalar(loaded(write(dir, "main.psi", "#include(url: \"" + target + "\")*")), "v") match {
      case Node.IScalar(_, _, text, _) => text shouldBe "1"
      case other => fail(other.toString)
    }
    loader(new java.net.URI(target).toURL).map(_.size) shouldBe Right(1)
  }

  "An error in a source two sources include" should "be reported once" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "common.psi", "a: [")
    val a = write(dir, "a.psi", "#include(file: \"common.psi\")*")
    val b = write(dir, "b.psi", "#include(file: \"common.psi\")*")
    loader(a.toUri.toURL, b.toUri.toURL).left.map(_.errors) shouldBe
      Left(List(UnclosedBracket(SourceLocation(url(dir.resolve("common.psi")), 1, 4), '[')))
  }

  "An include of a jar itself, naming no entry" should "fail as unreadable, optional or not" in {
    val dir = Files.createTempDirectory("psi")
    val jar = dir.resolve("c.jar")
    val out = new ZipOutputStream(Files.newOutputStream(jar))
    try {
      out.putNextEntry(new ZipEntry("a.psi"))
      out.closeEntry()
    } finally out.close()
    val root = "jar:" + url(jar) + "!/"
    loader.parse("s", "#include(url: \"" + root + "\")*\n#include(url: \"" + root + "\", optional: true)*") match {
      case Left(PsiErrors(
            ::(
              DirectiveFailed(_, "include", IncludeUnreadable(`root`, first)),
              List(DirectiveFailed(_, "include", IncludeUnreadable(`root`, second)))))) =>
        List(first, second).foreach(_ should not be a[FileNotFoundException])
      case other => fail(other.toString)
    }
  }

  "A source two sources include that cannot read its own include" should "be reported once" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "broken.jar", "not a jar")
    write(dir, "common.psi", "#include(url: \"jar:" + url(dir.resolve("broken.jar")) + "!/x.psi\")*")
    val a = write(dir, "a.psi", "#include(file: \"common.psi\")*")
    val b = write(dir, "b.psi", "#include(file: \"common.psi\")*")
    loader(a.toUri.toURL, b.toUri.toURL).left.map(_.errors.map(_.location)) shouldBe
      Left(List(SourceLocation(url(dir.resolve("common.psi")), 1, 1)))
  }

  "An include of an entry of a multi-release jar" should "find it as of the version the JVM runs with #runtime" in {
    val jar = Files.createTempDirectory("psi").resolve("c.jar")
    val out = new ZipOutputStream(Files.newOutputStream(jar))
    try
      for ((name, text) <- List(
          "META-INF/MANIFEST.MF" -> "Manifest-Version: 1.0\r\nMulti-Release: true\r\n",
          "META-INF/versions/9/only.psi" -> "v: nine")) {
        out.putNextEntry(new ZipEntry(name))
        out.write(text.getBytes(StandardCharsets.UTF_8))
        out.closeEntry()
      }
    finally out.close()
    val entry = "jar:" + url(jar) + "!/only.psi"
    loader.parse("s", "#include(url: \"" + entry + "#runtime\")*").map(_("v")) match {
      case Right(Node.IScalar(_, _, text, _)) => text shouldBe "nine"
      case other => fail(other.toString)
    }
    loader.parse("s", "#include(url: \"" + entry + "\")*").left.map(_.errors) shouldBe
      Left(List(DirectiveFailed(SourceLocation("s", 1, 1), "include", IncludeNotFound(entry))))
  }

  "A source read from where a secret names it" should "be named '***', and so be what it reads" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "secret.psi", "a: 1\nr: #include(file: 'rel.psi')")
    write(dir, "rel.psi", "b: 2")
    val main =
      write(
        dir, "main.psi", "s: #include(url: !\"" + url(dir.resolve("secret.psi")) + "\")\np: #include(file: 'rel.psi')")
    val root = loaded(main)
    val s = root("s").asInstanceOf[Node.IMap[Id.Key]]
    s("a") shouldBe Node.IScalar.Secret(Id.Key("a", Id.Key("s", Id.Root)), None, "1", SourceLocation("***", 1, 4))
    s("r") match {
      case r: Node.IMap[?] => scalar(r.asInstanceOf[Node.IMap[Id.Root]], "b").location shouldBe
          SourceLocation("***", 1, 4)
      case other => fail(other.toString)
    }
    root("p") match {
      case p: Node.IMap[?] => scalar(p.asInstanceOf[Node.IMap[Id.Root]], "b").location shouldBe
          SourceLocation(url(dir.resolve("rel.psi")), 1, 4)
      case other => fail(other.toString)
    }
    write(dir, "missing.psi", "a: $nope")
    val failing = write(dir, "failing.psi", "s: #include(url: !\"" + url(dir.resolve("missing.psi")) + "\")")
    errors(failing) shouldBe List(UnresolvedSubstitution(SourceLocation("***", 1, 4), "nope"))
  }

  it should "show a directive failing in it, late too, by its name alone, what it read named by the secret" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "late.psi", "r: #include(file: $n)")
    val main = write(dir, "main.psi", "n: gone.psi\ns: #include(url: !\"" + url(dir.resolve("late.psi")) + "\")")
    errors(main) shouldBe List(FailedOnSecret(SourceLocation("***", 1, 4), Message.directive("include")))
    write(dir, "early.psi", "r: #include(file: gone.psi)")
    val early = write(dir, "early-main.psi", "s: #include(url: !\"" + url(dir.resolve("early.psi")) + "\")")
    errors(early) shouldBe List(FailedOnSecret(SourceLocation(url(early), 1, 4), Message.directive("include")))
  }

  "Sources named '***'" should "keep apart the late calls standing at one place in each" in {
    val dir = Files.createTempDirectory("psi")
    val a = write(dir, "a.psi", "db { #prop($a)* }")
    val b = write(dir, "b.psi", "db { #prop($b)* }")
    val main = write(
      dir,
      "main.psi",
      "a: left\nb: right\n#include(url: !\"" + url(a) + "\")*\n#include(url: !\"" + url(b) + "\")*")
    val props = Psi.builder.withSystemProperties(Map("left.x" -> "1", "right.y" -> "2")).build.fold(
      e => fail(e.toString), identity)
    props(main.toUri.toURL).fold(e => fail(e.toString), _("db").toString) shouldBe "x: !\"***\"\ny: !\"***\""
  }
}
