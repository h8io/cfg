package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class TextTest extends AnyFlatSpec with Matchers {
  private val loader: PsiLoader =
    Psi.builder.withSystemProperties(Map.empty).build.fold(e => fail(e.toString), identity)

  private def write(dir: Path, name: String, bytes: Array[Byte]): Path = {
    val path = dir.resolve(name)
    Files.createDirectories(path.getParent)
    Files.write(path, bytes)
  }

  private def write(dir: Path, name: String, text: String): Path =
    write(dir, name, text.getBytes(StandardCharsets.UTF_8))

  private def url(path: Path): String = path.toUri.toURL.toString

  private def loaded(path: Path): Node.IMap[Id.Root] =
    loader(path.toUri.toURL).fold(errors => fail(errors.toString), identity)

  private def errors(path: Path): List[PsiError] = loader(path.toUri.toURL).fold(_.errors, root => fail(root.toString))

  private def at(path: Path, line: Int, column: Int): SourceLocation = SourceLocation(url(path), line, column)

  "#text(file: …)" should "give a file's text as one scalar, as it is, located at the call with the file behind it" in {
    val dir = Files.createTempDirectory("psi")
    val text = "line one\r\n  line two \n\n"
    val file = write(dir, "conf.d/motd", text)
    val main = write(dir, "main.psi", "motd: #text(file: \"conf.d/motd\")")
    loaded(main)("motd") shouldBe
      Node.IScalar.Plain(
        Id.Key("motd", Id.Root), None, text, DirectiveLocation(at(main, 1, 7), "text", at(file, 1, 1)))
  }

  it should "skip a byte order mark at the start, and keep one past it" in {
    val dir = Files.createTempDirectory("psi")
    val bom = "\uFEFF"
    write(dir, "marked", bom + "a" + bom + "b\n")
    write(dir, "mark", bom)
    write(dir, "empty", "")
    val root = loaded(write(dir, "main.psi", "a: #text(file: marked)\nb: #text(file: mark)\nc: #text(file: empty)"))
    root("a").asInstanceOf[Node.IScalar[Id]].value shouldBe "a" + bom + "b\n"
    root("b").asInstanceOf[Node.IScalar[Id]].value shouldBe ""
    root("c").asInstanceOf[Node.IScalar[Id]].value shouldBe ""
  }

  it should "look for no extension, reading the name as written" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "motd.psi", "a: 1")
    write(dir, "query.sql", "select 1")
    val main = write(dir, "main.psi", "a: #text(file: motd)\nb: #text(file: motd, optional: true)")
    errors(main) shouldBe List(DirectiveFailed(at(main, 1, 4), "text", IncludeNotFound("motd")))
    loaded(write(dir, "other.psi", "q: #text(file: query.sql)\nb: #text(file: motd, optional: true)")).toList
      .map(_.asInstanceOf[Node.IScalar[Id]].value) shouldBe List("select 1")
  }

  it should "fail on a file that is not UTF-8, optional or not, where the first byte that is not stands" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "latin", "ok\nna".getBytes(StandardCharsets.UTF_8) :+ 0xef.toByte :+ 'v'.toByte)
    val main = write(dir, "main.psi", "a: #text(file: latin)\nb: #text(file: latin, optional: true)")
    val error = TextNotUtf8(url(dir.resolve("latin")), 2, 3)
    errors(main) shouldBe
      List(DirectiveFailed(at(main, 1, 4), "text", error), DirectiveFailed(at(main, 2, 4), "text", error))
    error.message shouldBe url(dir.resolve("latin")) + " holds a byte that is not UTF-8, at 2:3"
    error.hint shouldBe Some("save the file as UTF-8")
  }

  "#text(resource: …) and #text(url: …)" should "read from the class path and from a URL" in {
    val dir = Files.createTempDirectory("psi")
    val file = write(dir, "token", "abc")
    val main = write(dir, "main.psi", s"r: #text(resource: \"text/hello.txt\")\nu: #text(url: \"${url(file)}\")")
    val root = loaded(main)
    root("r").asInstanceOf[Node.IScalar[Id]].value shouldBe "hello\n"
    root("u").asInstanceOf[Node.IScalar[Id]].value shouldBe "abc"
  }

  "#text" should "stand where any call does: in a string, early or late, and marked secret" in {
    val dir = Files.createTempDirectory("psi")
    val token = write(dir, "token", "abc")
    val main = write(
      dir,
      "main.psi",
      "name: token\nh: \"Bearer {#text(file: token)}\"\nl: #text(file: $name)\np: !#text(file: token)")
    val root = loaded(main)
    root("h").asInstanceOf[Node.IScalar[Id]].value shouldBe "Bearer abc"
    root("l").asInstanceOf[Node.IScalar[Id]].value shouldBe "abc"
    root("l") match {
      case l: Node.ISome[?] => l.location shouldBe DirectiveLocation(at(main, 3, 4), "text", at(token, 1, 1))
      case other => fail(other.toString)
    }
    root("p") match {
      case p: Node.IScalar.Secret[?] =>
        p.value shouldBe "abc"
        p.location shouldBe DirectiveLocation(at(main, 4, 5), "text", HiddenOrigin)
      case other => fail(other.toString)
    }
  }

  it should "give no map among fields" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "token", "abc")
    val main = write(dir, "main.psi", "#text(file: token)*")
    errors(main) shouldBe List(DirectiveNotMap(at(main, 1, 1), "text"))
  }

  it should "take its target as #include does" in {
    val dir = Files.createTempDirectory("psi")
    val main = write(dir, "main.psi", "a: #text(file: x, url: y)\nb: #text(file: x, optional: maybe)")
    errors(main) shouldBe List(
      DirectiveFailed(at(main, 1, 4), "text", IncludeTargets(List("file", "url"))),
      DirectiveFailed(at(main, 2, 4), "text", IncludeOptional("maybe")))
  }

  "#text in a source read from where a secret names it" should "name what it reads '***'" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "secret/inner.psi", "t: #text(file: tok)\nb: #text(file: bad)")
    write(dir, "secret/tok", "abc")
    write(dir, "secret/bad", Array(0xff.toByte))
    val main = write(dir, "main.psi", "s: #include(url: !\"" + url(dir.resolve("secret/inner.psi")) + "\")")
    // what fails in it fails the include, named by a secret
    errors(main) shouldBe List(FailedOnSecret(at(main, 1, 4), "'#include'"))
    write(dir, "secret/inner.psi", "t: #text(file: tok)")
    loaded(main)("s") match {
      case s: Node.IMap[?] =>
        s("t") match {
          case t: Node.IScalar.Secret[?] =>
            t.location shouldBe DirectiveLocation(SourceLocation("***", 1, 4), "text", SourceLocation("***", 1, 1))
          case other => fail(other.toString)
        }
      case other => fail(other.toString)
    }
  }

  "Reading turned off" should "disable #include and #text, and leave what the program gives read" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "token", "abc")
    val main = write(dir, "main.psi", "a: #text(file: token)\nb: #include(file: token)\nc: 1")
    val off = Psi.builder.disableReading.disableReading.build.fold(e => fail(e.toString), identity)
    off(main.toUri.toURL).fold(_.errors, root => fail(root.toString)) shouldBe
      List(DisabledDirective(at(main, 1, 4), "text"), DisabledDirective(at(main, 2, 4), "include"))
    off(write(dir, "plain.psi", "c: 1").toUri.toURL).map(_.size) shouldBe Right(1)
  }

  it should "keep #include and #text from being registered" in {
    val nothing = new Directive {
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(Fragment.None)
    }
    Psi.builder.disableReading.withDirective("text", nothing).build shouldBe
      Left(PsiBuildErrors(::(DuplicateDirective("text"), Nil)))
  }
}
