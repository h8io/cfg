package h8io.cfg.impl.psi

import h8io.cfg.{INode, Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.Base64

class Base64Test extends AnyFlatSpec with Matchers {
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

  private def scalar(node: INode[Id]): String =
    node match {
      case Node.IScalar(_, _, text, _) => text
      case other => fail(other.toString)
    }

  "#base64(file: …)" should
    "give a file's bytes, as they are, in Base64, located at the call with the file behind it" in {
      val dir = Files.createTempDirectory("psi")
      val bytes = Array(0xef, 0xbb, 0xbf, 0x00, 0xff, 0xfe, 0x0a, 0x0d).map(_.toByte)
      val file = write(dir, "keys/store.p12", bytes)
      val main = write(dir, "main.psi", "store: #base64(file: \"keys/store.p12\")")
      loaded(main)("store") shouldBe Node.IScalar.Plain(
        Id.Key("store", Id.Root), None, "77u/AP/+Cg0=", DirectiveLocation(at(main, 1, 8), "base64", at(file, 1, 1)))
      Base64.getDecoder.decode("77u/AP/+Cg0=").toList shouldBe bytes.toList
    }

  it should "pad with '=', write '+' and '/', break no line, and give an empty file as empty" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "one", Array(0xfb.toByte))
    write(dir, "two", Array(0xfb, 0xff).map(_.toByte))
    write(dir, "three", Array(0xfb, 0xff, 0xbf).map(_.toByte))
    write(dir, "empty", Array.emptyByteArray)
    write(dir, "long", Array.fill(100)(0.toByte))
    val root = loaded(
      write(
        dir,
        "main.psi",
        "a: #base64(file: one)\nb: #base64(file: two)\nc: #base64(file: three)\nd: #base64(file: empty)\n" +
          "e: #base64(file: long)"))
    List("a", "b", "c", "d").map(key => scalar(root(key))) shouldBe List("+w==", "+/8=", "+/+/", "")
    scalar(root("e")) shouldBe "A" * 134 + "=="
  }

  it should "look for no extension, reading the name as written, and take its target as #include does" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "key.psi", "a: 1")
    val main = write(
      dir,
      "main.psi",
      "a: #base64(file: key)\nb: #base64(file: key, optional: true)\nc: #base64(file: x, url: y)\n" +
        "d: #base64(file: x, optional: maybe)")
    errors(main) shouldBe List(
      DirectiveFailed(at(main, 1, 4), "base64", IncludeNotFound("key")),
      DirectiveFailed(at(main, 3, 4), "base64", IncludeTargets(List("file", "url"))),
      DirectiveFailed(at(main, 4, 4), "base64", IncludeOptional("maybe"))
    )
  }

  "#base64(resource: …) and #base64(url: …)" should "read from the class path and from a URL" in {
    val dir = Files.createTempDirectory("psi")
    val file = write(dir, "abc", "abc")
    val root = loaded(
      write(dir, "main.psi", "r: #base64(resource: \"text/hello.txt\")\nu: #base64(url: \"" + url(file) + "\")"))
    scalar(root("r")) shouldBe "aGVsbG8K"
    scalar(root("u")) shouldBe "YWJj"
  }

  "#base64" should "stand where any call does: in a string, late, and marked secret" in {
    val dir = Files.createTempDirectory("psi")
    val key = write(dir, "key", "abc")
    val main = write(
      dir,
      "main.psi",
      "name: key\nh: \"Basic {#base64(file: key)}\"\nl: #base64(file: $name)\np: !#base64(file: key)")
    val root = loaded(main)
    scalar(root("h")) shouldBe "Basic YWJj"
    root("l") match {
      case l: Node.ISome[?] => l.location shouldBe DirectiveLocation(at(main, 3, 4), "base64", at(key, 1, 1))
      case other => fail(other.toString)
    }
    root("p") match {
      case p: Node.IScalar.Secret[?] =>
        p.value shouldBe "YWJj"
        p.location shouldBe DirectiveLocation(at(main, 4, 5), "base64", HiddenOrigin)
      case other => fail(other.toString)
    }
  }

  it should "give no map among fields" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "key", "abc")
    val main = write(dir, "main.psi", "#base64(file: key)*")
    errors(main) shouldBe List(DirectiveNotMap(at(main, 1, 1), "base64"))
  }

  it should "be disabled with reading, and keep its name from being registered" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "key", "abc")
    val main = write(dir, "main.psi", "a: #base64(file: key)")
    val off = Psi.builder.disableReading.build.fold(e => fail(e.toString), identity)
    off(main.toUri.toURL).fold(_.errors, root => fail(root.toString)) shouldBe
      List(DisabledDirective(at(main, 1, 4), "base64"))
    val nothing = new Directive {
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(Fragment.None)
    }
    Psi.builder.withDirective("base64", nothing).build shouldBe
      Left(PsiBuildErrors(::(DuplicateDirective("base64"), Nil)))
  }
}
