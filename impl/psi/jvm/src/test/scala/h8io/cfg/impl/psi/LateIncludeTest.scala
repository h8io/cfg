package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

class LateIncludeTest extends AnyFlatSpec with Matchers {

  private val loader: PsiLoader =
    Psi.builder.withSystemProperties(Map.empty).build.fold(e => fail(e.toString), identity)

  private def write(dir: Path, name: String, text: String): Path =
    Files.write(dir.resolve(name), text.getBytes(StandardCharsets.UTF_8))

  private def url(path: Path): String = path.toUri.toURL.toString

  private def loaded(path: Path): Node.IMap[Id.Root] =
    loader(path.toUri.toURL).fold(errors => fail(errors.toString), identity)

  private def errors(path: Path): List[PsiError] = loader(path.toUri.toURL).fold(_.errors, root => fail(root.toString))

  "#include with a target computed" should "read it once substitutions are resolved, its keys then in the tree" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "prod.psi", "port: 5432\nhost: $env.host")
    val main = write(dir, "main.psi",
      "env { name: prod, host: db }\ndb { #include(file: \"{$env.name}.psi\")* }\n" +
        "url: \"{$db.host}:{$db.port}\"")
    loaded(main).toString shouldBe
      "env:\n  name: prod\n  host: db\ndb:\n  port: 5432\n  host: db\nurl: db:5432\n"
  }

  it should "reset with a `:=` what its key held before, as with a target written out" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "x.psi", "pool := { max: 4 }")
    List("x.psi", "$f").foreach { target =>
      val main = write(dir, "main.psi", "f: x.psi\ndb { pool { min: 1 }, port: 1 }\ndb: #include(file: " + target + ")")
      loaded(main).toString shouldBe "f: x.psi\ndb:\n  pool:\n    max: 4\n  port: 1\n"
    }
  }

  it should "report a source already on the stack that led to it as a cycle" in {
    val dir = Files.createTempDirectory("psi")
    val main = write(dir, "main.psi", "self: main.psi\nx { #include(file: $self)* }")
    errors(main) shouldBe List(DirectiveCycle(SourceLocation(url(main), 2, 5), ::(url(main), List(url(main)))))
  }

  it should "be a cycle when what it brings is what its target is computed from" in {
    val dir = Files.createTempDirectory("psi")
    write(dir, "x.psi", "name: x.psi")
    val main = write(dir, "main.psi", "x { #include(file: $x.name)* }")
    errors(main) shouldBe List(SubstitutionCycle(SourceLocation(url(main), 1, 20), "x.name"))
  }

  it should "take its targets as text" in {
    val dir = Files.createTempDirectory("psi")
    val main = write(dir, "main.psi", "x: #include(file: [a])")
    errors(main) shouldBe
      List(DirectiveFailed(SourceLocation(url(main), 1, 4), "include", ArgumentNotScalar("file", "a sequence")))
  }

  it should "report the errors of the source it parses with the rest, after the sources of the load" in {
    val dir = Files.createTempDirectory("psi")
    val broken = write(dir, "broken.psi", "a: [")
    val main = write(dir, "main.psi", "n: broken.psi\nx: #include(file: $n)\ny: $nowhere")
    errors(main) shouldBe
      List(
        UnresolvedSubstitution(SourceLocation(url(main), 3, 4), "nowhere"),
        UnclosedBracket(SourceLocation(url(broken), 1, 4), '['))
  }
}
