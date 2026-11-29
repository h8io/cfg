package h8io.cfg.impl.psi

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.Files

class IncludedInjectionTest extends AnyFlatSpec with Matchers {
  "A marked substitution" should "stand in the block a source with one at its top is included in" in {
    val file = Files.createTempFile("injection", ".psi")
    try {
      Files.write(file, "$a*\ny: 2".getBytes(StandardCharsets.UTF_8))
      Psi.parse("s", "a { x: 1 }\nb { #include(url: \"" + file.toUri.toString + "\")* }")
        .fold(e => fail(e.toString), _("b").toString) shouldBe "x: 1\ny: 2"
    } finally Files.delete(file)
  }
}
