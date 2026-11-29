package h8io.cfg

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

import java.util.regex.Pattern

// On the JVM alone: the pattern needs ECMAScript 2018 in JavaScript, and a pass over every code point takes long there
class SafeKeyTest extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks {
  "isSafeKey" should "agree with the pattern it stands for on every code point, first and after a letter" in {
    val pattern = Pattern.compile("^[\\p{L}_][\\p{L}\\p{N}_-]*$")
    def agrees(key: String): Boolean = Id.isSafeKey(key) == pattern.matcher(key).matches()
    (Character.MIN_CODE_POINT to Character.MAX_CODE_POINT).iterator.map(c => new String(Character.toChars(c)))
      .filterNot(c => agrees(c) && agrees("a" + c) && agrees(c + "a"))
      .toList shouldBe empty
    agrees("") shouldBe true
    forAll((key: String) => agrees(key) shouldBe true)
  }
}
