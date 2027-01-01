package h8io.cfg.decoder

import h8io.cfg.Node
import org.scalacheck.Gen
import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

import java.util.concurrent.TimeUnit
import scala.concurrent.duration.*

class ScalarDecodersTest extends AnyFlatSpec with Matchers with ScalaCheckPropertyChecks {
  import Tree.*

  private def read[A: Decoder](text: String): Either[DecodingErrors, A] = Decoder.decode[A](plain(Port, text))

  private def refused[A: Decoder](expected: String)(texts: List[String]): Assertion = {
    for (text <- texts) withClue("'" + text.take(40) + "': ") {
      val node = plain(Port, text)
      Decoder.decode[A](node) shouldBe Decoder.refuse(node, expected)
    }
    val nul = Node.INull(Port, None, At("f:3:7"))
    Decoder.decode[A](nul) shouldBe Decoder.refuse(nul, expected)
    val none = Node.INone(Port, At("f:1:1"))
    Decoder.decode[A](none) shouldBe Decoder.refuse(none, expected)
  }

  /** What no number is, whatever its type. */
  private val NoNumber =
    List(
      "", " ", "abc", " 1", "1 ", "1\n", "--1", "+", "0x10", "1_000", "1,5", "1d", "1f", "1L", "٣", "NaN", "Infinity")

  private val NoWhole = NoNumber ++ List("1.0", "1e3", "100000.0")

  private val NoDecimal = NoNumber ++ List(".5", "5.", "1e", "1e1.5", "e5", "0x1p3", "-.inf")

  "A String" should "be the text of any scalar" in {
    read[String]("") shouldBe Right("")
    read[String](" 1 ") shouldBe Right(" 1 ")
    Decoder.decode[String](secret(Port, "hunter2")) shouldBe Right("hunter2")
    refused[String]("a String")(Nil)
  }

  "A Boolean" should "be true or false alone" in {
    read[Boolean]("true") shouldBe Right(true)
    read[Boolean]("false") shouldBe Right(false)
    refused[Boolean]("a Boolean (true or false)")(
      List("True", "TRUE", "yes", "no", "on", "off", "1", "0", "", " true"))
  }

  "A whole number" should "be read where it is in range" in {
    forAll((n: Byte) => read[Byte](n.toString) shouldBe Right(n))
    forAll((n: Short) => read[Short](n.toString) shouldBe Right(n))
    forAll((n: Int) => read[Int](n.toString) shouldBe Right(n))
    forAll((n: Long) => read[Long](n.toString) shouldBe Right(n))
    forAll((n: BigInt) => read[BigInt](n.toString) shouldBe Right(n))
  }

  it should "take a sign and leading zeros" in {
    read[Byte]("+7") shouldBe Right(7)
    read[Short]("-07") shouldBe Right(-7)
    read[Int]("+0080") shouldBe Right(80)
    read[Long]("-0") shouldBe Right(0L)
    read[BigInt]("+007") shouldBe Right(BigInt(7))
  }

  it should "be refused out of range, and written any other way" in {
    refused[Byte]("a Byte (a whole number from -128 to 127)")("128" :: "-129" :: NoWhole)
    refused[Short]("a Short (a whole number from -32768 to 32767)")("32768" :: "-32769" :: NoWhole)
    refused[Int]("an Int (a whole number from -2147483648 to 2147483647)")(
      "2147483648" :: "-2147483649" :: "9" * 100000 :: NoWhole)
    refused[Long]("a Long (a whole number from -9223372036854775808 to 9223372036854775807)")(
      "9223372036854775808" :: "-9223372036854775809" :: NoWhole)
  }

  "A BigInt" should "be limited in length" in {
    read[BigInt]("9" * 1000) shouldBe Right(BigInt(10).pow(1000) - 1)
    refused[BigInt]("a BigInt (a whole number of at most 1000 characters)")("9" * 1001 :: "9" * 1000000 :: NoWhole)
  }

  private val finiteDouble = Gen.double.flatMap(d => Gen.choose(-300, 300).map(e => d * math.pow(10, e.toDouble)))

  "A Double" should "be read as any finite one is written" in {
    forAll(finiteDouble)(d => read[Double](d.toString) shouldBe Right(d))
    read[Double]("5") shouldBe Right(5.0)
    read[Double]("+1.5E+3") shouldBe Right(1500.0)
    read[Double]("1e-3") shouldBe Right(0.001)
  }

  it should "be refused past its range, and written any other way" in
    refused[Double]("a Double (a number such as 0.5 or 1e6, in its range)")("1e400" :: "-1e400" :: NoDecimal)

  "A Float" should "be read as a Double is, in its own range" in {
    read[Float]("0.1") shouldBe Right(0.1f)
    read[Float]("-1e38") shouldBe Right(-1e38f)
    refused[Float]("a Float (a number such as 0.5 or 1e6, in its range)")("1e50" :: "-1e50" :: NoDecimal)
  }

  "A BigDecimal" should "be exactly the number written" in {
    val digits = "0.1234567890123456789012345678901234567890123456789"
    read[BigDecimal](digits).map(_.bigDecimal.toPlainString) shouldBe Right(digits)
    read[BigDecimal]("1.5e3") shouldBe Right(BigDecimal(1500))
    read[BigDecimal]("1e10000").map(_.bigDecimal.scale) shouldBe Right(-10000)
    read[BigDecimal]("1e-10000").map(_.bigDecimal.scale) shouldBe Right(10000)
  }

  it should "be limited in its length and its exponent" in
    refused[BigDecimal](
      "a BigDecimal (a number such as 0.5 or 1e6, of at most 1000 characters and an exponent from -10000 to 10000)")(
      "9" * 1001 :: "1e10001" :: "1e-10001" :: "1e-2147483648" :: "1e2147483647" :: "1e1000000000" ::
        "1e99999999999999999999" :: NoDecimal)

  "A duration" should "be a number and any name Scala gives a unit" in {
    val names =
      List(
        "d day days",
        "h hr hrs hour hours",
        "m min mins minute minutes",
        "s sec secs second seconds",
        "ms milli millis millisecond milliseconds",
        "µs micro micros microsecond microseconds",
        "ns nano nanos nanosecond nanoseconds"
      ).flatMap(_.split(' '))
    for {
      name <- names
      text <- List("3" + name, "-3 " + name)
    } withClue(text + ": ") {
      read[FiniteDuration](text) shouldBe Right(Duration(text))
      read[Duration](text) shouldBe Right(Duration(text))
    }
  }

  it should "keep the unit it is written in" in {
    read[FiniteDuration]("90 seconds").map(_.toString) shouldBe Right("90 seconds")
  }

  it should "take a fraction that is a whole number of nanoseconds, exactly" in {
    read[FiniteDuration]("1.5 minutes") shouldBe Right(90.seconds)
    read[FiniteDuration]("-0.5s") shouldBe Right(FiniteDuration(-500, TimeUnit.MILLISECONDS))
    read[FiniteDuration]("1.0ns") shouldBe Right(1.nano)
    read[FiniteDuration]("9223372036.854775807s") shouldBe Right(FiniteDuration(Long.MaxValue, TimeUnit.NANOSECONDS))
  }

  private val NoDuration =
    List(
      "",
      "5",
      "s",
      "5 fortnights",
      "5 S",
      "5\ts",
      " 5s",
      "5s ",
      "5s 3ms",
      "1e3s",
      "1d s",
      ".5s",
      "0.5ns",
      "106752d",
      "9223372036854775808ns",
      "9" * 1000 + "s",
      "Duration.Undefined"
    )

  it should "be refused without a unit, out of range, or finer than a nanosecond" in {
    refused[FiniteDuration]("a FiniteDuration (a number and a unit, such as 30s or 5 minutes)")(
      "Inf" :: "-Inf" :: NoDuration)
    refused[Duration]("a Duration (a number and a unit, such as 30s or 5 minutes, or Inf or -Inf)")(NoDuration)
  }

  it should "be infinite only as a Duration" in {
    read[Duration]("Inf") shouldBe Right(Duration.Inf)
    read[Duration]("-Inf") shouldBe Right(Duration.MinusInf)
  }

  "An error" should "show no text of a secret" in {
    Decoder.decode[Int](secret(Port, "hunter2")).left.map(_.message) shouldBe Left(
      "1 error\n  database.port is not an Int (a whole number from -2147483648 to 2147483647), at f:3:7")
  }
}
