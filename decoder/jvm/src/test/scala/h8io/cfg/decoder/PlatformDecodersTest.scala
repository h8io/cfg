package h8io.cfg.decoder

import org.scalatest.Assertion
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.{
  Duration as JDuration,
  Instant,
  LocalDate,
  LocalDateTime,
  LocalTime,
  OffsetDateTime,
  ZoneId,
  ZoneOffset
}

class PlatformDecodersTest extends AnyFlatSpec with Matchers {
  import Tree.*

  private def read[A: Decoder](text: String): Either[DecodingErrors, A] = Decoder.decode[A](plain(Port, text))

  private def refused[A: Decoder](expected: String)(texts: String*): Assertion = {
    for (text <- texts) withClue("'" + text + "': ") {
      val node = plain(Port, text)
      Decoder.decode[A](node) shouldBe Decoder.refuse(node, expected)
    }
    succeed
  }

  "An Instant" should "be read at any offset" in {
    val moment = Instant.ofEpochSecond(1798795800L)
    read[Instant]("2027-01-01T09:30:00Z") shouldBe Right(moment)
    read[Instant]("2027-01-01T09:30Z") shouldBe Right(moment)
    read[Instant]("2027-01-01T18:30:00+09:00") shouldBe Right(moment)
    read[Instant]("2027-01-01T10:53:45.000+01:23:45") shouldBe Right(moment)
    read[Instant]("2027-01-01T09:30:00.000000001Z") shouldBe Right(moment.plusNanos(1))
    refused[Instant]("an Instant (such as 2027-01-01T09:30:00Z)")(
      "",
      "2027-01-01",
      "2027-01-01T09:30:00",
      "2027-01-01 09:30:00Z",
      "2027-01-01t09:30:00z",
      "2027-02-29T00:00:00Z",
      "2027-01-01T24:00:00Z",
      "2027-01-01T09:30:60Z",
      "2027-01-01T09:30:00+19:00",
      "1798795800",
      "2027-01-01T09:30:00+01:00[Europe/Paris]"
    )
  }

  "An OffsetDateTime" should "keep its offset" in {
    read[OffsetDateTime]("2027-01-01T09:30:00+01:00") shouldBe
      Right(OffsetDateTime.of(2027, 1, 1, 9, 30, 0, 0, ZoneOffset.ofHours(1)))
    refused[OffsetDateTime]("an OffsetDateTime (such as 2027-01-01T09:30:00+01:00)")("2027-01-01T09:30:00")
  }

  "A local date and time" should "be read in ISO 8601 alone" in {
    read[LocalDateTime]("2027-01-01T09:30:05") shouldBe Right(LocalDateTime.of(2027, 1, 1, 9, 30, 5))
    refused[LocalDateTime]("a LocalDateTime (such as 2027-01-01T09:30:00)")("2027-01-01T09:30:00Z", "2027-01-01")
    read[LocalDate]("2028-02-29") shouldBe Right(LocalDate.of(2028, 2, 29))
    refused[LocalDate]("a LocalDate (such as 2027-01-01)")(
      "2027-02-29", "2027-13-01", "2027-1-1", "01.01.2027", "+12027-01-01", "٢٠٢٧-01-01")
    read[LocalTime]("09:30") shouldBe Right(LocalTime.of(9, 30))
    read[LocalTime]("09:30:05.5") shouldBe Right(LocalTime.of(9, 30, 5, 500000000))
    refused[LocalTime]("a LocalTime (such as 09:30 or 09:30:00)")("9:30", "24:00", "09:60", "09")
  }

  "A ZoneId" should "be UTC, an offset or an IANA name" in {
    read[ZoneId]("UTC") shouldBe Right(ZoneOffset.UTC)
    read[ZoneId]("Z") shouldBe Right(ZoneOffset.UTC)
    read[ZoneId]("+05:30") shouldBe Right(ZoneOffset.ofHoursMinutes(5, 30))
    read[ZoneId]("+01:23:45") shouldBe Right(ZoneOffset.ofTotalSeconds(5025))
    read[ZoneId]("Europe/Paris") shouldBe Right(ZoneId.of("Europe/Paris"))
    read[ZoneId]("America/Argentina/Buenos_Aires") shouldBe Right(ZoneId.of("America/Argentina/Buenos_Aires"))
    refused[ZoneId]("a ZoneId (such as Europe/Paris, UTC or +01:00)")(
      "", "EST", "MSK", "GMT+1", "+1", "+19:00", "Europe/Atlantis", "europe/paris", "Europe/", "/", "/Paris",
      "Europe//Paris", "A" + "/X" * 100000, "A/" + "X" * 100000)
  }

  "A java.time.Duration" should "be written as a FiniteDuration is" in {
    read[JDuration]("1.5 minutes") shouldBe Right(JDuration.ofSeconds(90))
    refused[JDuration]("a Duration (a number and a unit, such as 30s or 5 minutes)")("PT30S", "30", "Inf")
  }
}
