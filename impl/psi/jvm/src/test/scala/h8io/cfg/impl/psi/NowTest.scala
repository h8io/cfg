package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.time.{Clock, Instant, OffsetDateTime, ZoneId, ZoneOffset}

class NowTest extends AnyFlatSpec with Matchers {
  private val moment: Instant = Instant.parse("2026-12-18T11:05:03.123456789Z")

  private def loader(clock: Clock): PsiLoader = Psi.builder.withClock(clock).build.fold(e => fail(e.toString), identity)

  private val moscow: PsiLoader = loader(Clock.fixed(moment, ZoneId.of("Europe/Moscow")))

  private def loaded(loader: PsiLoader, text: String): Node.IMap[Id.Root] =
    loader.parse("main.psi", text).fold(errors => fail(errors.toString), identity)

  private def scalar(root: Node.IMap[Id.Root], key: String): String =
    root(key) match {
      case Node.IScalar(_, _, text, _) => text
      case other => fail(other.toString)
    }

  private def errors(loader: PsiLoader, text: String): List[PsiError] =
    loader.parse("main.psi", text).fold(_.errors, root => fail(root.toString))

  private def at(line: Int, column: Int): SourceLocation = SourceLocation("main.psi", line, column)

  /** A clock that moves a second on at every read, counting them. */
  private final class Ticking extends Clock {
    var reads: Int = 0

    def getZone: ZoneId = ZoneOffset.UTC

    override def withZone(zone: ZoneId): Clock = this

    def instant(): Instant = {
      reads += 1
      moment.plusSeconds(reads.toLong)
    }
  }

  "#now" should "give the moment in ISO 8601 with the clock zone's offset, to the millisecond, located at the call" in {
    loaded(moscow, "started: #now")("started") shouldBe Node.IScalar.Plain(
      Id.Key("started", Id.Root), None, "2026-12-18T14:05:03.123+03:00",
      DirectiveLocation(at(1, 10), "now", ClockLocation))
  }

  it should "write three digits of the second always, and the seconds of an offset that has some" in {
    val whole = loader(Clock.fixed(Instant.parse("2026-12-18T11:05:03Z"), ZoneOffset.ofHoursMinutesSeconds(1, 2, 3)))
    scalar(loaded(whole, "a: #now"), "a") shouldBe "2026-12-18T12:07:06.000+01:02:03"
  }

  it should "write the moment in the zone the call names: an IANA name, UTC, Z or an offset" in {
    val root = loaded(
      moscow,
      "a: #now(\"UTC\")\nb: #now(zone: \"Asia/Tokyo\")\nc: #now(Z)\nd: #now(\"+05:30\")\ne: #now(\"-02:00\")\n" +
        "f: #now(\"Etc/UTC\")")
    root.toList.map {
      case Node.IScalar(_, _, text, _) => text
      case other => fail(other.toString)
    } shouldBe List(
      "2026-12-18T11:05:03.123Z",
      "2026-12-18T20:05:03.123+09:00",
      "2026-12-18T11:05:03.123Z",
      "2026-12-18T16:35:03.123+05:30",
      "2026-12-18T09:05:03.123-02:00",
      "2026-12-18T11:05:03.123Z"
    )
  }

  it should "take no abbreviation, nor a zone not known or an offset out of range" in {
    val zones = List("EST", "MSK", "GMT", "UTC+3", "Mars/Olympus", "+25:00", "-x", "")
    errors(moscow, zones.zipWithIndex.map { case (z, i) => "k" + i + ": #now(\"" + z + "\")" }.mkString("\n")) shouldBe
      zones.zipWithIndex.map { case (z, i) => DirectiveFailed(at(i + 1, 5), "now", UnknownZone(z)) }
    val error = UnknownZone("MSK")
    error.message shouldBe "no zone is named 'MSK'"
    error.hint shouldBe
      Some("name a zone as Europe/Moscow, or write UTC, Z or an offset as +03:00; an abbreviation names no zone")
  }

  it should "take a zone that is a scalar" in {
    errors(moscow, "a: #now(zone: [UTC])") shouldBe
      List(DirectiveFailed(at(1, 4), "now", ArgumentNotScalar("zone", "a sequence")))
  }

  it should "give one moment a load, in every source, early and late, read once; a load later another" in {
    val clock = new Ticking
    val ticking = loader(clock)
    val dir = Files.createTempDirectory("psi")
    val other = dir.resolve("other.psi")
    Files.write(other, "o: #now".getBytes(StandardCharsets.UTF_8))
    val main = dir.resolve("main.psi")
    Files.write(
      main,
      "#include(file: other)*\n#include(file: other)*\na: #now\nb: \"at {#now}\"\nz: Z\nc: #now($z)\n"
        .getBytes(StandardCharsets.UTF_8))
    val root = ticking(main.toUri.toURL).fold(errors => fail(errors.toString), identity)
    val first = "2026-12-18T11:05:04.123Z"
    List("o", "a", "c").map(scalar(root, _)) shouldBe List(first, first, first)
    scalar(root, "b") shouldBe "at " + first
    clock.reads shouldBe 1
    scalar(loaded(ticking, "a: #now"), "a") shouldBe "2026-12-18T11:05:05.123Z"
    clock.reads shouldBe 2
  }

  it should "read the system's clock in its default zone when the builder is given none" in {
    val before = Instant.now().toEpochMilli
    val text = scalar(loaded(Psi.builder.build.toOption.get, "a: #now"), "a")
    val after = Instant.now().toEpochMilli
    text should fullyMatch regex """\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d\.\d{3}(Z|[+-]\d\d:\d\d(:\d\d)?)"""
    val parsed = OffsetDateTime.parse(text)
    parsed.toInstant.toEpochMilli should (be >= before and be <= after)
    parsed.getOffset shouldBe ZoneId.systemDefault().getRules.getOffset(parsed.toInstant)
  }

  it should "be left alone by disableReading, and turned off by disableDirective" in {
    val off = Psi.builder.withClock(Clock.fixed(moment, ZoneOffset.UTC)).disableReading.build.toOption.get
    scalar(loaded(off, "a: #now"), "a") shouldBe "2026-12-18T11:05:03.123Z"
    val disabled = Psi.builder.disableDirective("now").build.toOption.get
    errors(disabled, "a: #now") shouldBe List(DisabledDirective(at(1, 4), "now"))
  }

  it should "keep its name from being registered" in {
    val nothing: Directive = new Directive {
      def parameters: Seq[Parameter] = Nil
      def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
        Right(Fragment.None)
    }
    Psi.builder.withDirective("now", nothing).build shouldBe Left(PsiBuildErrors(::(DuplicateDirective("now"), Nil)))
  }

  "ClockLocation" should "name the clock" in {
    ClockLocation.description shouldBe "the clock"
    ClockLocation.toString shouldBe "the clock"
    DirectiveLocation(at(1, 4), "now", ClockLocation).description shouldBe "main.psi:1:4 (#now from the clock)"
  }
}
