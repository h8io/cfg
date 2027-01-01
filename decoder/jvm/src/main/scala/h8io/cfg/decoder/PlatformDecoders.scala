package h8io.cfg.decoder

import java.time.{
  DateTimeException,
  Duration as JDuration,
  Instant,
  LocalDate,
  LocalDateTime,
  LocalTime,
  OffsetDateTime,
  ZoneId,
  ZoneOffset
}
import scala.util.matching.Regex

/** The decoders of `java.time`, which Scala.js does not have. Dates and times are written in ISO 8601, and matched
  * before they are parsed, as numbers are: what the JVM's parsers take differs from one release to another.
  */
private[decoder] trait PlatformDecoders {
  import PlatformDecoders.*
  import ScalarDecoders.{finite, scalar, DurationText}

  /** A moment, with the offset it is written at, whichever that is: `2027-01-01T09:30:00Z`. */
  implicit val instantDecoder: Decoder[Instant] =
    scalar("an Instant (such as 2027-01-01T09:30:00Z)")(
      parse(Date + "T" + Time + Offset)(OffsetDateTime.parse(_).toInstant))

  implicit val offsetDateTimeDecoder: Decoder[OffsetDateTime] =
    scalar("an OffsetDateTime (such as 2027-01-01T09:30:00+01:00)")(
      parse(Date + "T" + Time + Offset)(OffsetDateTime.parse(_)))

  implicit val localDateTimeDecoder: Decoder[LocalDateTime] =
    scalar("a LocalDateTime (such as 2027-01-01T09:30:00)")(parse(Date + "T" + Time)(LocalDateTime.parse(_)))

  implicit val localDateDecoder: Decoder[LocalDate] =
    scalar("a LocalDate (such as 2027-01-01)")(parse(Date)(LocalDate.parse(_)))

  /** Hours and minutes, and seconds with a fraction or not, or none: `09:30`. */
  implicit val localTimeDecoder: Decoder[LocalTime] =
    scalar("a LocalTime (such as 09:30 or 09:30:00)")(parse(Time)(LocalTime.parse(_)))

  /** `UTC`, an offset, `Z` among them, or an IANA name, which has a `/`. An abbreviation, `EST` or `MSK`, names no
    * zone, being ambiguous.
    */
  implicit val zoneIdDecoder: Decoder[ZoneId] = {
    val offset = parse(Offset)(ZoneOffset.of(_): ZoneId)
    val name = parse(named(_))(ZoneId.of(_))
    scalar("a ZoneId (such as Europe/Paris, UTC or +01:00)") {
      case "UTC" => Some(ZoneOffset.UTC)
      case text => offset(text).orElse(name(text))
    }
  }

  /** As a `scala.concurrent.duration.FiniteDuration` is written, `30s`, so that a file need not know which of the two
    * the program uses; not as `PT30S`.
    */
  implicit val javaDurationDecoder: Decoder[JDuration] =
    scalar("a Duration (" + DurationText + ")")(finite(_).map(duration => JDuration.ofNanos(duration.toNanos)))
}

private object PlatformDecoders {
  def Date: String = "[0-9]{4}-[0-9]{2}-[0-9]{2}"
  def Time: String = "[0-9]{2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]{1,9})?)?"
  def Offset: String = "(Z|[+-][0-9]{2}:[0-9]{2}(:[0-9]{2})?)"

  val Segment: Regex = "[A-Za-z0-9._+-]+".r

  /** Whether `text` is shaped as an IANA name with a `/`. Its segments are matched apart: a group repeated in a regular
    * expression takes the stack each time, which a long text would overflow.
    */
  def named(text: String): Boolean = {
    val segments = text.split("/", -1)
    segments.length > 1 && segments.forall(Segment.matches(_))
  }

  /** What `read` makes of a text `pattern` matches, or nothing where there is no such date, time or zone. */
  def parse[A](pattern: String)(read: String => A): String => Option[A] = {
    val regex: Regex = pattern.r
    parse(regex.matches(_))(read)
  }

  /** As the other, of a text that `matches`. */
  def parse[A](matches: String => Boolean)(read: String => A): String => Option[A] =
    text =>
      if (matches(text))
        try Some(read(text))
        catch { case _: DateTimeException => None }
      else None
}
