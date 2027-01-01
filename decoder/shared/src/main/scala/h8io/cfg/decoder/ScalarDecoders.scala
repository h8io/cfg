package h8io.cfg.decoder

import h8io.cfg.Node

import java.math.BigDecimal as JBigDecimal
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.{Duration, FiniteDuration}
import scala.util.matching.Regex

/** The decoders of single values. What a text has to be is decided here, by [[ScalarDecoders.Whole]] and the patterns
  * beside it, and not by the parsers of the platform, which take more: `1d` and `" 1 "` as a `Double`, and the digits
  * of any script as an `Int`.
  */
private[decoder] trait ScalarDecoders {
  import ScalarDecoders.*

  /** The text of any scalar, as written. */
  implicit val stringDecoder: Decoder[String] = scalar("a String")(Some(_))

  /** `true` or `false`, and no other word. */
  implicit val booleanDecoder: Decoder[Boolean] =
    scalar("a Boolean (true or false)") {
      case "true" => Some(true)
      case "false" => Some(false)
      case _ => None
    }

  /** An optional sign and the digits 0 to 9, in range; so are the other whole numbers. */
  implicit val byteDecoder: Decoder[Byte] =
    whole("a Byte", Byte.MinValue.toString, Byte.MaxValue.toString)(_.toByteOption)

  implicit val shortDecoder: Decoder[Short] =
    whole("a Short", Short.MinValue.toString, Short.MaxValue.toString)(_.toShortOption)

  implicit val intDecoder: Decoder[Int] =
    whole("an Int", Int.MinValue.toString, Int.MaxValue.toString)(_.toIntOption)

  implicit val longDecoder: Decoder[Long] =
    whole("a Long", Long.MinValue.toString, Long.MaxValue.toString)(_.toLongOption)

  /** A whole number of at most 1000 characters, the time to read one growing faster than its length. */
  implicit val bigIntDecoder: Decoder[BigInt] =
    scalar("a BigInt (a whole number of at most " + MaxLength.toString + " characters)") { text =>
      if (text.length <= MaxLength && Whole.matches(text)) Some(BigInt(text)) else None
    }

  /** An optional sign, digits, a fraction and an exponent, the last two optional. One too large for a `Float` is an
    * error, not an infinity.
    */
  implicit val floatDecoder: Decoder[Float] =
    scalar("a Float (a number such as 0.5 or 1e6, in its range)") { text =>
      if (Decimal.matches(text)) Some(text.toFloat).filterNot(_.isInfinite) else None
    }

  /** As a `Float` is written; one too large for a `Double` is an error. */
  implicit val doubleDecoder: Decoder[Double] =
    scalar("a Double (a number such as 0.5 or 1e6, in its range)") { text =>
      if (Decimal.matches(text)) Some(text.toDouble).filterNot(_.isInfinite) else None
    }

  /** As a `Double` is written, and exactly that number; of at most 1000 characters and an exponent from -10000 to
    * 10000, so that making a whole number of it cannot fill the memory.
    */
  implicit val bigDecimalDecoder: Decoder[BigDecimal] =
    scalar(
      "a BigDecimal (a number such as 0.5 or 1e6, of at most " + MaxLength.toString +
        " characters and an exponent from -" + MaxExponent.toString + " to " + MaxExponent.toString + ")") { text =>
      if (text.length > MaxLength) None
      else
        text match {
          case Decimal(_, exponent)
              if Option(exponent).forall(_.toIntOption.exists(e => -MaxExponent <= e && e <= MaxExponent)) =>
            Some(BigDecimal.exact(text))
          case _ => None
        }
    }

  /** A number, with a fraction or not, and a unit as Scala names it: `30s`, `1.5 hours`, `5 minutes`. It has to be a
    * whole number of nanoseconds, and no more of them than a `FiniteDuration` holds, some 292 years.
    */
  implicit val finiteDurationDecoder: Decoder[FiniteDuration] =
    scalar("a FiniteDuration (" + DurationText + ")")(finite)

  /** As a `FiniteDuration`, or `Inf` or `-Inf`. */
  implicit val durationDecoder: Decoder[Duration] =
    scalar("a Duration (" + DurationText + ", or Inf or -Inf)") {
      case "Inf" => Some(Duration.Inf)
      case "-Inf" => Some(Duration.MinusInf)
      case text => finite(text)
    }
}

private object ScalarDecoders {
  val Whole: Regex = "[+-]?[0-9]+".r

  /** A number, its fraction and its exponent being the groups. */
  val Decimal: Regex = "[+-]?[0-9]+(\\.[0-9]+)?(?:[eE]([+-]?[0-9]+))?".r

  /** The whole part, the fraction and the unit. */
  val Timed: Regex = "([+-]?[0-9]+)(\\.[0-9]+)? *([a-zµ]+)".r

  def MaxLength: Int = 1000
  def MaxExponent: Int = 10000
  def DurationText: String = "a number and a unit, such as 30s or 5 minutes"

  /** The names `scala.concurrent.duration.Duration` gives the units. */
  val Units: Map[String, TimeUnit] =
    List(
      TimeUnit.DAYS -> List("d", "day", "days"),
      TimeUnit.HOURS -> List("h", "hr", "hrs", "hour", "hours"),
      TimeUnit.MINUTES -> List("m", "min", "mins", "minute", "minutes"),
      TimeUnit.SECONDS -> List("s", "sec", "secs", "second", "seconds"),
      TimeUnit.MILLISECONDS -> List("ms", "milli", "millis", "millisecond", "milliseconds"),
      TimeUnit.MICROSECONDS -> List("µs", "micro", "micros", "microsecond", "microseconds"),
      TimeUnit.NANOSECONDS -> List("ns", "nano", "nanos", "nanosecond", "nanoseconds")
    ).flatMap { case (unit, names) => names.map(_ -> unit) }.toMap

  val MaxNanos: JBigDecimal = JBigDecimal.valueOf(Long.MaxValue)

  def scalar[A](expected: String)(parse: String => Option[A]): Decoder[A] = {
    case node: Node.IScalar[?] =>
      parse(node.value) match {
        case Some(value) => Right(value)
        case None => Decoder.refuse(node, expected)
      }
    case other => Decoder.refuse(other, expected)
  }

  def whole[A](name: String, min: String, max: String)(parse: String => Option[A]): Decoder[A] =
    scalar(name + " (a whole number from " + min + " to " + max + ")") { text =>
      if (Whole.matches(text)) parse(text) else None
    }

  def finite(text: String): Option[FiniteDuration] =
    if (text.length > MaxLength) None
    else
      text match {
        case Timed(whole, fraction, name) => Units.get(name).flatMap(finite(whole, Option(fraction), _))
        case _ => None
      }

  private def finite(whole: String, fraction: Option[String], unit: TimeUnit): Option[FiniteDuration] = {
    val nanos = new JBigDecimal(whole + fraction.getOrElse("")).multiply(JBigDecimal.valueOf(unit.toNanos(1)))
    if (nanos.stripTrailingZeros.scale > 0 || nanos.abs.compareTo(MaxNanos) > 0) None
    else if (fraction.isEmpty) Some(FiniteDuration(whole.toLong, unit)) // in the unit written, as it prints
    else Some(Duration.fromNanos(nanos.longValue))
  }
}
