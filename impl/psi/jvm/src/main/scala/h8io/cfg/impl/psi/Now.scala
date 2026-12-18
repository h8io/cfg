package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

import java.time.format.DateTimeFormatter
import java.time.{Clock, DateTimeException, Instant, ZoneId, ZoneOffset}

/** The built-in `#now`: the moment `clock` gives and its zone, read once, here, so that every call of a load gives one
  * moment, written alike; written in ISO 8601, to the millisecond, with its offset, in the zone the call names or the
  * clock's.
  */
private[psi] final class Now(clock: Clock) extends Directive {
  private val moment: Instant = clock.instant()
  private val local: ZoneId = clock.getZone

  def parameters: Seq[Parameter] = Now.Parameters

  def apply(arguments: Node.IMap[Id.Root], context: DirectiveContext): Either[DirectiveError, Fragment] =
    Directive.text(arguments, "zone").flatMap {
      case Some(zone) => Now.zone(zone)
      case None => Right(local)
    }.map { zone =>
      Fragment(Node.IScalar.Plain(Id.Root, None, Now.Format.format(moment.atZone(zone)), ClockLocation))
    }
}

private[psi] object Now {
  def name: String = "now"

  val Parameters: Seq[Parameter] = Seq(Parameter("zone", required = false))

  /** Three digits of the second always, and the offset as ISO 8601 writes it, `Z` for none, its seconds when it has
    * some; no zone name.
    */
  val Format: DateTimeFormatter = DateTimeFormatter.ofPattern("uuuu-MM-dd'T'HH:mm:ss.SSSXXXXX")

  /** The zone `name` names: `UTC`, an offset, `Z` among them, or an IANA name, which has a `/`; an abbreviation, which
    * has none, is ambiguous, and names none even when the JVM knows it, as `EST`.
    */
  def zone(name: String): Either[UnknownZone, ZoneId] =
    try
      if (name == "UTC") Right(ZoneOffset.UTC)
      else if (name.startsWith("+") || name.startsWith("-") || name == "Z") Right(ZoneOffset.of(name))
      else if (name.contains('/')) Right(ZoneId.of(name))
      else Left(UnknownZone(name))
    catch { case _: DateTimeException => Left(UnknownZone(name)) }
}
