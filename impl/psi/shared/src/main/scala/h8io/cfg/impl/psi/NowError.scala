package h8io.cfg.impl.psi

/** Why `#now` failed, carried by the [[DirectiveFailed]] at the call. */
sealed trait NowError extends DirectiveError

/** A `zone` that is none `#now` takes: not an IANA name such as `Europe/Moscow`, `UTC`, `Z` or an offset such as
  * `+03:00`. An abbreviation, `MSK` or `EST`, is none, being ambiguous.
  */
final case class UnknownZone(zone: String) extends NowError {
  def message: String = "no zone is named " + Message.quote(zone)

  override def hint: Option[String] =
    Some("name a zone as Europe/Moscow, or write UTC, Z or an offset as +03:00; an abbreviation names no zone")
}
