package h8io.cfg

/** A tag written on a value, by name, without the syntax that marks it: `@duration` in Psi and `!duration` in YAML both
  * give the name `duration`.
  *
  * It is what the level above reads, and it is often written apart from its value — on the line above it, in an earlier
  * definition of a map merged with a later one, or in another place a value was taken from — so it carries a location
  * of its own, where the tag was written.
  *
  * @param name
  *   the tag's name
  * @param location
  *   where the tag was written
  */
final case class Tag(name: String, location: Location)
