package h8io.cfg.impl.psi

/** The JVM's part of [[Message]]: the names of characters. */
private[psi] trait MessagePlatform {

  /** The Unicode name of `c`, none for one unassigned. */
  def name(c: Char): Option[String] = Option(Character.getName(c.toInt))
}
