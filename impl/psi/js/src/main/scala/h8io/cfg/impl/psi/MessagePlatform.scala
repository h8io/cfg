package h8io.cfg.impl.psi

/** The platform's part of [[Message]]: in JavaScript, which has no table of them, no names of characters. */
private[psi] trait MessagePlatform {

  /** The Unicode name of `c`: none known. */
  def name(c: Char): Option[String] = None
}
