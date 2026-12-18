package h8io.cfg.impl.psi

import java.time.Clock

/** The JVM's part of [[Settings]].
  *
  * @param clock
  *   the clock `#now` reads, the system's in its default zone, at every load, when none
  */
private[psi] final case class PlatformSettings(clock: Option[Clock] = None)
