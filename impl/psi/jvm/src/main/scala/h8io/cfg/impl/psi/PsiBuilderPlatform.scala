package h8io.cfg.impl.psi

import java.time.Clock

/** The JVM's part of [[PsiBuilder]]: the clock `#now` reads. */
trait PsiBuilderPlatform {
  private[psi] def settings: Settings

  private[psi] def update(settings: Settings): PsiBuilder

  /** The clock `#now` reads, once a load, rather than the system's in its default zone; its zone is the one `#now`
    * writes the moment in when the call names none. A test fixes the moment through it, as a run repeating an earlier
    * one does.
    */
  def withClock(clock: Clock): PsiBuilder =
    update(settings.copy(platform = settings.platform.copy(clock = Some(clock))))
}
