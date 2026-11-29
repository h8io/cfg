package h8io.cfg.impl.psi

/** A character as `Message.char` writes it on this platform, by its code alone: JavaScript knows no names. */
object CharName {
  def apply(code: String, @annotation.unused name: String): String = code
}
