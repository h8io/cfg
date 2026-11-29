package h8io.cfg.impl.psi

/** A character as `Message.char` writes it on this platform, by its code and its name. */
object CharName {
  def apply(code: String, name: String): String = s"$code $name"
}
