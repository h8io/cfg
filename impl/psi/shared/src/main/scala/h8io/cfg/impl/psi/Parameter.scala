package h8io.cfg.impl.psi

/** A parameter of a [[Directive]], a [[Marker]] or a [[Transformer]]: an argument for a required one must be given. */
final case class Parameter(name: String, required: Boolean)
