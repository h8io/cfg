package h8io.cfg.impl.psi

/** The platform's part of a directive's context: none in JavaScript, which reads no URL. */
private[psi] trait ContextPlatform extends DirectiveContextPlatform {
  protected def current: Source

  protected def budget: ReadBudget

  /** Whether the loader reads: nothing is read here anyway. */
  protected def reads: Boolean

  protected def nested(source: Source): Fragment

  /** The name of a source read from `name`, hidden when a secret named it. */
  protected def named(name: String): String
}
