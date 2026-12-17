package h8io.cfg.impl.psi

/** The platform's part of a directive's context: none in JavaScript, which reads no URL. */
private[psi] trait ContextPlatform extends DirectiveContextPlatform {
  protected def current: Source

  protected def budget: ReadBudget

  protected def nested(source: Source): Fragment

  /** The name of a source read from `name`, hidden when a secret named it. */
  protected def named(name: String): String
}
