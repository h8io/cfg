package h8io.cfg.impl.psi

/** The platform's part of [[Source]]: none in JavaScript, which reads no URL. */
private[psi] trait SourcePlatform

private[psi] object SourcePlatform {

  /** Where a source is read from: nowhere. */
  type Url = Nothing
}
