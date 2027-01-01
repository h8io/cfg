package h8io.cfg.decoder

import h8io.cfg.CfgError

/** Every error found in reading a tree, in the order they were found. */
final case class DecodingErrors(errors: ::[DecodingError]) extends CfgError {

  /** The errors as one report: a count, then each error on a line of its own. */
  def message: String = {
    val count = errors.size.toString + (if (errors.size == 1) " error" else " errors")
    (count :: errors.map("  " + _.message)).mkString("\n")
  }

  override def toString: String = message
}
