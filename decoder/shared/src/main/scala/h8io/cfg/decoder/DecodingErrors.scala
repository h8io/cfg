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

  private[decoder] def ++(other: DecodingErrors): DecodingErrors =
    DecodingErrors(::(errors.head, errors.tail ::: other.errors))

  /** These errors and those of `other` that read otherwise. Errors are told apart by their messages: the nodes in them
    * may be large, and are made anew each time they are looked up.
    */
  private[decoder] def or(other: DecodingErrors): DecodingErrors = {
    val said = errors.map(_.message).toSet
    DecodingErrors(::(errors.head, errors.tail ::: other.errors.filterNot(error => said(error.message))))
  }
}

object DecodingErrors {

  /** The errors given, one at least: a decoder that makes an error of its own gives `Left(DecodingErrors(error))`. */
  def apply(first: DecodingError, rest: DecodingError*): DecodingErrors = DecodingErrors(::(first, rest.toList))
}
