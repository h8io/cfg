package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}

import java.io.IOException
import java.net.URL

/** The JVM's part of [[DirectiveContext]]: the sources a directive reads from URLs. A loader built with
  * `disableReading` reads none: [[parse]] and [[read]] fail as [[ReadingDisabled]], and [[find]] as a target that
  * cannot be read, nothing looked for.
  */
trait DirectiveContextPlatform {

  /** The URL of the source the call stands in, none for a source given as text. */
  def url: Option[URL]

  /** Reads and parses the source at `url`, named by the URL in locations, its own directives expanded. A source that
    * cannot be read is handed back; every other error in it, and a cycle — parsing a source already being expanded —
    * goes with the fragment, which holds what was read, and is reported where the fragment is used. Once the load's
    * read limit is gone, by this read or one before it, the fragment is empty: the load reports the limit itself.
    */
  def parse(url: URL): Either[IOException, Fragment]

  /** The target `arguments` name as `#include`'s do, by [[Target.parameters]], opened by `open`: exactly one of `file`,
    * `resource` and `url`, a file relative to the source the call stands in, and `optional`. A file or a resource with
    * no extension is looked for with each of `extensions` in turn, `.yaml` for one, as written when `extensions` is
    * empty, and each candidate is opened in turn, what `open` gives for the first there its result. A candidate known
    * not to be there, a file, is not opened; one not known to be, a URL read from elsewhere, is not there when `open`
    * fails as a `FileNotFoundException`, and the next is opened. None when no candidate is there and the target is
    * optional; `#include`'s error otherwise, a candidate `open` fails on otherwise unreadable.
    */
  def find[A](arguments: Node.IMap[Id.Root], extensions: Seq[String])(
      open: URL => Either[IOException, A]): Either[DirectiveError, Option[A]]

  /** The bytes at `url`, read with `#include`'s timeouts and counted against the load's read limit; none once the limit
    * is gone, by this read or one before it, the load reporting the limit itself. A URL that is not there fails as a
    * `FileNotFoundException`.
    */
  def read(url: URL): Either[IOException, Option[Array[Byte]]]

  /** The name what is read from `url` goes by, in locations and messages: the URL, or `***` when a secret named the
    * call's target or the source the call stands in, whose name must not come out through what it reads.
    */
  def nameOf(url: URL): String
}

/** A read refused by a loader built with `disableReading`: the failure of every read through a directive's context. */
final class ReadingDisabled extends IOException("reading is turned off in this loader") {

  /** The message alone, as the error of the target that cannot be read quotes it. */
  override def toString: String = getMessage
}

/** How a target is written, for a handler that takes one as `#include` does ([[DirectiveContext.find]]). */
object Target {

  /** The parameters a target is written with, as `#include`'s: `file`, `resource`, `url` and `optional`, none required.
    */
  val parameters: Seq[Parameter] = Seq("file", "resource", "url", "optional").map(Parameter(_, required = false))
}
