package h8io.cfg.impl.psi

import java.nio.charset.{CodingErrorAction, StandardCharsets}
import java.nio.{ByteBuffer, CharBuffer}
import java.util.Arrays

/** The text of one source, with a byte order mark at its start already skipped, and the means to turn an offset into
  * its text into a location.
  *
  * @param name
  *   the source as it was named
  * @param url
  *   where it was read from, none for a source given as text
  * @param key
  *   what tells it from another source when directives parse sources: a URL's normalized URI, a file's real path, or
  *   the name of a source given as text
  */
private[psi] final class Source private[psi] (
    val name: String,
    val text: String,
    val url: Option[SourcePlatform.URL],
    val key: String) {

  /** Whether its name is hidden, as a source read where a secret named it is: the sources it reads are as well. */
  def hidden: Boolean = name == Message.Hidden

  /** This source named [[Message.Hidden]]. */
  def hiding: Source = new Source(Message.Hidden, text, url, key)

  /** The offset at which each line starts. A line ends at LF; the CR of a CRLF is not part of it, a lone CR does not
    * end it.
    */
  private val lineStarts: Array[Int] =
    (0 +: text.indices.iterator.filter(text.charAt(_) == '\n').map(_ + 1).toVector).toArray

  /** The offset of each surrogate pair, at its high half: what makes a column differ from a count of chars. Counting
    * the code points of a line for every token instead takes time quadratic in its length, once the text holds any
    * character beyond Latin-1.
    */
  private val pairs: Array[Int] =
    text.indices.iterator
      .filter(i =>
        Character.isHighSurrogate(text.charAt(i)) && i + 1 < text.length &&
          Character.isLowSurrogate(text.charAt(i + 1)))
      .toArray

  /** The location of `offset`: a 1-based line and a 1-based column counted in code points. */
  def location(offset: Int): SourceLocation = {
    val found = Arrays.binarySearch(lineStarts, offset)
    val line = if (found >= 0) found else -found - 2
    val start = lineStarts(line)
    // a pair is one code point when both its halves stand before `offset`, two chars otherwise; a line starts after an
    // LF, so no pair stands across its start
    SourceLocation(name, line + 1, offset - start - (pairsBefore(offset - 1) - pairsBefore(start)) + 1)
  }

  /** How many surrogate pairs start before `offset`. */
  private def pairsBefore(offset: Int): Int = {
    val found = Arrays.binarySearch(pairs, offset)
    if (found >= 0) found else -found - 1
  }
}

private[psi] object Source extends SourcePlatform {
  private def ByteOrderMark: Char = '\uFEFF'

  def apply(name: String, text: String): Source =
    new Source(name, if (text.nonEmpty && text.charAt(0) == ByteOrderMark) text.substring(1) else text, None, name)

  /** Decodes `bytes` as UTF-8, pointing at the first byte that is not. */
  def decode(name: String, bytes: Array[Byte]): Either[PsiError, Source] = {
    val decoder = StandardCharsets.UTF_8
      .newDecoder()
      .onMalformedInput(CodingErrorAction.REPORT)
      .onUnmappableCharacter(CodingErrorAction.REPORT)
    // UTF-8 never decodes to more chars than it has bytes
    val decoded = CharBuffer.allocate(bytes.length)
    val result = decoder.decode(ByteBuffer.wrap(bytes), decoded, true)
    val source = Source(name, decoded.flip().toString)
    if (result.isError) Left(InvalidEncoding(source.location(source.text.length))) else Right(source)
  }
}
