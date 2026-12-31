package h8io.cfg

import scala.annotation.{switch, tailrec}

/** A path addressing a position in the config tree.
  *
  * Every [[Node]] carries an `Id` that identifies where in the tree it lives. The [[path]] method renders the full
  * address as a human-readable string using dotted-key notation with bracket-indexed sequences, e.g. `server.hosts[0]`.
  *
  * Concrete implementations:
  *   - [[Id.Root]] — the top of the tree; [[path]] is the empty string
  *   - [[Id.Key]] — a named field inside a map node
  *   - [[Id.Index]] — a positional element inside a sequence node
  */
sealed trait Id {

  /** The address from the root down. It takes no stack, however many segments there are. */
  final def path: String = Id.render(this, Nil)
}

object Id {

  /** The root of the config tree. Its [[path]] is the empty string. */
  sealed trait Root extends Id

  case object Root extends Root

  /** A non-root path segment that has a [[parent]]. */
  sealed trait Branch extends Id {
    def parent: Id
  }

  /** A named field inside a map node.
    *
    * A key that is not a letter or `_` followed by letters, digits, `_` and `-` is rendered in [[path]] in backticks,
    * escaped, so the output is always unambiguous — and valid Psi, where a quoted key is written the same way.
    *
    * @param key
    *   the field name
    * @param parent
    *   the parent path
    */
  final case class Key(key: String, parent: Id) extends Branch

  /** A positional element inside a sequence node.
    *
    * @param index
    *   zero-based position
    * @param parent
    *   the parent path
    */
  final case class Index(index: Int, parent: Id) extends Branch {

    /** Returns `true` if this index is within `[0, n)`. */
    @inline def fits(n: Int): Boolean = index >= 0 && index < n
  }

  /** The path of `id`, followed by the pieces of the path `below` it. */
  @tailrec private def render(id: Id, below: List[String]): String =
    id match {
      case _: Root => below.mkString
      case Key(key, _: Root) => (quote(key) :: below).mkString
      case Key(key, parent) => render(parent, "." :: quote(key) :: below)
      case Index(index, parent) => render(parent, "[" + index.toString + "]" :: below)
    }

  /** Whether `key` is written bare, as `^[\p{L}_][\p{L}\p{N}_-]*$` matches it: a letter or `_`, then letters, numbers,
    * `_` and `-`, each a code point. Checked by hand, not by that pattern: Scala.js takes the classes of Unicode
    * properties only from ECMAScript 2018, which the program linking the library would have to choose.
    */
  private[cfg] def isSafeKey(key: String): Boolean = {
    import Character.{charCount, isLetter}
    @tailrec def rest(i: Int): Boolean =
      i >= key.length || {
        val c = key.codePointAt(i)
        (c == '_' || c == '-' || isLetter(c) || isNumber(c)) && rest(i + charCount(c))
      }
    key.nonEmpty && {
      val c = key.codePointAt(0)
      (c == '_' || isLetter(c)) && rest(charCount(c))
    }
  }

  /** Whether the code point `c` is a number, as `\p{N}` takes it: a decimal digit, a letter number or another number.
    */
  private def isNumber(c: Int): Boolean = {
    import Character.*
    (getType(c): @switch) match {
      case DECIMAL_DIGIT_NUMBER | LETTER_NUMBER | OTHER_NUMBER => true
      case _ => false
    }
  }

  @inline private def quote(key: String): String =
    if (isSafeKey(key)) key
    else ((key foldLeft new StringBuilder(key.length + 1, "`")) { (builder, char) =>
      (char: @switch) match {
        case '`' | '\\' => builder += '\\' += char
        case '\b' => builder += '\\' += 'b'
        case '\f' => builder += '\\' += 'f'
        case '\n' => builder += '\\' += 'n'
        case '\r' => builder += '\\' += 'r'
        case '\t' => builder += '\\' += 't'
        case ' ' => builder += ' '
        case _ =>
          import Character.*
          (getType(char): @switch) match {
            case FORMAT | CONTROL | LINE_SEPARATOR | PARAGRAPH_SEPARATOR | SPACE_SEPARATOR | SURROGATE =>
              builder ++= f"\\u${char.toInt}%04X"
            case _ => builder += char
          }
      }
    } += '`').result()
}
