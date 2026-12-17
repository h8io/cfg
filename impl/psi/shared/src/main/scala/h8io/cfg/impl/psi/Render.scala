package h8io.cfg.impl.psi

import h8io.cfg.Id
import h8io.cfg.impl.psi.Token.{Called, Calling, Formatted, Gave, KeyMode, Reference, Text, ValueMode}

/** Writes a merged tree as Psi source, which parses and merges back to the same tree, its locations aside.
  *
  * It writes indentation, as a source is usually written: a field takes a line, and a map or a sequence that holds
  * anything stands in a block below its key, indented by two spaces, a map as its fields and a sequence as `- `
  * elements; braces are left for the empty `{}` and `[]`. Tags go after the `:`, or after the `- ` of an element, with
  * the block below them. An element that is a map has its first field on the line of its `- `, and a sequence its first
  * element, `- - x`. Keys and tags are written as `Id.path` writes keys, bare when they can be and in backticks
  * otherwise. A scalar is written bare when the lexer reads it back as the same scalar, in double quotes otherwise; a
  * concatenation always in double quotes.
  *
  * A merged tree holds what is still unresolved, which only a test or a debugger shows. An injection is written with
  * its `*`, among elements after a `- ` and after a key on the key's line. What a call injected after a key gave has no
  * source that reads back as it.
  */
private[psi] object Render {

  /** The fields of `map`, one per line, as the top level of a source. */
  def document(map: Tree.Map): String = {
    val out = new StringBuilder
    fields(out, map, 0)
    out.result()
  }

  /** `value` as it stands alone: a map as its fields and a sequence as its elements, at the top level, a block below
    * its tag when it has one; anything else as written after a `:`.
    */
  def value(value: Tree.Value): String = {
    val out = new StringBuilder
    if (value.tag.isEmpty) contents(out, value, 0) else after(out, value, 0)
    out.result().stripPrefix(" ").stripSuffix("\n")
  }

  private def indent(out: StringBuilder, level: Int): Unit = {
    out ++= "  " * level
    ()
  }

  /** The fields of `map` at `level`, the first one's indent left out when it goes on the line of a `- `. */
  private def fields(out: StringBuilder, map: Tree.Map, level: Int, onDash: Boolean = false): Unit =
    map.keys.flatMap(key => layers(map.entries(key)).map(key -> _)).zipWithIndex.foreach { case ((key, value), i) =>
      if (i > 0 || !onDash) indent(out, level)
      val _ = out ++= name(key) += ':'
      after(out, value, level)
    }

  /** What a field writes once each, a layer at a time: its key written again for each layer merges them back. */
  private def layers(value: Tree.Value): Vector[Tree.Value] =
    value match {
      case Tree.Layers(layers) => layers.flatMap(this.layers)
      case Tree.Kept(value) => Vector(value)
      case _ => Vector(value)
    }

  /** A value after a `:` or a `- ` that stands at `level`, its tag first, and the line ended. */
  private def after(out: StringBuilder, value: Tree.Value, level: Int): Unit = {
    tag(out, value)
    if (block(value)) {
      val _ = out += '\n'
      contents(out, value, level + 1)
    } else {
      val _ = out += ' '
      oneLine(out, value)
      val _ = out += '\n'
    }
  }

  /** A map or a sequence with something in it, which stands in a block below its key. */
  private def block(value: Tree.Value): Boolean =
    value match {
      case map: Tree.Map => map.keys.nonEmpty
      case sequence: Tree.Sequence => sequence.elements.nonEmpty
      case _ => false
    }

  /** The lines of a block at `level`: the fields of a map, the elements of a sequence, or a value alone; the first
    * line's indent left out when it goes on the line of a `- `.
    */
  private def contents(out: StringBuilder, value: Tree.Value, level: Int, onDash: Boolean = false): Unit =
    value match {
      case map: Tree.Map if map.keys.nonEmpty => fields(out, map, level, onDash)
      case sequence: Tree.Sequence if sequence.elements.nonEmpty =>
        sequence.elements.zipWithIndex.foreach { case (element, i) =>
          if (i > 0 || !onDash) indent(out, level)
          val _ = out += '-'
          dashed(out, element, level)
        }
      // only a value alone without a tag, as `value` writes one
      case _ =>
        oneLine(out, value)
        val _ = out += '\n'
    }

  /** An element after its `- `, which stands at `level`: an untagged map or sequence starts on the line of the `- `,
    * the rest of it aligned under that start; anything else as after a `:`.
    */
  private def dashed(out: StringBuilder, element: Tree.Value, level: Int): Unit =
    element match {
      case _ if element.tag.isEmpty && block(element) =>
        val _ = out += ' '
        contents(out, element, level + 1, onDash = true)
      // a scalar that would read as a field after a `- ` is quoted
      case Tree.Scalar(text, _, _, false) if bare(text) && field(text) =>
        tag(out, element)
        val _ = out += ' '
        quoted(out, Vector(Text(text)))
        val _ = out += '\n'
      case _ => after(out, element, level)
    }

  /** Whether `text` alone reads as the start of a field, as `x:` or `x{` does: only text with a `:` or a `{` can. */
  private def field(text: String): Boolean = (text.indexOf(':') >= 0 || text.indexOf('{') >= 0) && {
    val lexer = new Lexer(Source("", text), Transformers.builtIn, PsiLoader.DefaultDepthLimit)
    lexer.next(KeyMode).kind.isInstanceOf[Token.Name] && lexer.fieldAhead()
  }

  /** The tag of `value`, after a space, as it goes after a `:` or a `- `. */
  private def tag(out: StringBuilder, value: Tree.Value): Unit =
    value.tag.foreach(tag => out ++= " @" ++= name(tag.name))

  /** A value on one line: a scalar, `null`, a substitution, or an empty map or sequence. */
  private def oneLine(out: StringBuilder, value: Tree.Value): Unit = {
    value match {
      // its text never written out
      case Tree.Scalar(_, _, _, true) => out ++= "!\"***\""
      case Tree.Scalar(text, _, _, false) => if (bare(text)) out ++= text else quoted(out, Vector(Text(text)))
      case Tree.Null(_, _) => out ++= "null"
      case _: Tree.Map => out ++= "{}"
      case _: Tree.Sequence => out ++= "[]"
      case Tree.Substitution(path, optional, _, _) => reference(out, path, optional)
      case Tree.Injection(path, optional, _, secret) =>
        if (secret) out += '!'
        reference(out, path, optional, marked = true)
      case Tree.Secret(marked) =>
        out += '!'
        oneLine(out, marked)
      case Tree.Contents(AST.Injected.Referring(r), _, _) => reference(out, r.path, r.optional, marked = true)
      // what a call gives, or will give, has no source to write it as
      case called @ (_: Tree.Contents | _: Tree.Called | _: Tree.CalledElements) =>
        throw new IllegalStateException("A call's node at " + called.location.description + " with no source")
      case layers @ (_: Tree.Layers | _: Tree.Kept) =>
        throw new IllegalStateException("Layers at " + layers.location.description + " with no key to write again")
      case Tree.Concatenation(parts, _, _, secret) =>
        if (secret) out += '!'
        quoted(out, parts)
      // a block's formatter runs as the tree is resolved, and only a resolved tree is shown
      case formatted: Tree.FormattedBlock =>
        throw new IllegalStateException("An unresolved block's formatter at " + formatted.location.description)
    }
    ()
  }

  /** A key or a tag, as `Id.path` writes a key. */
  private def name(name: String): String = Id.Key(name, Id.Root).path

  /** A substitution outside quotes, `\$path`, marked with a `*` when it injects. */
  private def reference(out: StringBuilder, path: Path, optional: Boolean, marked: Boolean = false): Unit = {
    val _ = out ++= (if (optional) "$?" else "$") ++= path.written ++= (if (marked) "*" else "")
  }

  /** Whether `text` reads back alone, unquoted, as itself: the lexer's own answer, `null` being no string. Half a
    * surrogate pair the lexer takes, but no encoding writes it, so only an escape in quotes keeps it.
    */
  private def bare(text: String): Boolean =
    text != "null" && !text.indices.exists(unpaired(text, _)) && {
      val lexer = new Lexer(Source("", text), Transformers.builtIn, PsiLoader.DefaultDepthLimit)
      lexer.next(ValueMode).kind == Token.Scalar(Vector(Text(text)), quoted = false) &&
      lexer.next(ValueMode).kind == Token.End && lexer.errorCount == 0
    }

  /** Text and substitutions in double quotes, `{\$path}`, a formatter's call as written, the text escaped: what may not
    * stand raw in quotes, and a literal `{$` or `{#`. What a call gave is text: the call is not written again.
    */
  private def quoted(out: StringBuilder, parts: Vector[Token.Part]): Unit = {
    out += '"'
    parts.foreach {
      case Text(text) => escape(out, text)
      case Called(text, _, _) => escape(out, text)
      case Reference(path, optional, _) =>
        val _ = out ++= (if (optional) "{$?" else "{$") ++= path.written += '}'
      case Formatted(Reference(path, optional, _), formatting) =>
        val _ = out ++= (if (optional) "{$?" else "{$") ++= path.written ++= formatting.written += '}'
      case Calling(call, _) =>
        throw new IllegalStateException(
          Message.directive(call.name) + " at " + call.location.description + " was never expanded")
      case Gave(call, _, _) =>
        throw new IllegalStateException(
          Message.directive(call.name) + " at " + call.location.description + " was never formatted")
    }
    out += '"'
    ()
  }

  private def escape(out: StringBuilder, text: String): Unit =
    text.indices.foreach { i =>
      val c = text.charAt(i)
      c match {
        case '"' => out ++= "\\\""
        case '\\' => out ++= "\\\\"
        case '{' if i + 1 < text.length && (text.charAt(i + 1) == '$' || text.charAt(i + 1) == '#') => out ++= "\\{"
        case '\b' => out ++= "\\b"
        case '\f' => out ++= "\\f"
        case '\n' => out ++= "\\n"
        case '\r' => out ++= "\\r"
        case '\t' => out ++= "\\t"
        case _ if forbidden(text, i) => out ++= "\\u%04X".format(c.toInt)
        case _ => out += c
      }
    }

  /** A character that may not stand raw even in quotes, or half a surrogate pair with no other half.
    */
  private def forbidden(text: String, i: Int): Boolean = {
    val c = text.charAt(i)
    Lexer.isControl(c) || Lexer.isInvisible(c) || c == '\u0085' || c == '\u2028' || c == '\u2029' ||
    unpaired(text, i)
  }

  /** Half a surrogate pair at `i` of `text` with no other half. */
  private def unpaired(text: String, i: Int): Boolean = {
    val c = text.charAt(i)
    Character.isHighSurrogate(c) && !(i + 1 < text.length && Character.isLowSurrogate(text.charAt(i + 1))) ||
    Character.isLowSurrogate(c) && !(i > 0 && Character.isHighSurrogate(text.charAt(i - 1)))
  }
}
