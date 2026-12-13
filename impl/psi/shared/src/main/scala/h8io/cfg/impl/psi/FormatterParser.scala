package h8io.cfg.impl.psi

import h8io.cfg.impl.psi.Lexer.*
import h8io.cfg.impl.psi.CallReader.Call
import h8io.reflect.Type

import scala.annotation.tailrec

import FormatterParser.Typed

/** Reads the formatter of a substitution or a call in quotes, or of a block when `block`, from just after its `;`: a
  * chain of links, each a call, its name by the key rule, the first after whitespace if any, each next after a `~>`,
  * whitespace if any on either side of it; then the `}` that closes the substitution, or the end of a block's opening
  * line. `line` is the rest of the source's line, up to a forbidden character, and `offsets` the offset in the source
  * of each of its characters and of the end after them; a `"` or a `}` inside an argument's literal closes nothing.
  *
  * Each call is bound to its arguments as it is read, the built-in `join` or a loader's transformer, whose handler is
  * called with them; then the types of the chain are checked, where the links meet and at its ends, a default decoder
  * put before it where it does not start from a node and a default encoder after it where it does not end in a string.
  */
private[psi] final class FormatterParser(
    text: CharSequence,
    positions: IndexedSeq[Int],
    reporter: (SourceLocation => PsiError, Int) => Unit,
    locator: Int => SourceLocation,
    transformers: Transformers,
    block: Boolean = false)
    extends CallReader(text, positions, reporter, locator) {

  protected val invalidCall: SourceLocation => PsiError = InvalidFormatter.apply

  /** The formatter bound to its arguments, or none once an error has been reported; and where reading stopped in
    * `line`: at the `}` when there is a formatter, or at the end of a block's line.
    */
  def formatter(): (Option[Token.Formatting], Int) = {
    val read = Vector.newBuilder[(Call, String)]
    @tailrec def loop(): Boolean = {
      skipSpaces()
      val start = i
      name().flatMap(name =>
        if (at(i, '(')) arguments().map(Call(name, start, _)) else Some(Call(name, start, Vector.empty))) match {
        case Some(call) =>
          read += call -> line.subSequence(start, i).toString
          if (ends()) true
          else if (arrowAhead()) {
            skipSpaces()
            i += 2
            loop()
          } else {
            closed()
            false
          }
        case None => false
      }
    }
    val calls = if (loop()) read.result().toList else Nil
    val links = calls.flatMap { case (call, written) => bound(call, written) }
    val formatting = links match {
      case first :: rest if !failed => typed(::(first, rest))
      case _ => None
    }
    (formatting, i)
  }

  /** Whether the formatter ends at `i`: at the `}`, or at the end of a block's line, whitespace before it reported, the
    * formatter read all the same.
    */
  private def ends(): Boolean =
    if (!block) at(i, '}')
    else {
      val ended = (i until line.length).forall(j => isSpace(line.charAt(j)))
      if (ended && has(i)) report(WhitespaceAfterDelimiter.apply, offsets(i))
      if (ended) i = line.length
      ended
    }

  /** Whether a `~>` stands at `i`, whitespace before it if any. */
  private def arrowAhead(): Boolean = {
    var j = i
    while (has(j) && isSpace(line.charAt(j))) j += 1
    at(j, '~') && at(j + 1, '>')
  }

  /** A name by the key rule, bare or in backticks. */
  private def name(): Option[String] =
    if (at(i, '`')) backticked()
    else {
      val start = i
      identifier()
      if (i > start) Some(line.subSequence(start, i).toString) else invalid
    }

  /** What stands after a call where neither its end nor a `~>` does, reported: whitespace before the `}`, a `;`, which
    * starts a formatter and links none, or anything else.
    */
  private def closed(): Unit =
    if (block) {
      skipSpaces()
      if (at(i, ';')) error(SemicolonInChain.apply, i) else syntaxError()
    } else if (has(i) && isSpace(line.charAt(i))) error(WhitespaceInSubstitution.apply, i)
    else if (at(i, ';')) error(SemicolonInChain.apply, i)
    else syntaxError()

  /** `call`, written `written`, bound to its arguments, with its types; none once an error has been reported. */
  private def bound(call: Call, written: String): Option[Typed] = {
    val location = locate(offsets(call.at))
    if (call.name == "join") {
      val separator = bind(call, Vector(Parameter("separator", required = true))).get("separator")
      separator.map(argument =>
        Typed(Token.Join(argument.value, written, location), Transformer.NodeType, Transformer.StringType, call.at))
    } else
      transformers.named.get(call.name) match {
        case Some(transformer) =>
          val arguments = handed(call, bind(call, transformer.parameters.toVector))
          if (failed) None
          else
            transformer(arguments) match {
              case Right(function) =>
                Some(Typed(
                  Token.Handled(call.name, written, location, function.asInstanceOf[Transformers.Function]),
                  transformer.in,
                  transformer.out,
                  call.at))
              case Left(problem) =>
                error(TransformerFailed(_, call.name, problem), call.at)
                None
            }
        case None =>
          error(UnknownTransformer(_, call.name), call.at)
          None
      }
  }

  /** The chain of `links`, once their types meet and its ends are closed; none once an error has been reported. */
  private def typed(links: ::[Typed]): Option[Token.Formatting] = {
    links.iterator.zip(links.tail).foreach { case (before, next) =>
      if (!(before.out <:< next.in))
        error(ChainMismatch(_, before.link.name, before.out.toString, next.link.name, next.in.toString), next.at)
    }
    val first = links.head
    val decoder =
      if (Transformer.NodeType <:< first.in) None
      else {
        val found = transformers.decoder(first.in)
        if (found.isEmpty) error(NoDecoder(_, first.link.name, first.in.toString), first.at)
        found
      }
    val last = links.last
    val encoder =
      if (last.out <:< Transformer.StringType) None
      else {
        val found = transformers.encoder(last.out)
        if (found.isEmpty) error(NoEncoder(_, last.link.name, last.out.toString), last.at)
        found
      }
    if (failed) None
    else
      Some(Token.Formatting(
        decoder.map(Token.Coding(first.in, _)),
        ::(first.link, links.tail.map(_.link)),
        encoder.map(Token.Coding(last.out, _))
      ))
  }
}

private object FormatterParser {

  /** A link read and bound, with the types it takes and gives, and where its name stands in the line. */
  final case class Typed(link: Token.Link, in: Type[?], out: Type[?], at: Int)
}
