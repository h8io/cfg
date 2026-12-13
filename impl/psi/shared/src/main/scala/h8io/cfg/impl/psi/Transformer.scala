package h8io.cfg.impl.psi

import h8io.cfg.{Id, Location, Node}
import h8io.reflect.Type

import scala.annotation.tailrec

/** A transformer, a link of the formatter of a substitution or a call in quotes, `{\$path; t1 ~> t2(…)}`: it takes a
  * value of type `I`, given by the link before it or the node found, and gives one of type `O`, to the next link or as
  * the text the formatter gives. One is registered with a loader under a name through [[PsiBuilder.withTransformer]],
  * and a [[Decoder]] or an [[Encoder]] by its type through [[PsiBuilder.withDefaultDecoder]] and
  * [[PsiBuilder.withDefaultEncoder]], to close the ends of a chain: one that does not start from a node, or does not
  * end in a string.
  *
  * It is called in two steps. First with its arguments, literals only, laid out over the [[parameters]] as a
  * directive's are, once the framework has found every argument going to a parameter, none twice and every required one
  * given; this happens when the source is read, so that what it refuses is reported with the errors of the syntax, and
  * it is to have no effect of its own. Then the function it gave is called with the value, when the substitution is
  * resolved: a node found is a scalar, a `null`, a map or a sequence, at the position it is defined at, or at the root
  * for what a call gave. An optional substitution that finds nothing calls no function, nor does a call that gives
  * nothing.
  *
  * The name is the loader's to give, as a directive's is: a handler's messages do not name it, the report putting the
  * name it was called by in front.
  */
trait Transformer[I, O] {

  /** The type of what it takes, which the type of what the link before it gives conforms to. */
  def in: Type[I]

  /** The type of what it gives, which conforms to the type the next link takes. */
  def out: Type[O]

  /** The parameters, in the order positional arguments go to them. */
  def parameters: Seq[Parameter]

  /** The function a call transforms with, or an error, reported at the transformer's name as its failure.
    *
    * @param arguments
    *   the arguments by parameter, in the order the parameters are declared; every value a scalar string
    * @return
    *   the function from what it is given to what it gives, or an error of its own, reported at the transformer's name
    */
  def apply(arguments: Node.IMap[Id.Root]): Either[TransformerError, I => Either[TransformerError, O]]
}

object Transformer {

  /** The type of a node, what a chain starts from, for a transformer written where no macro summons a `Type`: in Java.
    */
  val NodeType: Type[Node.Some] = Type[Node.Some]

  /** The type of a string, what a chain ends in, for a transformer written where no macro summons a `Type`: in Java.
    */
  val StringType: Type[String] = Type[String]
}

/** Why a [[Transformer]] could not take its arguments or transform a value; a handler's own errors extend it. */
trait TransformerError {
  def message: String

  /** What to do about it, shown under the message; none unless the handler gives one. */
  def hint: Option[String] = None
}

/** What the built-in `join` formats is no sequence; it is defined at `found`. */
final case class JoinNotSequence(found: Location) extends TransformerError {
  def message: String = "what it joins is not a sequence; it is defined at " + found.description
}

/** An element of the sequence the built-in `join` formats, at `index`, is no scalar, `null` included; it is defined at
  * `found`.
  */
final case class JoinElementNotScalar(index: Int, found: Location) extends TransformerError {
  def message: String =
    "element " + index.toString + " of what it joins is not a scalar; it is defined at " + found.description
}

/** What the built-in default decoder of `String` decodes is no scalar: a `null`, a map or a sequence. */
case object NotScalar extends TransformerError {
  def message: String = "it is not a scalar"
}

/** What the built-in `join` and the built-in default decoder do. */
private[psi] object BuiltIn {

  /** What `join(separator)` gives for `node`, the elements of a sequence of scalars one after another with `separator`
    * between them, measured and not built yet, so that it can be counted first; nothing is held but the sequence.
    */
  def measured(separator: String, node: Node.Some): Either[TransformerError, Joining] =
    node match {
      case sequence: Node.ISeq[?] =>
        @tailrec def loop(elements: Iterator[Node.ISome[?]], i: Int, length: Long): Either[TransformerError, Joining] =
          if (!elements.hasNext) Right(Joining(sequence, separator, length))
          else
            elements.next() match {
              case scalar: Node.IScalar[?] =>
                loop(elements, i + 1, length + scalar.value.length + (if (i == 0) 0 else separator.length))
              case other => Left(JoinElementNotScalar(i, other.location))
            }
        loop(sequence.iterator, 0, 0L)
      case other => Left(JoinNotSequence(other.location))
    }

  /** A sequence of scalars to join with `separator`, its text `length` characters long once built. */
  final case class Joining(sequence: Node.Seq, separator: String, length: Long) {

    /** The text, built at once to its length: the elements one after another with the separator between them. */
    def text: String = {
      val built = new java.lang.StringBuilder(length.toInt)
      // measured first, every element a scalar
      sequence.iterator.collect { case scalar: Node.IScalar[?] => scalar.value }.zipWithIndex.foreach {
        case (value, i) =>
          if (i > 0) { val _ = built.append(separator) }
          built.append(value)
      }
      built.toString
    }
  }

  /** The default decoder of `String`: a scalar's text. */
  val decodeString: Any => Either[TransformerError, Any] = {
    case scalar: Node.IScalar[?] => Right(scalar.value)
    case _ => Left(NotScalar)
  }
}
