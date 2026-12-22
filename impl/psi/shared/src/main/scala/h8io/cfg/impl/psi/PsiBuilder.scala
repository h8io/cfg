package h8io.cfg.impl.psi

import h8io.cfg.{Id, Node}
import h8io.reflect.Type

import scala.concurrent.duration.FiniteDuration
import scala.collection.mutable

/** Builds a [[PsiLoader]]: every method gives a new builder. */
final class PsiBuilder private (private[psi] val settings: Settings) extends PsiBuilderPlatform {
  private[psi] def update(settings: Settings): PsiBuilder = new PsiBuilder(settings)

  /** Adds `directive`, called by `#name`, to those registered, the built-in `#include`, `#text`, `#base64`, `#prop`,
    * `#env` and `#now` among them.
    */
  def withDirective(name: String, directive: Directive): PsiBuilder =
    new PsiBuilder(settings.copy(directives = settings.directives :+ (name -> directive)))

  /** Turns the directive `name` off for good, whether a handler for it is registered or not: a call of it is a
    * [[DisabledDirective]].
    */
  def disableDirective(name: String): PsiBuilder = new PsiBuilder(settings.copy(disabled = settings.disabled :+ name))

  /** Turns reading off for good, for a loader of input it does not trust: `#include`, `#text` and `#base64` are
    * disabled, a call of any a [[DisabledDirective]], and the context of every directive refuses to look for a target
    * or to read a URL, so that no handler reads either through it. What the loader is given itself, the URLs of `apply`
    * and the class path's of `standard` and `withReferences`, is read as before.
    */
  def disableReading: PsiBuilder = new PsiBuilder(settings.copy(reading = false))

  /** Adds `transformer`, called by `name` in a formatter, `{\$path; name(…)}` or `"""; name(…)` on a block, to those
    * registered, the built-in `join` among them.
    */
  def withTransformer(name: String, transformer: Transformer[?, ?]): PsiBuilder =
    new PsiBuilder(settings.copy(transformers = settings.transformers :+ (name -> transformer)))

  /** Adds `decoder` as the default decoder of the type it gives, put before a formatter whose first link takes that
    * type exactly; one a type, the built-in decoder of `String` among them, and taking no arguments.
    */
  def withDefaultDecoder(decoder: Decoder[?]): PsiBuilder =
    new PsiBuilder(settings.copy(decoders = settings.decoders :+ decoder))

  /** Adds `encoder` as the default encoder of the type it takes, put after a formatter whose last link gives that type
    * exactly; one a type, and taking no arguments.
    */
  def withDefaultEncoder(encoder: Encoder[?]): PsiBuilder =
    new PsiBuilder(settings.copy(encoders = settings.encoders :+ encoder))

  /** The system properties `#prop` reads, rather than `sys.props` read at every load. */
  def withSystemProperties(properties: Map[String, String]): PsiBuilder =
    new PsiBuilder(settings.copy(properties = Some(properties)))

  /** The environment variables `#env` reads, rather than `sys.env`. */
  def withEnvironment(environment: Map[String, String]): PsiBuilder =
    new PsiBuilder(settings.copy(environment = Some(environment)))

  /** Limits the depth of the tree loaded, and of the resolution of its substitutions, to `limit`, at least 1, rather
    * than to 128. The default holds on a thread with the JVM's default stack; lower it for a thread with a smaller one.
    */
  def withDepthLimit(limit: Int): PsiBuilder = new PsiBuilder(settings.copy(depthLimit = limit))

  /** Limits what a load adds to the tree of its sources, rather than to 1 000 000 nodes and 10 000 000 characters :
    * `nodes`, those the fragments directives build bring, every use counted, and those grafts copy, and `characters`,
    * those of the scalars built by concatenations, each at least 0. The sources' own nodes and text are not counted.
    * Some 350 000 nodes fill a heap of 64 MB.
    */
  def withSizeLimit(nodes: Int, characters: Int): PsiBuilder =
    new PsiBuilder(settings.copy(nodeLimit = nodes, characterLimit = characters))

  /** Limits reading the sources of a load, rather than to 10 000 000 bytes and 60 seconds: `bytes` in all, every read
    * counted, a source read twice twice, each at least 0; and `time` from the start of the load, not negative, which
    * cuts an HTTP connection when it is gone, and which a wait of any other connection already begun may outrun by the
    * read timeout at most. A source given as text is not counted.
    */
  def withReadLimit(bytes: Int, time: FiniteDuration): PsiBuilder =
    new PsiBuilder(settings.copy(readBytes = bytes, readTime = time))

  /** The loader, or every error of its configuration: the directives' first, then the transformers', the default
    * decoders' and encoders', and the limits'. Each default is called with no arguments here, once.
    */
  def build: Either[PsiBuildErrors, PsiLoader] = {
    val errors = Vector.newBuilder[PsiBuildError]
    def report(error: PsiBuildError): Unit = {
      errors += error
      ()
    }
    def parameters(parameters: Seq[Parameter], duplicate: String => PsiBuildError): Unit = {
      val names = mutable.Set.empty[String]
      parameters.foreach(parameter => if (!names.add(parameter.name)) report(duplicate(parameter.name)))
    }
    import settings.*
    val directiveNames = mutable.Set(PsiLoader.BuiltInDirectives*)
    directives.foreach { case (name, directive) =>
      if (!directiveNames.add(name)) report(DuplicateDirective(name))
      if (disabled.contains(name)) report(DisabledDirectiveRegistered(name))
      parameters(directive.parameters, DuplicateParameter(name, _))
    }
    val transformerNames = mutable.Set(PsiLoader.BuiltInTransformers*)
    transformers.foreach { case (name, transformer) =>
      if (!transformerNames.add(name)) report(DuplicateTransformer(name))
      parameters(transformer.parameters, DuplicateTransformerParameter(name, _))
    }
    val decoded = PsiBuilder.defaults(
      Transformers.BuiltInDecoders,
      decoders.map(decoder => decoder.out -> decoder),
      DuplicateDecoder(_),
      DecoderWithParameters(_),
      DecoderRefused(_, _),
      report)
    val encoded = PsiBuilder.defaults(
      Map.empty,
      encoders.map(encoder => encoder.in -> encoder),
      DuplicateEncoder(_),
      EncoderWithParameters(_),
      EncoderRefused(_, _),
      report)
    if (depthLimit < 1) report(InvalidDepthLimit(depthLimit))
    if (nodeLimit < 0 || characterLimit < 0) report(InvalidSizeLimit(nodeLimit, characterLimit))
    if (readBytes < 0 || readTime.length < 0) report(InvalidReadLimit(readBytes, readTime))
    errors.result().toList match {
      case Nil => Right(new PsiLoader(settings, new Transformers(transformers.toMap, decoded, encoded)))
      case first :: rest => Left(PsiBuildErrors(::(first, rest)))
    }
  }
}

private[psi] object PsiBuilder {

  /** The defaults `registered`, each by its type, after the built-in ones, `builtIn`, each called with no arguments; a
    * second one of a type, one declaring a parameter, and one refusing to be called reported.
    */
  private def defaults(
      builtIn: Map[Type[?], Transformers.Function],
      registered: Vector[(Type[?], Transformer[?, ?])],
      duplicate: String => PsiBuildError,
      withParameters: String => PsiBuildError,
      refused: (String, TransformerError) => PsiBuildError,
      report: PsiBuildError => Unit): Map[Type[?], Transformers.Function] =
    registered.foldLeft(builtIn) { case (taken, (tpe, transformer)) =>
      if (taken.contains(tpe)) {
        report(duplicate(tpe.toString))
        taken
      } else if (transformer.parameters.nonEmpty) {
        report(withParameters(tpe.toString))
        taken
      } else
        transformer(NoArguments) match {
          case Right(function) => taken.updated(tpe, function.asInstanceOf[Transformers.Function])
          case Left(error) =>
            report(refused(tpe.toString, error))
            taken
        }
    }

  /** The arguments of a call with none. */
  private val NoArguments: Node.IMap[Id.Root] = MapImpl(Id.Root, Tree.Map.empty(None, NoSourceLocation))

  private[psi] val empty: PsiBuilder = new PsiBuilder(Settings())
}

/** An error in the configuration of a [[PsiBuilder]].
  *
  * What stays compatible from 1.0 on is this trait: every error has a `message`, its text for people and free to
  * change. Which errors there are, and the fields of each, may change in any release.
  */
trait PsiBuildError {

  /** What is wrong, naming what was given; computed from the fields, never stored. */
  def message: String
}

/** A directive registered under a name already taken, the built-in `include`, `text`, `base64`, `prop`, `env` and `now`
  * included.
  */
final case class DuplicateDirective(name: String) extends PsiBuildError {
  def message: String =
    "directive " + Message.quote(name) + " is taken already, by a built-in one or another registered"
}

/** A directive registered under a name that is disabled. */
final case class DisabledDirectiveRegistered(name: String) extends PsiBuildError {
  def message: String = "directive " + Message.quote(name) + " is registered and disabled"
}

/** A directive declaring a parameter twice. */
final case class DuplicateParameter(directive: String, parameter: String) extends PsiBuildError {
  def message: String =
    "directive " + Message.quote(directive) + " declares parameter " + Message.quote(parameter) + " twice"
}

/** A transformer registered under a name already taken, the built-in `join`'s included. */
final case class DuplicateTransformer(name: String) extends PsiBuildError {
  def message: String =
    "transformer " + Message.quote(name) + " is taken already, by a built-in one or another registered"
}

/** A transformer declaring a parameter twice. */
final case class DuplicateTransformerParameter(transformer: String, parameter: String) extends PsiBuildError {
  def message: String =
    "transformer " + Message.quote(transformer) + " declares parameter " + Message.quote(parameter) + " twice"
}

/** A default decoder of a type, `tpe`, that has one already, the built-in decoder of `String` included. */
final case class DuplicateDecoder(tpe: String) extends PsiBuildError {
  def message: String = "a default decoder of " + tpe + " is registered already"
}

/** A default decoder of a type, `tpe`, declaring a parameter: a default takes no arguments. */
final case class DecoderWithParameters(tpe: String) extends PsiBuildError {
  def message: String = "the default decoder of " + tpe + " declares parameters"
}

/** A default decoder of a type, `tpe`, refusing to be called with no arguments, with its error. */
final case class DecoderRefused(tpe: String, error: TransformerError) extends PsiBuildError {
  def message: String = "the default decoder of " + tpe + " refused to be called: " + error.message
}

/** A default encoder of a type, `tpe`, that has one already. */
final case class DuplicateEncoder(tpe: String) extends PsiBuildError {
  def message: String = "a default encoder of " + tpe + " is registered already"
}

/** A default encoder of a type, `tpe`, declaring a parameter: a default takes no arguments. */
final case class EncoderWithParameters(tpe: String) extends PsiBuildError {
  def message: String = "the default encoder of " + tpe + " declares parameters"
}

/** A default encoder of a type, `tpe`, refusing to be called with no arguments, with its error. */
final case class EncoderRefused(tpe: String, error: TransformerError) extends PsiBuildError {
  def message: String = "the default encoder of " + tpe + " refused to be called: " + error.message
}

/** A depth limit below 1. */
final case class InvalidDepthLimit(limit: Int) extends PsiBuildError {
  def message: String = "the depth limit is " + limit.toString + ", below 1"
}

/** A size limit below 0, of nodes or of characters. */
final case class InvalidSizeLimit(nodes: Int, characters: Int) extends PsiBuildError {
  def message: String =
    "the size limit is " + nodes.toString + " nodes and " + characters.toString + " characters, either below 0"
}

/** A read limit below 0 bytes, or of a negative time. */
final case class InvalidReadLimit(bytes: Int, time: FiniteDuration) extends PsiBuildError {
  def message: String =
    "the read limit is " + bytes.toString + " bytes and " + Message.duration(time) + ", either below 0"
}

/** Every error of a [[PsiBuilder]]'s configuration, in the order the handlers were registered. */
final case class PsiBuildErrors(errors: ::[PsiBuildError])
