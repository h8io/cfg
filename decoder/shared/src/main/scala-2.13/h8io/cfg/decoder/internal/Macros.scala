package h8io.cfg.decoder.internal

import h8io.cfg.decoder.Decoder

import scala.reflect.macros.blackbox

/** The Scala 2 macro behind `semiauto.deriveDecoder`. Not part of the API. */
final class Macros(val c: blackbox.Context) {
  import c.universe.*

  private final class Param(val name: String, tpe: Type, val default: Option[Tree]) {
    private val repeated = tpe.typeSymbol == definitions.RepeatedParamClass

    /** The type of its value: a `Seq` for `A*`. */
    val read: Type = if (repeated) appliedType(typeOf[Seq[Any]].typeConstructor, tpe.typeArgs) else tpe

    def argument(value: Tree): Tree = {
      val typed = q"$value.asInstanceOf[$read]"
      if (repeated) q"$typed: _*" else typed
    }
  }

  def decoder[A](implicit tag: c.WeakTypeTag[A]): Tree = {
    val tpe = tag.tpe.dealias
    val params = paramsOf(tpe)
    val missing = params.filter(param => c.inferImplicitValue(decoderOf(param.read)).isEmpty)
    if (missing.nonEmpty)
      fail(tpe, missing.map(param => s"no Decoder[${param.read}] is in scope for its ${param.name}").mkString("; "))
    val fields =
      params.map { param =>
        val field = q"_root_.h8io.cfg.decoder.Decoder.field[${param.read}](${param.name})"
        param.default.fold[Tree](field)(default => q"$field.or($default)")
      }
    val values = TermName(c.freshName("values"))
    val arguments = params.zipWithIndex.map { case (param, i) => param.argument(q"$values($i)") }
    q"""_root_.h8io.cfg.decoder.internal.Derived[$tpe](..$fields)(
          ($values: _root_.scala.Vector[_root_.scala.Any]) => new $tpe(..$arguments))"""
  }

  private def decoderOf(tpe: Type): Type = appliedType(typeOf[Decoder[Any]].typeConstructor, tpe)

  private def paramsOf(tpe: Type): List[Param] = {
    val symbol = tpe.typeSymbol
    val _ = symbol.info // what a symbol is, is known only once its type is
    if (!symbol.isClass || !symbol.asClass.isCaseClass || symbol.isModuleClass || symbol.isAbstract) notCaseClass(tpe)
    val constructor = symbol.asClass.primaryConstructor
    constructor.infoIn(tpe).paramLists match {
      case List(params) =>
        // asked of the symbols of the constructor itself, those of its type seen from `tpe` being copies
        constructor.asMethod.paramLists.head.zip(params).zipWithIndex.map { case ((param, seen), i) =>
          val default = if (param.asTerm.isParamWithDefault) Some(defaultOf(tpe, i + 1)) else None
          new Param(param.name.decodedName.toString, seen.info, default)
        }
      case _ => notCaseClass(tpe)
    }
  }

  /** The default value of the parameter `i`, counted from 1, a method of the companion. */
  private def defaultOf(tpe: Type, i: Int): Tree = {
    val companion = tpe.typeSymbol.companion
    if (companion == NoSymbol)
      fail(tpe, "the default values of a class defined in a method cannot be reached; define it in an object")
    val _ = companion.info // has the compiler add the methods
    val TypeRef(prefix, _, arguments) = tpe: @unchecked
    val method = TermName("$lessinit$greater$default$" + i.toString)
    q"${c.internal.gen.mkAttributedRef(prefix, companion)}.$method[..$arguments]"
  }

  private def notCaseClass(tpe: Type): Nothing = fail(tpe, "it is no case class with one list of parameters")

  private def fail(tpe: Type, reason: String): Nothing =
    c.abort(c.enclosingPosition, s"no decoder of $tpe can be derived: $reason")
}
