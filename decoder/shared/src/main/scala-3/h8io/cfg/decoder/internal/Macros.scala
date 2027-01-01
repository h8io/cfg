package h8io.cfg.decoder.internal

import h8io.cfg.decoder.{Decoder, Field, ObjectDecoder}

import scala.deriving.Mirror
import scala.quoted.*

/** The Scala 3 macro behind `semiauto.deriveDecoder`. Not part of the API. */
object Macros {

  def decoder[A: Type](using Quotes): Expr[ObjectDecoder[A]] = {
    import quotes.reflect.*

    val tpe = TypeRepr.of[A].dealias
    val symbol = tpe.typeSymbol

    def fail(reason: String): Nothing =
      report.errorAndAbort(s"no decoder of ${tpe.show} can be derived: $reason")

    /** The default value of the parameter `i`, counted from 1, a method of the companion. */
    def default(i: Int): Term = {
      val (constructor, arguments) =
        tpe.baseType(symbol) match {
          case AppliedType(constructor, arguments) => (constructor, arguments)
          case constructor => (constructor, Nil)
        }
      // the class may be inside another, whose instance is the prefix
      val TypeRef(prefix, _) = constructor: @unchecked
      val companion: TermRef = prefix.select(symbol.companionModule).asInstanceOf[TermRef]
      val method = symbol.companionModule.methodMember("$lessinit$greater$default$" + i.toString).head
      Ref.term(companion).select(method).appliedToTypes(arguments)
    }

    val mirror =
      Expr.summon[Mirror.ProductOf[A]] match {
        case Some(found) if symbol.isClassDef && symbol.flags.is(Flags.Case) && !symbol.flags.is(Flags.Module) => found
        case _ => fail("it is no case class with one list of parameters")
      }
    val params = symbol.primaryConstructor.paramSymss.filterNot(_.exists(_.isType)).flatten
    val fields =
      symbol.caseFields.zip(params).zipWithIndex.map { case ((field, param), i) =>
        tpe.memberType(field).widen.asType match {
          case '[t] =>
            Expr.summon[Decoder[t]] match {
              case Some(decoder) =>
                val required = '{ Decoder.field[t](${ Expr(field.name) })(using $decoder) }
                Right(
                  if (param.flags.is(Flags.HasDefault)) '{ $required.or(${ default(i + 1).asExprOf[t] }) }
                  else required)
              case None => Left(s"no Decoder[${Type.show[t]}] is in scope for its ${field.name}")
            }
        }
      }
    val missing = fields.collect { case Left(reason) => reason }
    if (missing.nonEmpty) fail(missing.mkString("; "))
    val found: List[Expr[Field[?]]] = fields.collect { case Right(field) => field }
    '{ Derived[A](${ Varargs(found) }*)(values => $mirror.fromProduct(Tuple.fromArray(values.toArray))) }
  }
}
