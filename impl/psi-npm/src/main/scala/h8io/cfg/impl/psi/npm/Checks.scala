package h8io.cfg.impl.psi.npm

import scala.scalajs.js

/** What comes in from JavaScript, checked: a fully optimized link checks no cast, so a value of the wrong type would go
  * on unnoticed. A value that fails is the caller's bug, thrown as a `TypeError`.
  */
private[npm] object Checks {
  def fail(message: String): Nothing = throw js.JavaScriptException(new js.TypeError(message))

  def string(value: Any, what: String): String =
    value match {
      case s: String => s
      case _ => fail(what + " is not a string")
    }

  def int(value: Any, what: String): Int =
    value match {
      case d: Double if d.isWhole && d >= Int.MinValue && d <= Int.MaxValue => d.toInt
      case _ => fail(what + " is not an integer")
    }

  def boolean(value: Any, what: String): Boolean =
    value match {
      case b: Boolean => b
      case _ => fail(what + " is not a boolean")
    }

  def function(value: Any, what: String): js.Function =
    if (js.typeOf(value) == "function") value.asInstanceOf[js.Function] else fail(what + " is not a function")

  def array(value: Any, what: String): js.Array[Any] =
    value match {
      case a: js.Array[?] => a.asInstanceOf[js.Array[Any]]
      case _ => fail(what + " is not an array")
    }

  /** `value` as an object: one that is not an array nor a function. */
  def record(value: Any, what: String): js.Dictionary[Any] =
    if (value != null && js.typeOf(value) == "object" && !js.Array.isArray(value.asInstanceOf[js.Any]))
      value.asInstanceOf[js.Dictionary[Any]]
    else fail(what + " is not an object")

  /** The own enumerable fields of `record`, in their order, those `undefined` left out as JSON leaves them out. */
  def fields(record: js.Dictionary[Any]): Seq[(String, Any)] =
    js.Object.keys(record.asInstanceOf[js.Object]).toSeq.map(key => key -> record(key)).filterNot(entry =>
      js.isUndefined(entry._2))

  /** The field `key` of `record`, its own or inherited, as a method of a class is; none when it is not there or
    * `undefined`.
    */
  def field(record: js.Dictionary[Any], key: String): Option[Any] =
    Option.unless(js.isUndefined(member(record, key)))(member(record, key))

  private def member(record: js.Dictionary[Any], key: String): Any =
    record.asInstanceOf[js.Dynamic].selectDynamic(key)
}
