package h8io.cfg.impl.hocon

import com.typesafe.config.*
import h8io.cfg.{Id, Node}

private[hocon] object Nodes {
  @inline def wrap[I <: Id](id: I, value: ConfigValue): Node.ISome[I] =
    value match {
      case obj: ConfigObject => wrap(id, obj)
      case list: ConfigList => SeqImpl(id, list)
      case scalar: ConfigValue => scalar.valueType match {
          case ConfigValueType.NULL => Node.Null(id, None, LocationImpl(scalar))
          case _ => Node.IScalar.Plain(id, None, scalar.unwrapped.toString, LocationImpl(scalar))
        }
    }

  @inline def wrap[I <: Id](id: I, obj: ConfigObject): Node.IMap[I] = MapImpl(id, obj)

  val RenderOptions: ConfigRenderOptions = ConfigRenderOptions.defaults().setJson(false)
}
