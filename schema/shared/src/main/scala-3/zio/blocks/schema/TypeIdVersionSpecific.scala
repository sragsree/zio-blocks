package zio.blocks.schema

trait TypeIdVersionSpecific {
  inline def derive[A <: AnyKind]: TypeId[A] = ${ TypeIdMacros.deriveMacro[A] }
}
