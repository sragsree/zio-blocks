package zio.blocks.schema

trait TypeIdVersionSpecific {
  def derive[A <: AnyKind]: TypeId[A] = macro TypeIdMacros.deriveMacro[A]
}
