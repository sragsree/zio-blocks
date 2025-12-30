package zio.blocks.schema

import zio.blocks.schema.binding._

trait ReflectTransformer[-F[_, _], G[_, _]] {
  def transformRecord[A](
    path: DynamicOptic,
    fields: IndexedSeq[Term[G, A, ?]],
    id: TypeId[A],
    metadata: F[BindingType.Record, A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect]
  ): Lazy[Reflect.Record[G, A]]

  def transformVariant[A](
    path: DynamicOptic,
    cases: IndexedSeq[Term[G, A, ? <: A]],
    id: TypeId[A],
    metadata: F[BindingType.Variant, A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect]
  ): Lazy[Reflect.Variant[G, A]]

  def transformSequence[A, C[_]](
    path: DynamicOptic,
    element: Reflect[G, A],
    id: TypeId[C[A]],
    metadata: F[BindingType.Seq[C], C[A]],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect]
  ): Lazy[Reflect.Sequence[G, A, C]]

  def transformMap[Key, Value, M[_, _]](
    path: DynamicOptic,
    key: Reflect[G, Key],
    value: Reflect[G, Value],
    id: TypeId[M[Key, Value]],
    metadata: F[BindingType.Map[M], M[Key, Value]],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect]
  ): Lazy[Reflect.Map[G, Key, Value, M]]

  def transformDynamic(
    path: DynamicOptic,
    id: TypeId[DynamicValue],
    metadata: F[BindingType.Dynamic, DynamicValue],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect]
  ): Lazy[Reflect.Dynamic[G]]

  def transformPrimitive[A](
    path: DynamicOptic,
    primitiveType: PrimitiveType[A],
    id: TypeId[A],
    metadata: F[BindingType.Primitive, A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect]
  ): Lazy[Reflect.Primitive[G, A]]

  def transformWrapper[A, B](
    path: DynamicOptic,
    wrapped: Reflect[G, B],
    id: TypeId[A],
    wrapperPrimitiveType: Option[PrimitiveType[A]],
    metadata: F[BindingType.Wrapper[A, B], A],
    doc: Doc,
    modifiers: Seq[Modifier.Reflect]
  ): Lazy[Reflect.Wrapper[G, A, B]]
}

object ReflectTransformer {
  abstract class OnlyMetadata[F[_, _], G[_, _]] extends ReflectTransformer[F, G] {
    def transformMetadata[K, A](f: F[K, A]): Lazy[G[K, A]]

    def transformRecord[A](
      path: DynamicOptic,
      fields: IndexedSeq[Term[G, A, ?]],
      id: TypeId[A],
      metadata: F[BindingType.Record, A],
      doc: Doc,
      modifiers: Seq[Modifier.Reflect]
    ): Lazy[Reflect.Record[G, A]] =
      for {
        binding <- transformMetadata(metadata)
      } yield new Reflect.Record(fields, id, binding, doc, modifiers)

    def transformVariant[A](
      path: DynamicOptic,
      cases: IndexedSeq[Term[G, A, ? <: A]],
      id: TypeId[A],
      metadata: F[BindingType.Variant, A],
      doc: Doc,
      modifiers: Seq[Modifier.Reflect]
    ): Lazy[Reflect.Variant[G, A]] =
      for {
        binding <- transformMetadata(metadata)
      } yield new Reflect.Variant(cases, id, binding, doc, modifiers)

    def transformSequence[A, C[_]](
      path: DynamicOptic,
      element: Reflect[G, A],
      id: TypeId[C[A]],
      metadata: F[BindingType.Seq[C], C[A]],
      doc: Doc,
      modifiers: Seq[Modifier.Reflect]
    ): Lazy[Reflect.Sequence[G, A, C]] =
      for {
        binding <- transformMetadata(metadata)
      } yield new Reflect.Sequence(element, id, binding, doc, modifiers)

    def transformMap[Key, Value, M[_, _]](
      path: DynamicOptic,
      key: Reflect[G, Key],
      value: Reflect[G, Value],
      id: TypeId[M[Key, Value]],
      metadata: F[BindingType.Map[M], M[Key, Value]],
      doc: Doc,
      modifiers: Seq[Modifier.Reflect]
    ): Lazy[Reflect.Map[G, Key, Value, M]] =
      for {
        binding <- transformMetadata(metadata)
      } yield Reflect.Map(key, value, id, binding, doc, modifiers)

    def transformDynamic(
      path: DynamicOptic,
      id: TypeId[DynamicValue],
      metadata: F[BindingType.Dynamic, DynamicValue],
      doc: Doc,
      modifiers: Seq[Modifier.Reflect]
    ): Lazy[Reflect.Dynamic[G]] =
      for {
        binding <- transformMetadata(metadata)
      } yield new Reflect.Dynamic(binding, id, doc, modifiers)

    def transformPrimitive[A](
      path: DynamicOptic,
      primitiveType: PrimitiveType[A],
      id: TypeId[A],
      metadata: F[BindingType.Primitive, A],
      doc: Doc,
      modifiers: Seq[Modifier.Reflect]
    ): Lazy[Reflect.Primitive[G, A]] =
      for {
        binding <- transformMetadata(metadata)
      } yield new Reflect.Primitive(primitiveType, id, binding, doc, modifiers)

    def transformWrapper[A, B](
      path: DynamicOptic,
      wrapped: Reflect[G, B],
      id: TypeId[A],
      wrapperPrimitiveType: Option[PrimitiveType[A]],
      metadata: F[BindingType.Wrapper[A, B], A],
      doc: Doc,
      modifiers: Seq[Modifier.Reflect]
    ): Lazy[Reflect.Wrapper[G, A, B]] =
      for {
        binding <- transformMetadata(metadata)
      } yield new Reflect.Wrapper(wrapped, id, wrapperPrimitiveType, binding, doc, modifiers)
  }

  private type Any2[_, _] = Any

  private[this] val _noBinding = new OnlyMetadata[Any2, NoBinding] {
    private[this] val nb = Lazy(NoBinding[Any, Any]())

    def transformMetadata[K, A](f: Any): Lazy[NoBinding[K, A]] = nb.asInstanceOf[Lazy[NoBinding[K, A]]]
  }

  def noBinding[F[_, _]](): ReflectTransformer[F, NoBinding] = _noBinding.asInstanceOf[ReflectTransformer[F, NoBinding]]
}
