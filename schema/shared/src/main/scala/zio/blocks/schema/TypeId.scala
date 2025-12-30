package zio.blocks.schema

// ============================================================================
// Owner: Where a type is defined
// ============================================================================

final case class Owner(segments: List[Owner.Segment]) {
  def asString: String = segments.map(_.name).mkString(".")
}

object Owner {
  sealed trait Segment { def name: String }

  final case class Package(name: String) extends Segment
  final case class Term(name: String)    extends Segment
  final case class Type(name: String)    extends Segment

  val Root: Owner = Owner(Nil)
}

// ============================================================================
// TypeParam: Type parameter specification
// ============================================================================

final case class TypeParam(
  name: String,
  index: Int
  // Can extend with: variance, bounds, kind
)

// ============================================================================
// TypeId: Identity of a type or type constructor (phantom-typed by A)
// ============================================================================

sealed trait TypeId[A <: AnyKind] {
  def name: String
  def owner: Owner
  def typeParams: List[TypeParam]

  final def arity: Int = typeParams.size

  final def fullName: String =
    if (owner.segments.isEmpty) name
    else owner.asString + "." + name
}

object TypeId extends TypeIdVersionSpecific {
  private[schema] final case class NominalImpl(
    name: String,
    owner: Owner,
    typeParams: List[TypeParam]
  ) extends TypeId[Nothing]

  private[schema] final case class AliasImpl(
    name: String,
    owner: Owner,
    typeParams: List[TypeParam],
    aliased: TypeRepr
  ) extends TypeId[Nothing]

  private[schema] final case class OpaqueImpl(
    name: String,
    owner: Owner,
    typeParams: List[TypeParam],
    representation: TypeRepr
  ) extends TypeId[Nothing]

  /** Manual construction: nominal type */
  def nominal[A <: AnyKind](
    name: String,
    owner: Owner,
    typeParams: List[TypeParam]
  ): TypeId[A] =
    NominalImpl(name, owner, typeParams).asInstanceOf[TypeId[A]]

  /** Manual construction: type alias */
  def alias[A <: AnyKind](
    name: String,
    owner: Owner,
    typeParams: List[TypeParam],
    aliased: TypeRepr
  ): TypeId[A] =
    AliasImpl(name, owner, typeParams, aliased).asInstanceOf[TypeId[A]]

  /** Manual construction: opaque type */
  def opaque[A <: AnyKind](
    name: String,
    owner: Owner,
    typeParams: List[TypeParam],
    representation: TypeRepr
  ): TypeId[A] =
    OpaqueImpl(name, owner, typeParams, representation).asInstanceOf[TypeId[A]]

  /** Pattern matching support */
  object Nominal {
    def unapply(id: TypeId[_]): Option[(String, Owner, List[TypeParam])] = id match {
      case impl: NominalImpl => Some((impl.name, impl.owner, impl.typeParams))
      case _                 => None
    }
  }

  object Alias {
    def unapply(id: TypeId[_]): Option[(String, Owner, List[TypeParam], TypeRepr)] = id match {
      case impl: AliasImpl => Some((impl.name, impl.owner, impl.typeParams, impl.aliased))
      case _               => None
    }
  }

  object Opaque {
    def unapply(id: TypeId[_]): Option[(String, Owner, List[TypeParam], TypeRepr)] = id match {
      case impl: OpaqueImpl => Some((impl.name, impl.owner, impl.typeParams, impl.representation))
      case _                => None
    }
  }

  // Predefined Owners
  val ScalaPackage: Owner = Owner(List(Owner.Package("scala")))
  val JavaLangPackage: Owner = Owner(List(Owner.Package("java"), Owner.Package("lang")))
  val JavaUtilPackage: Owner = Owner(List(Owner.Package("java"), Owner.Package("util")))
  val JavaTimePackage: Owner = Owner(List(Owner.Package("java"), Owner.Package("time")))
  val JavaMathPackage: Owner = Owner(List(Owner.Package("java"), Owner.Package("math")))
  val ZioBlocksSchemaPackage: Owner = Owner(List(Owner.Package("zio"), Owner.Package("blocks"), Owner.Package("schema")))

  // Primitives
  val unit: TypeId[Unit] = nominal("Unit", ScalaPackage, Nil)
  val boolean: TypeId[Boolean] = nominal("Boolean", ScalaPackage, Nil)
  val byte: TypeId[Byte] = nominal("Byte", ScalaPackage, Nil)
  val char: TypeId[Char] = nominal("Char", ScalaPackage, Nil)
  val short: TypeId[Short] = nominal("Short", ScalaPackage, Nil)
  val int: TypeId[Int] = nominal("Int", ScalaPackage, Nil)
  val long: TypeId[Long] = nominal("Long", ScalaPackage, Nil)
  val float: TypeId[Float] = nominal("Float", ScalaPackage, Nil)
  val double: TypeId[Double] = nominal("Double", ScalaPackage, Nil)
  val string: TypeId[String] = nominal("String", JavaLangPackage, Nil)

  // Common types
  val bigInt: TypeId[BigInt] = nominal("BigInt", ScalaPackage, Nil) // scala.math.BigInt actually
  val bigDecimal: TypeId[BigDecimal] = nominal("BigDecimal", ScalaPackage, Nil) // scala.math.BigDecimal

  def option[A](param: TypeId[A]): TypeId[Option[A]] = 
    nominal("Option", ScalaPackage, List(TypeParam("A", 0))).asInstanceOf[TypeId[Option[A]]] // Simplified Param logic for now, really should be properly constructed

  def some[A](param: TypeId[A]): TypeId[Some[A]] =
    nominal("Some", ScalaPackage, List(TypeParam("A", 0))).asInstanceOf[TypeId[Some[A]]]

  val none: TypeId[None.type] = nominal("None", ScalaPackage, Nil)

  def list[A](param: TypeId[A]): TypeId[List[A]] =
    nominal("List", ScalaPackage, List(TypeParam("A", 0))).asInstanceOf[TypeId[List[A]]]

  def vector[A](param: TypeId[A]): TypeId[Vector[A]] =
    nominal("Vector", ScalaPackage, List(TypeParam("A", 0))).asInstanceOf[TypeId[Vector[A]]]

  def set[A](param: TypeId[A]): TypeId[Set[A]] =
    nominal("Set", ScalaPackage, List(TypeParam("A", 0))).asInstanceOf[TypeId[Set[A]]]

  def map[K, V](key: TypeId[K], value: TypeId[V]): TypeId[Map[K, V]] =
    nominal("Map", ScalaPackage, List(TypeParam("K", 0), TypeParam("V", 1))).asInstanceOf[TypeId[Map[K, V]]]

  def seq[A](param: TypeId[A]): TypeId[Seq[A]] =
    nominal("Seq", ScalaPackage, List(TypeParam("A", 0))).asInstanceOf[TypeId[Seq[A]]]

  def indexedSeq[A](param: TypeId[A]): TypeId[IndexedSeq[A]] =
    nominal("IndexedSeq", ScalaPackage, List(TypeParam("A", 0))).asInstanceOf[TypeId[IndexedSeq[A]]]

  def arraySeq[A](param: TypeId[A]): TypeId[scala.collection.immutable.ArraySeq[A]] =
    nominal("ArraySeq", ScalaPackage, List(TypeParam("A", 0))).asInstanceOf[TypeId[scala.collection.immutable.ArraySeq[A]]]


  // java.time
  val dayOfWeek: TypeId[java.time.DayOfWeek] = nominal("DayOfWeek", JavaTimePackage, Nil)
  val duration: TypeId[java.time.Duration] = nominal("Duration", JavaTimePackage, Nil)
  val instant: TypeId[java.time.Instant] = nominal("Instant", JavaTimePackage, Nil)
  val localDate: TypeId[java.time.LocalDate] = nominal("LocalDate", JavaTimePackage, Nil)
  val localDateTime: TypeId[java.time.LocalDateTime] = nominal("LocalDateTime", JavaTimePackage, Nil)
  val localTime: TypeId[java.time.LocalTime] = nominal("LocalTime", JavaTimePackage, Nil)
  val month: TypeId[java.time.Month] = nominal("Month", JavaTimePackage, Nil)
  val monthDay: TypeId[java.time.MonthDay] = nominal("MonthDay", JavaTimePackage, Nil)
  val offsetDateTime: TypeId[java.time.OffsetDateTime] = nominal("OffsetDateTime", JavaTimePackage, Nil)
  val offsetTime: TypeId[java.time.OffsetTime] = nominal("OffsetTime", JavaTimePackage, Nil)
  val period: TypeId[java.time.Period] = nominal("Period", JavaTimePackage, Nil)
  val year: TypeId[java.time.Year] = nominal("Year", JavaTimePackage, Nil)
  val yearMonth: TypeId[java.time.YearMonth] = nominal("YearMonth", JavaTimePackage, Nil)
  val zoneId: TypeId[java.time.ZoneId] = nominal("ZoneId", JavaTimePackage, Nil)
  val zoneOffset: TypeId[java.time.ZoneOffset] = nominal("ZoneOffset", JavaTimePackage, Nil)
  val zonedDateTime: TypeId[java.time.ZonedDateTime] = nominal("ZonedDateTime", JavaTimePackage, Nil)

  // java.util
  val currency: TypeId[java.util.Currency] = nominal("Currency", JavaUtilPackage, Nil)
  val uuid: TypeId[java.util.UUID] = nominal("UUID", JavaUtilPackage, Nil)


  // zio.blocks.schema
  val dynamicValue: TypeId[DynamicValue] = nominal("DynamicValue", ZioBlocksSchemaPackage, Nil)

}


// ============================================================================
// TypeRepr: Type expressions
// ============================================================================

sealed trait TypeRepr

object TypeRepr {
  /** Reference to a named type constructor (unapplied).
    * - If id.arity == 0, this is already a proper type
    * - If id.arity > 0, this is a type constructor
    */
  final case class Ref(id: TypeId[_ <: AnyKind]) extends TypeRepr

  /** Reference to a type parameter (can itself be a constructor) */
  final case class ParamRef(param: TypeParam) extends TypeRepr

  /** Application of a type constructor to arguments.
    * Examples:
    *   List[Int]   → Applied(Ref(listId), List(Ref(intId)))
    *   F[A]        → Applied(ParamRef(F), List(ParamRef(A)))
    */
  final case class Applied(
    tycon: TypeRepr,
    args: List[TypeRepr]
  ) extends TypeRepr

  /** Structural/refinement type: { def foo: Int; type T; ... } */
  final case class Structural(
    parents: List[TypeRepr],
    members: List[Member]
  ) extends TypeRepr

  /** Intersection type: A & B */
  final case class Intersection(left: TypeRepr, right: TypeRepr) extends TypeRepr

  /** Union type: A | B */
  final case class Union(left: TypeRepr, right: TypeRepr) extends TypeRepr

  /** Tuple type: (A, B, C) */
  final case class Tuple(elems: List[TypeRepr]) extends TypeRepr

  /** Function type: (A, B) => C */
  final case class Function(params: List[TypeRepr], result: TypeRepr) extends TypeRepr

  /** Singleton type: x.type */
  final case class Singleton(path: TermPath) extends TypeRepr

  /** Constant/literal type: 42, "foo", true */
  final case class Constant(value: Any) extends TypeRepr

  /** Top type */
  case object AnyType extends TypeRepr

  /** Bottom type */
  case object NothingType extends TypeRepr
}

// ============================================================================
// Member: Structural type members
// ============================================================================

sealed trait Member

object Member {
  final case class Val(
    name: String,
    tpe: TypeRepr,
    isVar: Boolean = false
  ) extends Member

  final case class Def(
    name: String,
    paramLists: List[List[Param]],
    result: TypeRepr
  ) extends Member

  final case class TypeMember(
    name: String,
    typeParams: List[TypeParam],
    lowerBound: Option[TypeRepr],
    upperBound: Option[TypeRepr]
  ) extends Member
}

final case class Param(name: String, tpe: TypeRepr)

// ============================================================================
// TermPath: For singleton types
// ============================================================================

final case class TermPath(segments: List[TermPath.Segment])

object TermPath {
  sealed trait Segment { def name: String }

  final case class Package(name: String) extends Segment
  final case class Term(name: String)    extends Segment
}
