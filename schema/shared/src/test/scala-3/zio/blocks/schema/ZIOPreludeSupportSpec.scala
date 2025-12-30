package zio.blocks.schema

import zio.blocks.schema.binding.Binding
import zio.prelude.{Newtype, Subtype}
import zio.test._
import zio.test.Assertion._

object ZIOPreludeSupportSpec extends ZIOSpecDefault {
  
  def makeOwner(packages: Seq[String], terms: Seq[String]): Owner = {
    val pkgSegs  = packages.map(Owner.Package(_))
    val termSegs = terms.map(Owner.Term(_))
    Owner((pkgSegs ++ termSegs).toList)
  }

  // Helpers copied from NeotypeSupportSpec
  def objectSchema[A](
    typeId: TypeId[A],
    wrap: DynamicValue => Either[String, A],
    unwrap: A => DynamicValue
  ): Schema[A] = {
    new Schema(
      new Reflect.Wrapper[Binding, A, DynamicValue](
        Schema[DynamicValue].reflect,
        typeId,
        None,
        new Binding.Wrapper(wrap, unwrap)
      )
    )
  }

  def primitiveSchema[A, P](
    typeId: TypeId[A],
    primitiveSchema: Schema[P],
    wrap: P => Either[String, A],
    unwrap: A => P
  ): Schema[A] = {
    new Schema(
      new Reflect.Wrapper[Binding, A, P](
        primitiveSchema.reflect,
        typeId,
        primitiveSchema.reflect.asPrimitive.map(_.primitiveType.asInstanceOf[PrimitiveType[A]]),
        new Binding.Wrapper(wrap, unwrap)
      )
    )
  }

  def dvInt(i: Int): DynamicValue = DynamicValue.Primitive(PrimitiveValue.Int(i))
  def dvDouble(d: Double): DynamicValue = DynamicValue.Primitive(PrimitiveValue.Double(d))
  def dvString(s: String): DynamicValue = DynamicValue.Primitive(PrimitiveValue.String(s))

  def extractInt(dv: DynamicValue): Either[String, Int] = dv match {
    case DynamicValue.Primitive(PrimitiveValue.Int(i)) => Right(i)
    case _ => Left(s"Expected Int, got $dv")
  }

  def extractDouble(dv: DynamicValue): Either[String, Double] = dv match {
    case DynamicValue.Primitive(PrimitiveValue.Double(d)) => Right(d)
    case _ => Left(s"Expected Double, got $dv")
  }

  def extractString(dv: DynamicValue): Either[String, String] = dv match {
    case DynamicValue.Primitive(PrimitiveValue.String(s)) => Right(s)
    case _ => Left(s"Expected String, got $dv")
  }

  type Name = Name.Type
  object Name extends Newtype[String] {
    override inline def assertion: zio.prelude.Assertion[String] = !zio.prelude.Assertion.isEmptyString
    val id = TypeId.nominal[Name]("Name", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
    
    val primSchema: Schema[Name] = primitiveSchema(id, Schema[String], s => if(s.nonEmpty) Right(Name.make(s).toOption.get) else Left("Empty"), Name.unwrap)
    val objSchema: Schema[Name] = objectSchema(id, dv => extractString(dv).flatMap(s => if(s.nonEmpty) Right(Name.make(s).toOption.get) else Left("Empty")), n => dvString(Name.unwrap(n)))

    implicit val schema: Schema[Name] = primSchema
  }

  type Kilogram = Kilogram.Type
  object Kilogram extends Newtype[Double] {
    val id = TypeId.nominal[Kilogram]("Kilogram", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
    val primSchema: Schema[Kilogram] = primitiveSchema(id, Schema[Double], d => Right(Kilogram.make(d).toOption.get), Kilogram.unwrap)
    val objSchema: Schema[Kilogram] = objectSchema(id, dv => extractDouble(dv).flatMap(d => Right(Kilogram.make(d).toOption.get)), k => dvDouble(Kilogram.unwrap(k)))
    implicit val schema: Schema[Kilogram] = primSchema
  }

  type Meter = Meter.Type
  object Meter extends Subtype[Double] {
    val id = TypeId.nominal[Meter]("Meter", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
    val primSchema: Schema[Meter] = primitiveSchema(id, Schema[Double], d => Right(Meter.make(d).toOption.get), Meter.unwrap)
    val objSchema: Schema[Meter] = objectSchema(id, dv => extractDouble(dv).flatMap(d => Right(Meter.make(d).toOption.get)), m => dvDouble(Meter.unwrap(m)))
    implicit val schema: Schema[Meter] = primSchema
  }

  // Explicit Option schemas (Object-based)
  implicit val optionNameSchema: Schema[Option[Name]] = Schema.option(Name.objSchema)
  implicit val optionKilogramSchema: Schema[Option[Kilogram]] = Schema.option(Kilogram.objSchema)
  implicit val optionMeterSchema: Schema[Option[Meter]] = Schema.option(Meter.objSchema)

  case class Planet(name: Name, mass: Kilogram, radius: Meter, distanceFromSun: Option[Meter])
  object Planet extends CompanionOptics[Planet] {
    implicit val schema: Schema[Planet]              = Schema.derived
    val name: Lens[Planet, Name]                     = $(_.name)
    val mass: Lens[Planet, Kilogram]                 = $(_.mass)
    val radius: Lens[Planet, Meter]                  = $(_.radius)
    val distanceFromSun: Lens[Planet, Option[Meter]] = $(_.distanceFromSun)
    val name_wrapped: Optional[Planet, String]       = $(_.name.wrapped[String])
  }

  object NInt extends Newtype[Int]
  object NFloat extends Newtype[Float]
  object NLong extends Newtype[Long]
  object NDouble extends Newtype[Double]
  object NBoolean extends Newtype[Boolean]
  object NByte extends Newtype[Byte]
  object NChar extends Newtype[Char]
  object NShort extends Newtype[Short]
  object NUnit extends Newtype[Unit]
  object NString extends Newtype[String]

  // implicit schemas for generic test
  implicit val nIntSchema: Schema[NInt.Type] = primitiveSchema(TypeId.nominal("NInt", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[Int], i => Right(NInt(i)), NInt.unwrap)
  implicit val nFloatSchema: Schema[NFloat.Type] = primitiveSchema(TypeId.nominal("NFloat", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[Float], i => Right(NFloat(i)), NFloat.unwrap)
  implicit val nLongSchema: Schema[NLong.Type] = primitiveSchema(TypeId.nominal("NLong", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[Long], i => Right(NLong(i)), NLong.unwrap)
  implicit val nDoubleSchema: Schema[NDouble.Type] = primitiveSchema(TypeId.nominal("NDouble", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[Double], i => Right(NDouble(i)), NDouble.unwrap)
  implicit val nBooleanSchema: Schema[NBoolean.Type] = primitiveSchema(TypeId.nominal("NBoolean", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[Boolean], i => Right(NBoolean(i)), NBoolean.unwrap)
  implicit val nByteSchema: Schema[NByte.Type] = primitiveSchema(TypeId.nominal("NByte", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[Byte], i => Right(NByte(i)), NByte.unwrap)
  implicit val nCharSchema: Schema[NChar.Type] = primitiveSchema(TypeId.nominal("NChar", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[Char], i => Right(NChar(i)), NChar.unwrap)
  implicit val nShortSchema: Schema[NShort.Type] = primitiveSchema(TypeId.nominal("NShort", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[Short], i => Right(NShort(i)), NShort.unwrap)
  implicit val nUnitSchema: Schema[NUnit.Type] = primitiveSchema(TypeId.nominal("NUnit", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[Unit], i => Right(NUnit(i)), NUnit.unwrap)
  implicit val nStringSchema: Schema[NString.Type] = primitiveSchema(TypeId.nominal("NString", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil), Schema[String], i => Right(NString(i)), NString.unwrap)


  case class NRecord(
    i: NInt.Type,
    f: NFloat.Type,
    l: NLong.Type,
    d: NDouble.Type,
    bl: NBoolean.Type,
    b: NByte.Type,
    c: NChar.Type,
    sh: NShort.Type,
    u: NUnit.Type,
    s: NString.Type
  )

  type Id = Id.Type
  object Id extends Subtype[Int] {
    val id = TypeId.nominal[Id]("Id", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
    val primSchema: Schema[Id] = primitiveSchema(id, Schema[Int], i => Right(Id(i)), Id.unwrap)
    val objSchema: Schema[Id] = objectSchema(id, dv => extractInt(dv).flatMap(i => Right(Id(i))), i => dvInt(Id.unwrap(i)))
    implicit val schema: Schema[Id] = primSchema
  }
  implicit val optionIdSchema: Schema[Option[Id]] = Schema.option(Id.objSchema)


  type DropRate = DropRate.Type
  object DropRate extends Newtype[Double] {
    override inline def assertion: zio.prelude.Assertion[Double] = zio.prelude.Assertion.between(0.0, 1.0)
    val id = TypeId.nominal[DropRate]("DropRate", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
    val primSchema: Schema[DropRate] = primitiveSchema(id, Schema[Double], d => Right(DropRate.make(d).toOption.get), DropRate.unwrap)
    val objSchema: Schema[DropRate] = objectSchema(id, dv => extractDouble(dv).flatMap(d => Right(DropRate.make(d).toOption.get)), dr => dvDouble(DropRate.unwrap(dr)))
    implicit val schema: Schema[DropRate] = primSchema
  }

  type ResponseTime = ResponseTime.Type
  object ResponseTime extends Newtype[Double] {
    override inline def assertion: zio.prelude.Assertion[Double] = zio.prelude.Assertion.greaterThan(0.0)
    val id = TypeId.nominal[ResponseTime]("ResponseTime", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
    val primSchema: Schema[ResponseTime] = primitiveSchema(id, Schema[Double], d => Right(ResponseTime.make(d).toOption.get), ResponseTime.unwrap)
    val objSchema: Schema[ResponseTime] = objectSchema(id, dv => extractDouble(dv).flatMap(d => Right(ResponseTime.make(d).toOption.get)), rt => dvDouble(ResponseTime.unwrap(rt)))
    implicit val schema: Schema[ResponseTime] = primSchema
  }

  // Array Schema for Stats
  implicit val arrayResponseTimeSchema: Schema[Array[ResponseTime]] = {
    val element = ResponseTime.primSchema
    val doubleArrayReflect = Schema.derived[Array[Double]].reflect.asInstanceOf[Reflect.Sequence[Binding, Double, Array]]
    new Schema(
      new Reflect.Sequence(
        element.reflect,
        doubleArrayReflect.id.asInstanceOf[TypeId[Array[ResponseTime]]],
        doubleArrayReflect.seqBinding.asInstanceOf[Binding.Seq[Array, ResponseTime]]
      )
    )
  }

  // Explicit schema for Stats (removed 'derives Schema' from class definition)
  case class Stats(id: Option[Id], dropRate: DropRate, responseTimes: Array[ResponseTime]) {
    override def equals(obj: Any): Boolean = obj match {
      case that: Stats =>
        this.dropRate == that.dropRate && java.util.Arrays.equals(
          this.responseTimes.asInstanceOf[Array[Double]],
          that.responseTimes.asInstanceOf[Array[Double]]
        )
      case _ => false
    }
    override def hashCode(): Int =
      dropRate.hashCode * 31 + java.util.Arrays.hashCode(responseTimes.asInstanceOf[Array[Double]])
  }

  object Stats extends CompanionOptics[Stats] {
    implicit val schema: Schema[Stats] = Schema.derived[Stats]

    val id_some_value: Optional[Stats, Id]              = $(_.id.when[Some[Id]].value)
    val dropRate_wrapped: Optional[Stats, Double]       = $(_.dropRate.wrapped[Double])
    val responseTimes_wrapped: Traversal[Stats, Double] = $(_.responseTimes.each.wrapped[Double])
  }

  type EmojiDataId = EmojiDataId.Type
  object EmojiDataId extends Subtype[Int] {
    val id = TypeId.nominal[EmojiDataId]("EmojiDataId", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
    val primSchema: Schema[EmojiDataId] = primitiveSchema(id, Schema[Int], i => Right(EmojiDataId.make(i).toOption.get), EmojiDataId.unwrap)
    val objSchema: Schema[EmojiDataId] = objectSchema(id, dv => extractInt(dv).flatMap(i => Right(EmojiDataId.make(i).toOption.get)), e => dvInt(EmojiDataId.unwrap(e)))
    implicit val schema: Schema[EmojiDataId] = primSchema
  }
  implicit val optionEmojiDataIdSchema: Schema[Option[EmojiDataId]] = Schema.option(EmojiDataId.objSchema)

  def spec: Spec[TestEnvironment, Any] = suite("ZIOPreludeSupportSpec")(
    test("derive schemas for cases classes with subtype and newtype fields") {
      val value = new Planet(Name("Earth"), Kilogram(5.97e24), Meter(6378000.0), Some(Meter(1.5e15)))
      assert(Planet.name.get(value))(equalTo(Name("Earth"))) &&
      assert(Planet.name_wrapped.getOption(value))(isSome(equalTo("Earth"))) &&
      assert(Planet.mass.get(value))(equalTo(Kilogram(5.97e24))) &&
      assert(Planet.radius.get(value))(equalTo(Meter(6378000.0))) &&
      assert(Planet.name_wrapped.replace(value, ""))(equalTo(value)) &&
      assert(Planet.name_wrapped.replace(value, "Cradle"))(
        equalTo(new Planet(Name("Cradle"), Kilogram(5.97e24), Meter(6378000.0), Some(Meter(1.5e15))))
      ) &&
      assert(Planet.mass.replace(value, Kilogram(5.970001e24)))(
        equalTo(new Planet(Name("Earth"), Kilogram(5.970001e24), Meter(6378000.0), Some(Meter(1.5e15))))
      ) &&
      assert(Planet.schema.fromDynamicValue(Planet.schema.toDynamicValue(value)))(isRight(equalTo(value))) &&
      assert(Planet.name.focus.id)(
        equalTo(
          TypeId.nominal("Name", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
        )
      ) &&
      assert(Planet.mass.focus.id)(
        equalTo(
          TypeId.nominal("Kilogram", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
        )
      ) &&
      assert(Planet.radius.focus.id)(
        equalTo(
          TypeId.nominal("Meter", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
        )
      ) &&
      assert(Planet.distanceFromSun.focus.id)(
        equalTo(
          TypeId.option(
            TypeId.nominal("Meter", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
          )
        )
      )
    },
    test("derive schemas for options with newtypes and subtypes") {
      val schema1 = implicitly[Schema[Option[Name]]]
      val schema2 = implicitly[Schema[Option[Kilogram]]]
      val schema3 = implicitly[Schema[Option[Meter]]]
      val schema4 = implicitly[Schema[Option[EmojiDataId]]]
      val value1  = Option(Name("Earth"))
      val value2  = Option(Kilogram(5.97e24))
      val value3  = Option(Meter(6378000.0))
      val value4  = Option(EmojiDataId(123))
      assert(schema1.fromDynamicValue(schema1.toDynamicValue(value1)))(isRight(equalTo(value1))) &&
      assert(schema2.fromDynamicValue(schema2.toDynamicValue(value2)))(isRight(equalTo(value2))) &&
      assert(schema3.fromDynamicValue(schema3.toDynamicValue(value3)))(isRight(equalTo(value3))) &&
      assert(schema4.fromDynamicValue(schema4.toDynamicValue(value4)))(isRight(equalTo(value4))) &&
      assert(schema1.reflect.id)(
        equalTo(
          TypeId.option(
            TypeId.nominal("Name", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
          )
        )
      ) &&
      assert(schema2.reflect.id)(
        equalTo(
          TypeId.option(
            TypeId.nominal("Kilogram", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
          )
        )
      ) &&
      assert(schema3.reflect.id)(
        equalTo(
          TypeId.option(
            TypeId.nominal("Meter", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
          )
        )
      ) &&
      assert(schema4.reflect.id)(
        equalTo(
          TypeId.option(
            TypeId.nominal(
              "EmojiDataId",
              makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")),
              Nil
            )
          )
        )
      )
    },
    test("derive schemas for collections with newtypes and subtypes") {
      val schema1 = Schema.derived[List[Name]]
      val schema2 = Schema.derived[Vector[Kilogram]]
      val schema3 = Schema.derived[Set[Meter]]
      val schema4 = Schema.derived[Map[EmojiDataId, Name]]
      val value1  = List(Name("Earth"), Name("Mars"))
      val value2  = Vector(Kilogram(5.97e24), Kilogram(5.970001e24))
      val value3  = Set(Meter(6378000.0))
      val value4  = Map(EmojiDataId(123) -> Name("Batmen"))
      assert(schema1.fromDynamicValue(schema1.toDynamicValue(value1)))(isRight(equalTo(value1))) &&
      assert(schema2.fromDynamicValue(schema2.toDynamicValue(value2)))(isRight(equalTo(value2))) &&
      assert(schema3.fromDynamicValue(schema3.toDynamicValue(value3)))(isRight(equalTo(value3))) &&
      assert(schema4.fromDynamicValue(schema4.toDynamicValue(value4)))(isRight(equalTo(value4))) &&
      assert(schema1.reflect.id)(
        equalTo(
          TypeId.list(
            TypeId.nominal("Name", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
          )
        )
      ) &&
      assert(schema2.reflect.id)(
        equalTo(
          TypeId.vector(
            TypeId.nominal("Kilogram", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
          )
        )
      ) &&
      assert(schema3.reflect.id)(
        equalTo(
          TypeId.set(
            TypeId.nominal("Meter", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
          )
        )
      ) &&
      assert(schema4.reflect.id)(
        equalTo(
          TypeId.map(
            TypeId.nominal(
              "EmojiDataId",
              makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")),
              Nil
            ),
            TypeId.nominal("Name", makeOwner(Seq("zio", "blocks", "schema"), Seq("ZIOPreludeSupportSpec")), Nil)
          )
        )
      )
    },
    test("derive schemas for cases classes and generic tuples with newtypes") {
      val value = new NRecord(
        NInt(1),
        NFloat(2.0f),
        NLong(3L),
        NDouble(4.0),
        NBoolean(true),
        NByte(6: Byte),
        NChar('7'),
        NShort(8: Short),
        NUnit(()),
        NString("VVV")
      )
      val schema = Schema.derived[NRecord]
      assert(schema.fromDynamicValue(schema.toDynamicValue(value)))(isRight(equalTo(value)))
    },
    test("derive schemas for cases classes and collections with newtypes for primitives") {
      val value         = Stats(Some(Id(123)), DropRate(0.5), Array(ResponseTime(0.1), ResponseTime(0.23)))
      val invalidValue1 = Stats(None, DropRate.wrap(2), Array.empty[ResponseTime])
      val invalidValue2 = Stats(None, DropRate(0.5), Array(ResponseTime.wrap(-1.0)))
      val schema        = Schema[Stats]
      assert(Stats.id_some_value.getOption(value))(isSome(equalTo(123))) &&
      assert(Stats.id_some_value.replace(value, Id(1)))(
        equalTo(Stats(Some(Id(1)), DropRate(0.5), Array(ResponseTime(0.1), ResponseTime(0.23))))
      ) &&
      assert(Stats.dropRate_wrapped.getOption(value))(isSome(equalTo(0.5))) &&
      assert(Stats.dropRate_wrapped.replace(value, -0.1))(equalTo(value)) &&
      assert(Stats.responseTimes_wrapped.fold(value)(0.0, _ + _))(equalTo(0.33)) &&
      assert(Stats.responseTimes_wrapped.modify(value, _ - 1))(equalTo(value)) &&
      assert(schema.fromDynamicValue(schema.toDynamicValue(value)))(isRight(equalTo(value))) &&
      assert(schema.fromDynamicValue(schema.toDynamicValue(invalidValue1)))(
        isLeft(
          equalTo(
            SchemaError(
              errors = ::(
                SchemaError.ExpectationMismatch(
                  source = DynamicOptic(nodes = Vector(DynamicOptic.Node.Field("dropRate"))),
                  expectation = "Expected DropRate: Validation Failed"
                ),
                Nil
              )
            )
          )
        )
      ) &&
      assert(schema.fromDynamicValue(schema.toDynamicValue(invalidValue2)))(
        isLeft(
          equalTo(
            SchemaError(
              errors = ::(
                SchemaError.ExpectationMismatch(
                  source = DynamicOptic(nodes =
                    Vector(
                      DynamicOptic.Node.Field("responseTimes"),
                      DynamicOptic.Node.Elements,
                      DynamicOptic.Node.AtIndex(0)
                    )
                  ),
                  expectation = "Expected ResponseTime: Validation Failed"
                ),
                Nil
              )
            )
          )
        )
      )
    }
  )
}
