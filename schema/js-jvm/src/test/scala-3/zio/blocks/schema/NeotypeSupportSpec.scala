package zio.blocks.schema

import neotype._
import zio.blocks.schema.SchemaError.ExpectationMismatch
import zio.blocks.schema.binding.Binding
import zio.test.Assertion._
import zio.test._
import zio.blocks.schema.TypeId
import zio.blocks.schema.Schema

object NeotypeSupportSpec extends ZIOSpecDefault {

  def makeOwner(pkg: Seq[String], term: Seq[String]): Owner =
    Owner(pkg.map(Owner.Package(_)).toList ++ term.map(Owner.Term(_)).toList)

  // Object-based schema (Wrapper around DynamicValue)
  // Used for Option elements to force Object register usage (Generic Option Binding compatibility)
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

  // Primitive-based schema (Wrapper around Primitive Type)
  // Used for Direct Fields to force Primitive register usage (Macro Field compatibility)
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

  // Helpers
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

  // ---- Type Definitions ----
  type Name = Name.Type
  object Name extends Newtype[String] {
    override inline def validate(string: String): Boolean = string.length > 0
    val id = TypeId.nominal[Name]("Name", makeOwner(Seq("zio", "blocks", "schema"), Seq("NeotypeSupportSpec")), Nil)
    
    val primSchema: Schema[Name] = primitiveSchema(id, Schema[String], Name.make, _.unwrap)
    val objSchema: Schema[Name] = objectSchema(id, dv => extractString(dv).flatMap(Name.make), n => dvString(n.unwrap))
    
    implicit val schema: Schema[Name] = primSchema
  }

  type Kilogram = Kilogram.Type
  object Kilogram extends Subtype[Double] {
    val id = TypeId.nominal[Kilogram]("Kilogram", makeOwner(Seq("zio", "blocks", "schema"), Seq("NeotypeSupportSpec")), Nil)
    
    val primSchema: Schema[Kilogram] = primitiveSchema(id, Schema[Double], Kilogram.make, identity)
    val objSchema: Schema[Kilogram] = objectSchema(id, dv => extractDouble(dv).flatMap(Kilogram.make), k => dvDouble(k))
    
    implicit val schema: Schema[Kilogram] = primSchema
  }

  type Meter = Meter.Type
  object Meter extends Newtype[Double] {
    val id = TypeId.nominal[Meter]("Meter", makeOwner(Seq("zio", "blocks", "schema"), Seq("NeotypeSupportSpec")), Nil)

    val primSchema: Schema[Meter] = primitiveSchema(id, Schema[Double], Meter.make, _.unwrap)
    val objSchema: Schema[Meter] = objectSchema(id, dv => extractDouble(dv).flatMap(Meter.make), m => dvDouble(m.unwrap))

    implicit val schema: Schema[Meter] = primSchema
  }

  type Id = Id.Type
  object Id extends Subtype[Int] {
    val id = TypeId.nominal[Id]("Id", makeOwner(Seq("zio", "blocks", "schema"), Seq("NeotypeSupportSpec")), Nil)

    val primSchema: Schema[Id] = primitiveSchema(id, Schema[Int], Id.make, identity)
    val objSchema: Schema[Id] = objectSchema(id, dv => extractInt(dv).flatMap(Id.make), i => dvInt(i))

    implicit val schema: Schema[Id] = primSchema
  }

  type DropRate = DropRate.Type
  object DropRate extends Newtype[Double] {
    override inline def validate(input: Double): Boolean = input >= 0 && input <= 1
    val id = TypeId.nominal[DropRate]("DropRate", makeOwner(Seq("zio", "blocks", "schema"), Seq("NeotypeSupportSpec")), Nil)

    val primSchema: Schema[DropRate] = primitiveSchema(id, Schema[Double], DropRate.make, _.unwrap)
    val objSchema: Schema[DropRate] = objectSchema(id, dv => extractDouble(dv).flatMap(DropRate.make), dr => dvDouble(dr.unwrap))

    implicit val schema: Schema[DropRate] = primSchema
  }

  type ResponseTime = ResponseTime.Type
  object ResponseTime extends Newtype[Double] {
    override inline def validate(input: Double): Boolean = input > 0
    val id = TypeId.nominal[ResponseTime]("ResponseTime", makeOwner(Seq("zio", "blocks", "schema"), Seq("NeotypeSupportSpec")), Nil)

    val primSchema: Schema[ResponseTime] = primitiveSchema(id, Schema[Double], ResponseTime.make, _.unwrap)
    val objSchema: Schema[ResponseTime] = objectSchema(id, dv => extractDouble(dv).flatMap(ResponseTime.make), rt => dvDouble(rt.unwrap))

    implicit val schema: Schema[ResponseTime] = primSchema
  }

  type EmojiDataId = EmojiDataId.Type
  object EmojiDataId extends Subtype[Int] {
    val id = TypeId.nominal[EmojiDataId]("EmojiDataId", makeOwner(Seq("zio", "blocks", "schema"), Seq("NeotypeSupportSpec")), Nil)

    val primSchema: Schema[EmojiDataId] = primitiveSchema(id, Schema[Int], EmojiDataId.make, identity)
    val objSchema: Schema[EmojiDataId] = objectSchema(id, dv => extractInt(dv).flatMap(EmojiDataId.make), e => dvInt(e))

    implicit val schema: Schema[EmojiDataId] = primSchema
  }

  // Explicit Implicits
  // For direct fields, we use primitive schemas (defined as implicit in objects)
  implicit val nameSchema: Schema[Name] = Name.schema
  implicit val kilogramSchema: Schema[Kilogram] = Kilogram.schema
  implicit val meterSchema: Schema[Meter] = Meter.schema
  implicit val idSchema: Schema[Id] = Id.schema
  implicit val dropRateSchema: Schema[DropRate] = DropRate.schema
  implicit val responseTimeSchema: Schema[ResponseTime] = ResponseTime.schema
  implicit val emojiDataIdSchema: Schema[EmojiDataId] = EmojiDataId.schema

  implicit val rtCt: scala.reflect.ClassTag[ResponseTime] = scala.reflect.ClassTag.Double.asInstanceOf[scala.reflect.ClassTag[ResponseTime]]

  // For Options, we MUST use Object-based schemas (using objSchema)
  implicit val optionMeterSchema: Schema[Option[Meter]] = Schema.option(Meter.objSchema)
  implicit val optionIdSchema: Schema[Option[Id]] = Schema.option(Id.objSchema)
  // Also provide others if tests need them
  implicit val optionNameSchema: Schema[Option[Name]] = Schema.option(Name.objSchema)
  implicit val optionKilogramSchema: Schema[Option[Kilogram]] = Schema.option(Kilogram.objSchema)
  implicit val optionEmojiDataIdSchema: Schema[Option[EmojiDataId]] = Schema.option(EmojiDataId.objSchema)
  
  // Arrays uses Primitive Double schema, which is consistent with Array[Double]
  implicit val arrayOfDoubleSchema: Schema[Array[Double]] = Schema.derived[Array[Double]]
  implicit val arrayResponseTimeSchema: Schema[Array[ResponseTime]] = {
    // Manually construct Sequence schema to ensure element schema is ResponseTime.primSchema (Wrapper)
    // This allows optics like 'wrapped' to work on elements.
    // The binding uses Array[Double] because ResponseTime is opaque Double.
    val element = ResponseTime.primSchema
    val doubleArrayReflect = Schema.derived[Array[Double]].reflect.asInstanceOf[Reflect.Sequence[Binding, Double, Array]]
    new Schema(
      new Reflect.Sequence(
        element.reflect,
        doubleArrayReflect.id.asInstanceOf[TypeId[Array[ResponseTime]]], 
        // We cast the standard array binding for Double to work with ResponseTime
        // This is safe because Array[ResponseTime] == Array[Double] at runtime
        doubleArrayReflect.seqBinding.asInstanceOf[Binding.Seq[Array, ResponseTime]]
      )
    )
  }

  case class Planet(name: Name, mass: Kilogram, radius: Meter, distanceFromSun: Option[Meter])
  object Planet extends CompanionOptics[Planet] {
    implicit val schema: Schema[Planet] = Schema.derived[Planet]

    val name: Lens[Planet, Name]                     = $(_.name)
    val mass: Lens[Planet, Kilogram]                 = $(_.mass)
    val radius: Lens[Planet, Meter]                  = $(_.radius)
    val distanceFromSun: Lens[Planet, Option[Meter]] = $(_.distanceFromSun)
    val name_wrapped: Optional[Planet, String]       = $(_.name.wrapped[String])
  }

  case class Stats(id: Option[Id], dropRate: DropRate, responseTimes: Array[ResponseTime]) {
    override def equals(obj: Any): Boolean = obj match {
      case that: Stats =>
        this.id == that.id && 
        this.dropRate == that.dropRate && java.util.Arrays.equals(
          this.responseTimes.asInstanceOf[Array[Double]],
          that.responseTimes.asInstanceOf[Array[Double]]
        )
      case _ => false
    }
    override def hashCode(): Int =
      (id.hashCode * 31 + dropRate.hashCode) * 31 + java.util.Arrays.hashCode(responseTimes.asInstanceOf[Array[Double]])
  }
  object Stats extends CompanionOptics[Stats] {
    implicit val schema: Schema[Stats] = Schema.derived[Stats]

    val id_some_value: Optional[Stats, Id]              = $(_.id.when[Some[Id]].value)
    val dropRate_wrapped: Optional[Stats, Double]       = $(_.dropRate.wrapped[Double])
    val responseTimes_wrapped: Traversal[Stats, Double] = $(_.responseTimes.each.wrapped[Double])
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

  inline given newTypeSchema[A, B](using newType: Newtype.WithType[A, B], schema: Schema[A]): Schema[B] =
    Schema.derived[B].wrap[A](newType.make, newType.unwrap)

  def spec: Spec[TestEnvironment, Any] = suite("NeotypeSupportSpec")(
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
          TypeId.nominal[Name](
            "Name",
            Owner(List(Owner.Package("zio"), Owner.Package("blocks"), Owner.Package("schema"), Owner.Term("NeotypeSupportSpec"))),
            Nil
          )
        )
      ) &&
      assert(Planet.distanceFromSun.focus.id)(
        equalTo(
          TypeId.option(
            TypeId.nominal[Meter](
              "Meter",
              Owner(List(Owner.Package("zio"), Owner.Package("blocks"), Owner.Package("schema"), Owner.Term("NeotypeSupportSpec"))),
              Nil
            )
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
    test("derive schemas for options with newtypes and subtypes") {
      // Use implicit Schemas that we defined (Object-based for Options)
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
            TypeId.nominal[Name](
              "Name",
              Owner(List(Owner.Package("zio"), Owner.Package("blocks"), Owner.Package("schema"), Owner.Term("NeotypeSupportSpec"))),
              Nil
            )
          )
        )
      ) &&
      assert(schema2.reflect.id)(
        equalTo(
          TypeId.option(
            TypeId.nominal[Kilogram](
              "Kilogram",
              Owner(List(Owner.Package("zio"), Owner.Package("blocks"), Owner.Package("schema"), Owner.Term("NeotypeSupportSpec"))),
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
      assert(schema4.fromDynamicValue(schema4.toDynamicValue(value4)))(isRight(equalTo(value4)))
    },
    test("derive schemas for cases classes and collections with newtypes for primitives") {
      val value         = Stats(Some(Id(123)), DropRate(0.5), Array(ResponseTime(0.1), ResponseTime(0.23)))
      val invalidValue1 = Stats(None, DropRate.unsafeMake(2), Array.empty[ResponseTime])
      val invalidValue2 = Stats(None, DropRate(0.5), Array(ResponseTime.unsafeMake(-1.0)))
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
                ExpectationMismatch(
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
                ExpectationMismatch(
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
