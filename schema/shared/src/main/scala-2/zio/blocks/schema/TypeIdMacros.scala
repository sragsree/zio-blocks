package zio.blocks.schema

import scala.reflect.macros.blackbox
import scala.reflect.NameTransformer

object TypeIdMacros {
  def deriveMacro[A: c.WeakTypeTag](c: blackbox.Context): c.Expr[TypeId[A]] = {
    import c.universe._

    val tpe = weakTypeOf[A]

    def getOwner(sym: Symbol): Tree = {
      var owner = sym.owner
      var segments = List.empty[Tree]
      
      while (owner != NoSymbol && owner != definitions.RootClass) {
        val name = NameTransformer.decode(owner.name.toString)
        if (owner.isPackage) {
           segments = q"Owner.Package($name)" :: segments
        } else if (owner.isModule || owner.isModuleClass) {
           val n = if (name.endsWith(".type")) name.dropRight(5) else name // Naive stripping
           segments = q"Owner.Term($n)" :: segments 
        } else if (owner.isClass || owner.isType) {
           segments = q"Owner.Type($name)" :: segments
        }
        owner = owner.owner
      }
      q"Owner(List(..$segments))"
    }

    def getTypeParams(tpe: Type): Tree = {
       // This is tricky. TypeId expects TypeParams definition, not arguments?
       // TypeId definition: 
       //   def typeParams: List[TypeParam] 
       // Final case class TypeParam(name: String, index: Int)
       
       // If A is `List[Int]`, typeParams of the *type* List[Int] is empty?
       // Or does it mean the type parameters of the class `List`?
       // TypeId seems to describe the "Identity of a type or type constructor".
       // If A is `List[Int]`, it is an Applied type. 
       // But `TypeId` structure has `typeParams`.
       // Inspecting the user-provided examples:
       //   val listId: TypeId[List] = nominal[List]("List", ..., List(A)) 
       //   This is for the type constructor.
       //   val listIntType: TypeRepr = Applied(Ref(listId), List(intType))
       
       // So if I call `derive[List[Int]]`, what should I return?
       // `TypeId[List[Int]]`?
       // If `TypeId` describes the *type definition*, then `TypeId[List[Int]]` is weird if `TypeId` is about the constructor `List`.
       // However, the user provided: `def derive[A <: AnyKind]: TypeId[A]`.
       // `AnyKind` suggests it supports constructors.
       // If I call `derive[List]`, A is `List`. `tpe.typeParams` gives `A`.
       // If I call `derive[Int]`, A is `Int`. `typeParams` is Nil.
       
       val typeParams = tpe.typeSymbol.asType.typeParams
       val paramTrees = typeParams.zipWithIndex.map { case (sym, idx) =>
         val name = NameTransformer.decode(sym.name.toString)
         q"TypeParam($name, $idx)"
       }
       q"List(..$paramTrees)"
    }

    val name = NameTransformer.decode(tpe.typeSymbol.name.toString)
    val owner = getOwner(tpe.typeSymbol)
    val typeParams = getTypeParams(tpe)

    // For now, assume NominalImpl. Support for Alias/Opaque detection needs more work 
    // but this covers the main requirement of replacing simple TypeName.
    // Also, we cast to TypeId[A] because construction is untyped (TypeId[Nothing] subclass).
    
    // Note: TypeId.nominal returns TypeId[A], so we can use that.
    
    q"TypeId.nominal[$tpe]($name, $owner, $typeParams)"
  }
}
