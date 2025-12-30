package zio.blocks.schema

import scala.quoted._

object TypeIdMacros {
  def deriveMacro[A <: AnyKind: Type](using Quotes): Expr[TypeId[A]] = {
    import quotes.reflect._

    val tpe = TypeRepr.of[A]
    val typeSymbol = tpe.typeSymbol

    def getOwner(sym: Symbol): Expr[Owner] = {
      var owner = sym.owner
      var segments = List.empty[Expr[Owner.Segment]]

      while (owner != Symbol.noSymbol && owner != defn.RootClass) {
        val name = owner.name
        val segment = 
          if (owner.flags.is(Flags.Package)) '{ Owner.Package(${Expr(name)}) }
          else if (owner.flags.is(Flags.Module)) '{ Owner.Term(${Expr(name.stripSuffix("$"))}) }
          else if (owner.flags.is(Flags.Method)) '{ Owner.Term(${Expr(name)}) }
          else '{ Owner.Type(${Expr(name)}) }
        
        segments = segment :: segments
        owner = owner.owner
      }
      '{ Owner(List(${Varargs(segments)}: _*)) }
    }

    def getTypeParams(sym: Symbol): Expr[List[TypeParam]] = {
      // Handle type parameters of the class/trait/type
      // Note: for TypeRepr.of[List[Int]], typeSymbol is List. 
      // We want the type parameters of List (A), not the arguments (Int).
      
      val params = sym.typeMembers.filter(_.isTypeParam).sortBy(_.name) // sorting might be needed checking definition order?
      // actually sym.typeParams gives strict order
      val strictParams = sym.declaredTypes 

      val paramExprs = strictParams.zipWithIndex.map { case (p, idx) =>
        '{ TypeParam(${Expr(p.name)}, ${Expr(idx)}) }
      }
      '{ List(${Varargs(paramExprs)}: _*) }
    }

    def deriveRec(t: TypeRepr): Expr[TypeId[A]] = {
      val sym = t.typeSymbol
      if (sym != Symbol.noSymbol) {
        val name = Expr(sym.name)
        val owner = getOwner(sym)
        val typeParams = getTypeParams(sym)
        '{ TypeId.nominal[A]($name, $owner, $typeParams) }
      } else {
        t match {
          case OrType(_, _) =>
            val name = Expr("|")
            val owner = '{ Owner.Root }
            val typeParams = '{ List.empty[TypeParam] }
            '{ TypeId.nominal[A]($name, $owner, $typeParams) }
          case AndType(left, _) =>
            deriveRec(left)
          case AppliedType(tycon, _) =>
            deriveRec(tycon)
          case _ =>
             report.errorAndAbort(s"Cannot derive TypeId for type ${t.show} which has no symbol.")
        }
      }
    }

    deriveRec(tpe)
  }
}
