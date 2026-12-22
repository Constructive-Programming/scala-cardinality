package tastyquery

import tastyquery.Modifiers.Variance
import tastyquery.Symbols.{TypeMemberSymbol, TypeParamSymbol}
import tastyquery.Trees.PolyTypeDefinitionTree
import tastyquery.Types.TypeLambda

/** What tasty-query keeps private: whether a higher-kinded type parameter declares a variance on a
  * parameter of its own (`F[+_]`, `F[-_]`), as its bound's type lambda or its tree records it (a
  * method's own parameter keeps it in the tree alone).
  */
object Variances {

  def variant(parameter: TypeParamSymbol): Boolean = {
    val inLambda = parameter.declaredBounds.high match {
      case lambda: TypeLambda =>
        lambda.typeLambdaParams.exists(_.declaredVariance != Variance.Invariant)
      case _ => false
    }
    val inTree = parameter.tree.exists {
      case defined: Trees.TypeParam => declaredIn(defined.bounds)
      case _                        => false
    }
    inLambda || inTree
  }

  /** Whether a bound is a type lambda that declares no variance on its parameters (an abstract type
    * member `F[_]`, not `F[+_]`).
    */
  def invariant(bound: Types.Type): Boolean = bound match {
    case lambda: TypeLambda =>
      lambda.typeLambdaParams.forall(_.declaredVariance == Variance.Invariant)
    case _ => false
  }

  /** Whether an abstract type member declares a variance on a parameter of its own (`F[+_]`), which
    * its tree's parameters carry where its bound's lambda does not.
    */
  def variant(member: TypeMemberSymbol): Boolean = member.tree.exists(t => declaredIn(t.rhs))

  private def declaredIn(definition: Trees.TypeDefinitionTree): Boolean = definition match {
    case PolyTypeDefinitionTree(params, _) => params.exists(p => DeclaredVariance(p.symbol))
    case _                                 => false
  }

}
