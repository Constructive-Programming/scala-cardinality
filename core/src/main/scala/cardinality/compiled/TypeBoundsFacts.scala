package cardinality.compiled

import tastyquery.Contexts.*
import tastyquery.Symbols.*
import tastyquery.Types.*

/** What a type parameter's or abstract type member's declared bounds say (`Shapes` exports them).
  */
private[compiled] object TypeBoundsFacts {

  // Bounds any type constructor of proper, unbounded parameters meets: `[X] =>> Any`
  // above, nothing below (written as a lambda too, on a method's own parameter).
  def rigidBounds(bounds: TypeBounds)(using Context): Boolean = {
    val bottom = bounds.low match {
      case lambda: TypeLambda => lambda.resultType.isSameType(defn.NothingType)
      case low                => low.isSameType(defn.NothingType)
    }
    bottom && (bounds.high match {
      case lambda: TypeLambda =>
        lambda.paramTypeBounds.forall(unbounded) && lambda.resultType.isSameType(defn.AnyType)
      case _ => false
    })
  }

  /** Whether a type parameter declares a variance on a parameter of its own (`F[+_]`). */
  def variant(parameter: Symbol): Boolean = parameter match {
    case declared: TypeParamSymbol => tastyquery.Variances.variant(declared)
    case _                         => false
  }

  // The bounds of a proper type parameter: no type lambda above or below.
  def proper(bounds: TypeBounds): Boolean =
    !bounds.high.isInstanceOf[TypeLambda] && !bounds.low.isInstanceOf[TypeLambda]

  /** The bounds of an abstract type member; none for any other. */
  def bounds(member: TypeMemberSymbol): Option[TypeBounds] = member.typeDef match {
    case TypeMemberDefinition.AbstractType(bounds) => Some(bounds)
    case _                                         => None
  }

  /** Whether an abstract type member is bounded (its bound is a proof, `Bounds`). */
  def bounded(member: TypeMemberSymbol)(using Context): Boolean =
    bounds(member).exists(!unbounded(_))

  /** Whether an abstract type member says nothing of what it stands for: unbounded, or an invariant
    * `F[_]` of unbounded parameters.
    */
  def free(member: TypeMemberSymbol)(using Context): Boolean = bounds(member).exists { b =>
    // Without a tree a declared variance is not seen: such a member is not free.
    unbounded(b) || rigidBounds(b) && tastyquery.Variances.invariant(b.high) &&
    member.tree.nonEmpty && !tastyquery.Variances.variant(member)
  }

  /** Bounds any type meets. */
  def unbounded(bounds: TypeBounds)(using Context): Boolean =
    bounds.low.isSameType(defn.NothingType) && bounds.high.isSameType(defn.AnyType)

}
