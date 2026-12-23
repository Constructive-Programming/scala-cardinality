package cardinality.compiled

import scala.util.Try

import cardinality.types.Traversals
import tastyquery.Contexts.Context
import tastyquery.Names.TypeName
import tastyquery.Symbols.*
import tastyquery.Types.*

/** A refinement that sets abstract type members of an open template (`Ops[F, A] { type T = G }`): a
  * value of it is a value of the template whose members see `T` as `G`.
  *
  * Read where every declaration of the member's name along the template's parents is an abstract
  * type whose bounds hold the type it is set to: then a class extending the template may set it so.
  */
private[compiled] object SetMembers {

  /** The template a refinement names, its arguments, and the type each member set has. */
  def of(world: World, refined: TypeRefinement)(using
      Context
  ): Option[(ClassSymbol, List[Type], Map[Symbol, Type])] =
    for {
      (ref, written, aliases) <- chain(refined)
      c <- ref.optSymbol.collect { case c: ClassSymbol if open(world, c) => c }
      arguments <- Traversals.defined(written.map {
        case t: Type => Some(t)
        case _       => None
      })
      set <- Traversals.defined(aliases.map((name, tpe) => members(c, refined, name, tpe)))
    } yield (c, arguments, set.flatten.toMap)

  // The class named, and what each refinement of the chain sets, none twice.
  private def chain(tpe: Type)(using
      Context
  ): Option[(TypeRef, List[TypeOrWildcard], List[(TypeName, Type)])] =
    PathTypes.follow(tpe) match {
      case r: TypeRefinement =>
        r.refinedBounds match {
          case TypeAlias(alias) =>
            chain(r.parent).collect {
              case (ref, arguments, set) if !set.exists(_._1 == r.refinedName) =>
                (ref, arguments, (r.refinedName -> alias) :: set)
            }
          case _ => None
        }
      case World.Named(ref, arguments) => Some((ref, arguments, Nil))
      case _                           => None
    }

  // A trait or abstract class of the program a class may extend.
  private def open(world: World, c: ClassSymbol): Boolean =
    (c.isTrait || c.isAbstractClass) && !c.isEnum && !Shapes.isFamily(c) && !Shapes.isFinal(c) &&
      world.library(c).isEmpty && (world.ofModule(c) || world.readByDeclaration(c))

  // The declarations of `name` in `c` and its parents, each set to `tpe`.
  private def members(
      c: ClassSymbol,
      refined: TypeRefinement,
      name: TypeName,
      tpe: Type
  )(using Context): Option[List[(Symbol, Type)]] =
    Traversals.defined((c :: World.ancestors(c)).flatMap(_.getDecl(name)).map {
      case member: TypeMemberSymbol
          if member.isAbstractMember && !member.isPrivate && holds(member, refined, tpe) =>
        Some(member -> tpe)
      case _ => None
    })

  // Whether a type is within a member's bounds, as the refined template sees them.
  private def holds(member: TypeMemberSymbol, refined: TypeRefinement, tpe: Type)(using
      Context
  ): Boolean = Try {
    val bounds = member.boundsAsSeenFrom(base(refined))
    bounds.low.isSubType(tpe) && tpe.isSubType(bounds.high)
  }.getOrElse(false)

  private def base(tpe: Type): Type = tpe match {
    case r: TypeRefinement => base(r.parent)
    case other             => other
  }

}
