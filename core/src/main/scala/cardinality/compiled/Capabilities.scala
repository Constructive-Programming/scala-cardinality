package cardinality.compiled

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.{Binder, Shape}
import cardinality.analysis.inhabitation.PolymorphicMembers
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Symbols.*
import tastyquery.Trees.DefDef
import tastyquery.Types.AppliedType

/** A capability's own type parameters, read for a member a record declares (`Shapes.member`) and
  * for one it inherits (`Receivers`) alike.
  */
private[compiled] object Capabilities {
  import Unread.Uncovered

  // A method capability: one function from its parameters to its result, which `result` and
  // `inputs` read with its own type parameters bound, as `PolymorphicMembers.close`
  // binds them; a one-valued result supplies nothing, whatever its inputs are.
  def method(method: TermSymbol, own: List[Symbol], env: Shapes.Env)(using
      Context
  )(
      result: Shapes.Env => Either[Unread, Shape],
      inputs: Shapes.Env => Either[Unread, List[Shape]]
  ): Either[Unread, Option[Shape]] = for {
    typed <- polymorphic(method, own)
    inside = env.copy(binders = env.binders ++ typed.map((p, shape, _) => p -> shape))
    output <- result(inside)
    read <- if (output == Shape.Product(Nil)) Right(Nil) else inputs(inside)
    closed <- PolymorphicMembers
      .close(method.displayFullName, typed.map(_._3), Shape.Function(read, output))
      .filterOrElse(
        !PolymorphicMembers.traverses(_) || Traversed.ordered(method),
        s"polymorphic capability binder of a member that observes no order: ${method.name}"
      )
      .map(Some(_))
      // Estimate: the member left out of its record, a guess (an input record observes less, a
      // result record's member may have been the one that could not be built).
      .left
      .flatMap(why =>
        Estimates
          .fallback(PolymorphicMembers.absent(method.name.toString, why))(None)
          .toRight(Uncovered(why))
      )
  } yield closed.filter(_ => output != Shape.Product(Nil))

  /** Whether a member restates the others of its class, so that it observes nothing they do not:
    * concrete, its body builds what it gives from the class's other members and what the caller
    * gives, and an override agrees with the body it replaces (register D60). It gives
    *
    *   - a value of a constructor `G` of the caller's: cats' `foldM[G[_], A, B](…)(implicit G:
    *     Monad[G]): G[B]`;
    *   - a new instance of its class: `reverse: Semigroup[A] = new Semigroup[A] { … }`,
    *     `compose[G[_]: Applicative]: Applicative[[A] =>> F[G[A]]]`.
    */
  def derived(member: TermSymbol)(using Context): Boolean =
    // What it overrides is not known where a parent of its class is not on the classpath.
    !member.isAbstractMember && (member :: util
      .Try(member.allOverriddenSymbols.toList)
      .getOrElse(Nil))
      .flatMap(_.tree)
      .exists { case d: DefDef => restates(d); case _ => false }

  private def restates(d: DefDef)(using Context): Boolean = d.rhs.exists { body =>
    val result = d.resultTpt.toType.dealias
    def chosen = result match {
      case applied: AppliedType =>
        World.mentioned(applied.tycon, Shapes.typeParameters(d).toSet).nonEmpty
      case _ => false
    }
    chosen || World.classNamed(result).contains(d.symbol.owner) && Factories.fresh(body)
  }

  // A capability's own type parameters, each under the identity `PolymorphicMembers.close` looks
  // for: the member's own atom, or a rigid constructor for an `F[_]`, with the bounds it declares.
  private def polymorphic(method: TermSymbol, parameters: List[Symbol])(using Context) =
    Traversals.sequence(parameters.map { symbol =>
      val parameter = symbol.asInstanceOf[TypeParamSymbol]
      val (name, bounds) = (parameter.name.toString, parameter.declaredBounds)
      // Any constructor here is read as rigid: a bound or a variance `Shapes.binder` refuses is
      // not read yet, under its own reason.
      val read = Unread.settled(Shapes.binder(method, parameter)).left.map {
        case Unread.Refused(why) => Uncovered(why)
        case uncovered           => uncovered
      }
      read.map { read =>
        // A rigid constructor's bounds are a type lambda's, which `Shapes.binder` checked.
        val proper = !read.isInstanceOf[Shape.Constructor]
        val declared = PolymorphicMembers.Declared(
          name,
          lower = proper && !bounds.low.isSameType(defn.NothingType),
          upper = proper && !bounds.high.isSameType(defn.AnyType)
        )
        val id = Binder(method.displayFullName, name).id
        (symbol, if (proper) Shape.Atom(id) else Shape.Constructor(id), declared)
      }
    })

}
