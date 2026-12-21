package cardinality.compiled

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.{Binder, Shape}
import cardinality.analysis.inhabitation.PolymorphicMembers
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Symbols.*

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
      .map(Some(_))
      // Estimate: the member left out of its record, a guess (an input record observes less, a
      // result record's member may have been the one that could not be built).
      .left
      .flatMap(why =>
        Estimates
          .fallback(
            s"a polymorphic capability read as absent from its record: ${method.name}, $why"
          )(
            None
          )
          .toRight(Uncovered(why))
      )
  } yield closed.filter(_ => output != Shape.Product(Nil))

  // A capability's own type parameters, each under the identity `PolymorphicMembers.close` looks
  // for: the member's own atom, or a rigid constructor for an `F[_]`, with the bounds it declares.
  private def polymorphic(method: TermSymbol, parameters: List[Symbol])(using Context) =
    Traversals.sequence(parameters.map { symbol =>
      val parameter = symbol.asInstanceOf[TypeParamSymbol]
      val (name, bounds) = (parameter.name.toString, parameter.declaredBounds)
      // Any constructor here is read as rigid: a bound or a variance `Shapes.binder` refuses is
      // not read yet, under its own reason.
      val read = Shapes.binder(method, parameter).left.map {
        case Unread.Refused(why) => Uncovered(why)
        case uncovered           => uncovered
      }
      read.map { read =>
        // A rigid constructor's bounds are a type lambda's, which `Shapes.binder` checked.
        val proper = !read.isInstanceOf[Shape.Constructor]
        val declared = PolymorphicMembers.Declared(
          name,
          lower = proper && !bounds.low.isSameType(defn.NothingType),
          upper = proper && !bounds.high.isSameType(defn.AnyType),
          view = false
        )
        val id = Binder(method.displayFullName, name).id
        (symbol, if (proper) Shape.Atom(id) else Shape.Constructor(id), declared)
      }
    })

}
