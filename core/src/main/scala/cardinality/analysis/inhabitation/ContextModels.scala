package cardinality.analysis.inhabitation

import scala.util.boundary
import scala.util.boundary.{break, Label}

import Inhabitation.{Head, Shape}
import Shape.*

/** Whether a context has a two-valued model: each value read as a truth value, every one true.
  *
  * Every rule of the solver keeps truth: a product is all its fields, a sum one of its
  * alternatives, a function its result where its parameters hold, a polymorphic member each
  * instance, a package the witness it is opened at. So from a context with a model no derivation
  * reaches the empty sum, which is false, and a cut below that absurdity goal hides no proof of it
  * (`GoalSolver`).
  *
  * Free atoms are true. An application of a constructor the context leaves free is read twice, each
  * reading over the whole context: every application true, or each true when its arguments are
  * (there each argument must be an atom or a free application of such keys: a nominal key's truth
  * is not its arguments'). A polymorphic member holds for every valuation of its binders' atoms and
  * applications, a package for one. Evidence, constructor names, a quantifier's application over an
  * inner binder, more than `MaxOccurrences` binder occurrences and more than `MaxSteps` steps give
  * up: no model, the cap stays.
  */
private[inhabitation] object ContextModels {

  private val MaxOccurrences = 10
  private val MaxSteps = 100000
  private val Nothing = "scala.Nothing"

  def satisfiable(shapes: List[Shape]): Boolean =
    !shapes.exists(Shape.exists(_) {
      case _: Evidence | _: Constructor => true
      case _                            => false
    }) && List(false, true).exists(byArguments => new Model(byArguments).holds(shapes))

  final private class Model(byArguments: Boolean) {
    private var steps = 0

    def holds(shapes: List[Shape]): Boolean =
      boundary(shapes.forall(truth(_, Map.empty)))

    private def truth(
        shape: Shape,
        valuation: Map[Shape, Boolean]
    )(using Label[Boolean]): Boolean = {
      steps += 1
      if (steps > MaxSteps) break(false)
      shape match {
        case atom: Atom               => valuation.getOrElse(atom, true)
        case Product(fields)          => fields.forall(truth(_, valuation))
        case Sum(alternatives)        => alternatives.exists(truth(_, valuation))
        case Function(parameters, to) =>
          !parameters.forall(truth(_, valuation)) || truth(to, valuation)
        case Repeated(_)        => true
        case Ground(_, size)    => !size.isZero
        case Singleton(_, None) => true
        // A reference's own type holds, and so must the value it is read as.
        case Singleton(_, Some(read)) => truth(read, valuation) || break(false)
        case Poly(binders, body)      =>
          valuations(binders.map(_.id).toSet, body).forall(v => truth(body, valuation ++ v))
        case Existential(witnesses, body) =>
          valuations(witnesses.toSet, body).exists(v => truth(body, valuation ++ v))
        case applied: Applied => valuation.getOrElse(applied, application(applied, valuation))
        case _: Evidence | _: Constructor => break(false)
      }
    }

    private def application(applied: Applied, valuation: Map[Shape, Boolean])(using
        Label[Boolean]
    ): Boolean = applied.head match {
      case Shape.Meet         => applied.arguments.forall(truth(_, valuation))
      case Head.Nominal(name) => name != Nothing
      case Head.Rigid(_)      =>
        !byArguments || applied.arguments.forall(key =>
          (keyed(key) || break(false)) && truth(key, valuation)
        )
    }

    private def keyed(shape: Shape): Boolean = shape match {
      case _: Atom                      => true
      case Applied(Head.Rigid(_), keys) => keys.forall(keyed)
      case _                            => false
    }

    // Every valuation of the quantified atoms and applications in `body`, each independently.
    private def valuations(names: Set[String], body: Shape)(using
        Label[Boolean]
    ): Iterator[Map[Shape, Boolean]] = {
      val found = occurrences(names, body, Set.empty).distinct
      if (found.size > MaxOccurrences) break(false)
      Iterator.range(0, 1 << found.size).map { bits =>
        found.zipWithIndex.map((shape, i) => shape -> ((bits >> i & 1) == 1)).toMap
      }
    }

    private def occurrences(names: Set[String], shape: Shape, inner: Set[String])(using
        Label[Boolean]
    ): List[Shape] = {
      val own = shape match {
        case atom @ Atom(id) if names(id) && !inner(id)                         => List(atom)
        case applied @ Applied(Head.Rigid(id), keys) if names(id) && !inner(id) =>
          if (keys.exists(mentions(_, inner))) break(false) else List(applied)
        case _ => Nil
      }
      val bound = shape match {
        case Poly(binders, _)          => inner ++ binders.map(_.id)
        case Existential(witnesses, _) => inner ++ witnesses
        case _                         => inner
      }
      own ++ Shape.children(shape).flatMap(occurrences(names, _, bound))
    }

    private def mentions(shape: Shape, names: Set[String]): Boolean =
      Shape.exists(shape) {
        case Atom(id)                   => names(id)
        case Applied(Head.Rigid(id), _) => names(id)
        case _                          => false
      }

  }

}
