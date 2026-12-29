package cardinality.analysis.inhabitation

import scala.PartialFunction.cond

import Inhabitation.{Head, Shape}
import Inhabitation.Shape.*

/** A sufficient, not necessary, certificate for higher-order application: capabilities must stay in
  * the atom/product/ordinary-arrow fragment, functional arguments must be first-order with atomic
  * leaf results, and every higher-order head must have an atomic terminal result absent from all
  * callable inputs (including functional argument codomains).
  *
  * An application of a rigid constructor is atomic too, terminal where no input mentions the
  * constructor, but in the key of a source (`MappingMembers`), which no such application builds
  * where no input is any type; a closed type is data, built from its literals and split. A
  * polymorphic member is its type: a goal fixes its binders, so its result may not be one of them.
  */
private[cardinality] object TerminalHigherOrder {

  def certified(environment: List[Shape]): Boolean = {
    val calls = environment.map(opened).collect {
      case (own, f: Function) =>
        own -> Shape.uncurried.get(f)
    }
    val higher = calls.filter(_._2._1.exists(Shape.functionPrism.getOption(_).nonEmpty))
    lazy val inputs = calls.flatMap(_._2._1)
    lazy val inputAtoms = inputs.flatMap(_.atoms).toSet
    lazy val any = calls.exists {
      case (own, (parameters, _)) =>
        parameters.exists(cond(_) { case Atom(id) => own(id) })
    }
    def feeds(head: String)(input: Shape) =
      mentions(input, Set(head)) && (any || !MappingMembers.isSource(input))
    environment.forall(shape => readable(opened(shape)._2, allowFunctionalInput = true)) &&
    higher.nonEmpty && higher.forall {
      case (own, (_, Atom(id)))                   => !own(id) && !inputAtoms(id)
      case (_, (_, Applied(Head.Rigid(head), _))) => !inputs.exists(feeds(head))
      case _                                      => false
    }
  }

  private def opened(shape: Shape): (Set[String], Shape) = shape match {
    case Poly(binders, body) => binders.map(_.id).toSet -> body
    case other               => Set.empty -> other
  }

  private def readable(shape: Shape, allowFunctionalInput: Boolean): Boolean = shape match {
    case f: Function =>
      val (parameters, result) = Shape.uncurried.get(f)
      parameters.forall(p =>
        if (allowFunctionalInput) readable(p, allowFunctionalInput = false)
        else data(p)
      ) &&
      (if (!allowFunctionalInput || parameters.exists(Shape.functionPrism.getOption(_).nonEmpty))
         atomic(result)
       else data(result))
    case other => data(other)
  }

  private def atomic(shape: Shape): Boolean = cond(shape) {
    case _: Atom | Applied(_: Head.Rigid, _) => true
  }

  private def data(shape: Shape): Boolean = shape match {
    case Product(fields) => fields.forall(data)
    case other           => atomic(other) || ClosedSpaces.closed(other)
  }

}
