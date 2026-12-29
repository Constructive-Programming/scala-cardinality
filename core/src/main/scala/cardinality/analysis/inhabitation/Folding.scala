package cardinality.analysis.inhabitation

import scala.PartialFunction.condOpt

import GoalSolver.{Reading, Value}
import Inhabitation.{Binder, Head, Shape}
import MappingMembers.{marked, Mapped}
import Shape.*

/** The laws of a fold (capabilities PB9), assumed of a member `∀A B. F[A] → B → ((B, A) → B) → B`,
  * its elements in either order, `F` a rigid constructor (register D62).
  *
  * By parametricity it is a list, `∀B. B → ((B, A) → B) → B ≅ List[A]`, and one with no first `B`
  * (`reduceLeftTo`) a list that is not empty. The laws say that all of them give one list. So a
  * source of `F` is the elements it holds, then itself: `F[A] ≅ List[A] × F°[A]`, the source mapped
  * as any is (`MappingMembers`).
  */
private[inhabitation] object Folding {

  // What the path of an action keeps of the folds it was read with: the fewest elements.
  private val Kept = List("list" -> 0, "filled" -> 1)

  /** The constructor a member folds and the fewest elements it says there are, or an action does.
    */
  def of(value: Value): Option[(String, Int)] = value.path match {
    case Mapped :: head :: kept :: Nil => Kept.toMap.get(kept).map(head -> _)
    case _                             => member(value.typed)
  }

  private def member(typed: Shape): Option[(String, Int)] = condOpt(typed) {
    case Function(Applied(Head.Rigid(f), List(A)) :: start :: List(Function(step, B)), B)
        if (step == List(A, B) || step == List(B, A)) && Least.contains(start) =>
      f -> Least(start)
  }

  // The binders of a member, as they are met, and what a fold starts with.
  private val A = Atom("0")
  private val B = Atom("1")
  private val Least = Map[Shape, Int](B -> 0, Function(List(A), B) -> 1)

  /** The elements a source holds, of the type its key names, then the source. */
  def contents(head: String, least: Int, values: Shape => Option[Shape])(
      keys: List[Shape]
  ): Option[Shape] = condOpt(keys) {
    case List(key) =>
      Traversing.held(key, values).map { element =>
        val list = Repeated(element, rigid(marked(head), keys))
        if (least == 0) list else Product(List(element, list))
      }
  }.flatten

  /** What gives a value of a constructor from a source: itself, or it mapped. */
  def action(head: String, least: Int, maps: Boolean): Value = {
    val from :: to =
      List("from", "to").take(if (maps) 2 else 1).map(Binder(s"$head.map", _)): @unchecked
    val (x, y) = (Atom(from.id), Atom(to.headOption.getOrElse(from).id))
    val source = rigid(marked(head), List(x))
    Value(
      List(Mapped, head, Kept(least)._1),
      Poly(from :: to, Function(source :: to.map(_ => Function(List(x), y)), rigid(head, List(y)))),
      Reading.Read
    )
  }

}
