package cardinality.analysis.inhabitation

import scala.PartialFunction.condOpt

import cardinality.types.Traversals

import GoalSolver.{producerPaths, Producer, Value}
import Inhabitation.{Head, Shape}
import MappingMembers.{marked, Mapped}
import Shape.*

/** What a fold or a traversal tells of the values a monad's or an applicative's laws sequence
  * (capabilities PB10, register D63): their elements, `least` at the fewest, and with a traversal
  * what puts others in their places.
  *
  * No law says what a run of several sources holds. So each source, run again and again, gives
  * infinitely many lists that say nothing of each other, and `pure` one, of some length.
  */
final private[inhabitation] case class Holds(least: Int, refills: Boolean) {

  /** What the path of an action keeps of it. */
  def tags: List[String] = List(Holds.Held, s"$least", s"$refills")

  private def contents(head: String)(element: Shape): Shape =
    if (refills) Traversing.contents(head, least)(element)
    else if (least == 0) Repeated(element)
    else Product(List(element, Repeated(element)))

  /** The values a source gives beside itself, `None` where what it holds is not known. */
  def of(head: String, values: Shape => Option[Shape])(source: Value): Option[List[Value]] =
    Traversals.defined(
      for {
        case (Producer(parameters, Applied(Head.Rigid(from), List(key))), index) <-
          producerPaths(source.shape).zipWithIndex
        if from == marked(head) && key != Sum(Nil)
      } yield Traversing
        .held(key, values)
        .map(element =>
          Value(
            source.path :+ s"held:$index",
            Function(Family.Endless :: parameters, contents(head)(element))
          )
        )
    )

  /** What `pure` holds: its value, some number of times. */
  def lifted(head: String): Value =
    Value(List(Holds.Unit, head), contents(head)(Product(Nil)))

}

private[inhabitation] object Holds {

  private val Unit = "unit"
  private val Held = "held"

  /** What an action already read, or an instance of it, was read with. */
  def before(value: Value): Option[Holds] = kept(value.path.slice(3, 6))

  /** What `tags` say. */
  def kept(tags: List[String]): Option[Holds] = condOpt(tags) {
    case Held :: least :: refills :: Nil => Holds(least.toInt, refills.toBoolean)
  }

  /** What the folds and traversals of a constructor in a context tell. */
  def of(head: String, env: List[Value]): Option[Holds] = env
    .flatMap(value =>
      Traversing.least(head, value).map(Holds(_, refills = true)) ++
        Folding.of(value).collect { case (`head`, least) => Holds(least, refills = false) } ++
        Option.when(value.path.startsWith(List(Mapped, head)))(value.path.drop(3)).flatMap(kept)
    )
    .reduceOption((x, y) => Holds(x.least.max(y.least), x.refills || y.refills))

}
