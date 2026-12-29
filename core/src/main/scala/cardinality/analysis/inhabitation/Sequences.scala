package cardinality.analysis.inhabitation

import cats.syntax.all.*
import dev.constructive.eo.optics.Plated

import Inhabitation.{Binding, Shape}
import Shape.*

/** Case analysis of a supplied sequence of opaque elements, by its length (derived in rule SE of
  * docs/research/stdlib-model.md): `Πₙ c(n)`, with `c(n)` the count with `n` fresh elements in its
  * place. The lengths up to `reach` settle it:
  *
  *   - `c(0) = 0`: there is none.
  *   - `c(reach) ≥ 2`: so has every longer length, `c(reach)^ω`, which the shorter ones add nothing
  *     to (`Rule.lengths`).
  *   - `c(reach) = 1`: so has every longer length, and the shorter ones are the count.
  *
  * `reach` is enough elements to give every type a value of the environment gives: one, unless some
  * case gives different ones (`Either[B, C]`, an element or what a callable makes of one, asks for
  * two), or puts elements back in their places (`Traversing`), which asks for two. More than
  * `MaxReach`, or a member whose own type parameter a case gives, leaves the lengths undecided
  * (`None`).
  */
private[inhabitation] object Sequences {

  private val MaxReach = 3

  val Undecided = "sequence elimination: a longer sequence than those counted may have more answers"

  /** The environments a sequence stands for, by length; the last is every length from `reach` on.
    */
  def lengths(sequence: Repeated, reach: Int): List[Shape] = {
    val (least, end) = Traversing.refill(sequence.end).getOrElse((0, (_: Int) => sequence.end))
    (least to reach.max(least)).toList.map(n => Product(List.fill(n)(sequence.element) :+ end(n)))
  }

  /** The length that settles every longer one. */
  def reach(bindings: List[Binding], result: Shape, values: Shape => Option[Shape]): Option[Int] = {
    val whole = Function(bindings.map(_.shape), result)
    chosen(Traversing.opened(whole, values).getOrElse(whole), read = false, again = false)
      .map(_.size.max(if (Plated.universe(whole).exists(Traversing.is)) 2 else 1))
      .filter(_ <= MaxReach)
  }

  // The types only some case of an element, or of what a callable makes, gives. `read`: whether the
  // program reads this shape (it is supplied) rather than builds it; `again`: whether it has many
  // values of it, each its own case, and not one whose case is known before any sequence is read.
  private def chosen(shape: Shape, read: Boolean, again: Boolean): Option[Set[Shape]] =
    shape match {
      case Function(parameters, result) =>
        union(chosen(result, read, again = true) :: parameters.map(chosen(_, !read, again = false)))
      case Repeated(element, end) =>
        union(List(chosen(element, read, again = true), chosen(end, read, again)))
      case map: Entries => chosen(Shape.held(map), read, again)
      case _: Evidence  =>
        union(Shape.children(shape).map(chosen(_, read, again = true)))
      case _: Applied          => Some(Set.empty)
      case Poly(binders, body) =>
        chosen(body, read, again)
          .filterNot(_.exists(Shape.mentions(_, binders.map(_.id).toSet)))
      case _ =>
        val own = Option.when(read && again && alternatives(shape) > 1)(held(shape))
        union(Some(own.getOrElse(Set.empty)) :: Shape.children(shape).map(chosen(_, read, again)))
    }

  private def union(parts: List[Option[Set[Shape]]]): Option[Set[Shape]] =
    parts.sequence.map(_.toSet.flatten)

  // The cases of a value that hold more than closed data.
  private def alternatives(shape: Shape): Int = shape match {
    case Sum(parts) => parts.filterNot(ClosedSpaces.closed).map(alternatives(_).max(1)).sum
    case _          => 1
  }

  // The types a value gives: what it holds below its cases, fields and elements.
  private def held(shape: Shape): Set[Shape] = shape match {
    case _ if ClosedSpaces.closed(shape)                => Set.empty
    case _: Sum | _: Product | _: Repeated | _: Entries => Shape.children(shape).flatMap(held).toSet
    case _                                              => Set(shape)
  }

}
