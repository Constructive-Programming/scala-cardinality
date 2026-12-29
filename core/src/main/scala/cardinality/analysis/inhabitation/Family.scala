package cardinality.analysis.inhabitation

import cats.syntax.traverse.toTraverseOps

import Inhabitation.Shape
import Shape.*

/** What a callable gives that is called infinitely often, by the cases some of its calls take: a
  * case all of them take is one supply, and two or more are taken in infinitely many `ways`.
  *
  * @param least
  *   the choices no other is below: that of the closed cases, which gives nothing to build with, or
  *   else each case alone
  * @param all
  *   what the open cases give together
  */
final private[inhabitation] case class Family(
    least: List[List[Shape]],
    all: List[Shape],
    ways: Card
) {

  /** Every choice of cases but the least: two cases of one type are two. */
  def mixed: List[List[Shape]] = {
    val alone = if (least == all.map(List(_))) 1 else 0
    all.indices.toSet.subsets().filter(_.sizeIs > alone).map(_.toList.map(all)).toList
  }

}

private[inhabitation] object Family {

  /** The index of infinitely many calls. */
  val Endless: Shape = Ground("<calls>", Card.Omega)

  /** More open cases than this are not split. */
  val MaxCases = 6

  /** Of a callable's result, a sum or a sequence, some case of it open. */
  def of(output: Shape): Family = {
    val (closed, open) =
      cases(output).filterNot(_.space.exists(_.isZero)).partition(ClosedSpaces.closed)
    val every = (part: Shape) => Function(List(Endless), part)
    // A case for each value of the closed ones: at least two in all give ω ways, infinitely many ε₀.
    val kinds = ClosedSpaces.space(Sum(closed)) + Card.exact(open.size)
    Family(
      if (closed.isEmpty) open.map(part => List(every(part))) else List(List(every(Sum(closed)))),
      open.map(every),
      kinds.pow(Card.Omega)
    )
  }

  /** The cases some of the families' calls take, by family. */
  type Choice = List[(Int, List[Shape])]

  /** The choices one split of `families` reads: those taken once, the others, and in how many ways
    * these are. Where the context with every case has a model no context is absurd, so fewer cases
    * never have more answers: the ones with the fewest tell whether there are any, and all of them
    * how many. The families that may give nothing are then read at once.
    */
  def split(families: List[Family])(
      modelled: Choice => Boolean
  ): (List[Choice], List[Choice], Card) = {
    val (silent, telling) = families.zipWithIndex.partition(_._1.least.sizeIs == 1)
    val together = if (silent.nonEmpty) silent else telling.take(1)
    val every = together.map((family, index) => index -> family.all)
    if (modelled(every)) {
      val ways = together.map(_._1.ways).foldLeft(Card.one)(_ * _)
      val least = together.traverse((family, index) => family.least.map(index -> _))
      // One way is the least.
      (least, if (ways.isOne) Nil else List(every), ways)
    } else {
      val family = families.head
      def alone(parts: List[Shape]): Choice = List(0 -> parts)
      (family.least.map(alone), family.mixed.map(alone), family.ways)
    }
  }

  // However the sum nests: 4^ω is ω, and 2^ω twice over is ωⁿ. A sequence is its end, or elements
  // before it: as many as its length, of which there are ω.
  private def cases(output: Shape): List[Shape] = output match {
    case Sum(alternatives)      => alternatives.flatMap(cases)
    case Repeated(element, end) =>
      Traversing.refill(end).fold(cases(end) :+ Product(List(Endless, element, end))) {
        // What puts others in the place of none, and of some: how many adds nothing to ω of them.
        (least, others) =>
          Option.when(least == 0)(others(0)).toList :+
            Product(List(Endless, element, others(1)))
      }
    case map: Entries => cases(Shape.held(map))
    case other        => List(other)
  }

}
