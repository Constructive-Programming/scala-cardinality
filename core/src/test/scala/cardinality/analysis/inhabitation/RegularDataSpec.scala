package cardinality.analysis.inhabitation

import cardinality.capacity.Fixpoint
import org.specs2.Specification

import Inhabitation.Shape
import Shape.*

/** Recursive data as sequences before an end (register D52). */
class RegularDataSpec extends Specification {

  def is = s2"""
  The least solution of `x = P(x)`
    is an end after a list of one-hole contexts         $contexts
    is as many values as the fixed point, on closed data $agrees
    is none where x is in a function                    $refused
  """

  private val x = Ground("x", Card.one)
  private val a = Atom("A")
  private val unit = Product(Nil)

  private def least(body: Shape) = RegularData.least("x", Map("x" -> body))

  // `1 + A·x`: a hole beside one A, before nothing. `A + x·x`: a hole beside a leaf, twice over, and
  // a leaf. `A·x*`: an A and a list of trees, each no kids, or one hole and leaves beside it.
  def contexts =
    (least(Sum(List(unit, Product(List(a, x))))) === Some(Repeated(a)))
      .and(least(Sum(List(a, Product(List(x, x))))) === Some(Repeated(Sum(List(a, a)), a)))
      .and(
        least(Product(List(a, Repeated(x)))) ===
          Some(Product(List(a, Repeated(Repeated(Product(List(a, Repeated(a))), a)))))
      )
      .and(least(Product(List(a, x))) === Some(Sum(Nil)))
      .and(least(a) === Some(a))

  private def grown(left: List[Shape], right: List[Shape]) =
    left.flatMap(l => Repeated(l) :: right.flatMap(r => List(Sum(List(l, r)), Product(List(l, r)))))

  // The systems where the two readings are not one size.
  private def apart(systems: List[Map[String, Shape]]) = systems.flatMap { system =>
    def names(shape: Shape) =
      system.keySet.filter(k => Shape.exists(shape) { case Ground(`k`, _) => true })
    val solved = Fixpoint.solve[String](
      system.toList.map((k, body) => k -> (values => ClosedSpaces.sized(body, values.sizes.get))),
      Fixpoint.Lazy(Map.empty, Map.empty),
      Fixpoint.reaches(system.view.mapValues(names).toMap)
    )
    val (fixed, read) =
      (solved.value("x"), RegularData.least("x", system).map(ClosedSpaces.estimate))
    Option.when(read.exists(_ != fixed))(s"$system: ${read.map(_.render)}, not ${fixed.render}")
  }

  // Every `P` of two operations over x, 1, 2, ω and ωⁿ, and every pair of one each. Some are not read:
  // `x = x* + x`, whose coefficient grows with what is supplied, and `x = y + 1, y = x + y`, whose
  // lists of lists would be one tier too high.
  def agrees = {
    val y = Ground("y", Card.one)
    val constants =
      List(unit, Ground("two", Card.exact(2)), Ground("ω", Card.Omega), Ground("p", Card.Power))
    val one = grown(grown(x :: constants, x :: constants), x :: constants).distinct
    val each = grown(x :: y :: constants, x :: y :: constants).distinct
    val two = for {
      px <- each
      py <- each
    } yield Map("x" -> px, "y" -> py)
    val systems = one.map(p => Map("x" -> p)) ++ two
    (apart(systems).take(8) === Nil)
      .and(systems.count(RegularData.least("x", _).isEmpty) must beLessThan(systems.size / 40))
  }

  def refused = least(Sum(List(unit, Function(List(unit), x)))) === None

}
