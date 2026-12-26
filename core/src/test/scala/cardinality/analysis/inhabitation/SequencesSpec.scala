package cardinality.analysis.inhabitation

import cardinality.capacity.Tier
import org.specs2.Specification
import org.specs2.execute.Result

/** The split of a supplied sequence (`Sequences`) against the counts with its elements supplied one
  * by one: `xs: List[E]` is one environment for each length, so its count is the product of theirs.
  */
class SequencesSpec extends Specification {
  import Inhabitation.{Binding, Count, Shape}
  import Shape.*

  def is = s2"""
    A supplied sequence, over every environment, element and goal listed
      counts the product of the lengths' counts                     $lengths
      counts the same as what a callable of no argument returns     $returned
      counts beside the other cases of a sum it is in               $cased
      counts for each field of a record                             $fields
  """

  private val List(a, b, c) = List("A", "B", "C").map(Atom(_))
  private val unit = Product(Nil)
  private def option(shape: Shape) = Sum(List(unit, shape))
  private def either(left: Shape, right: Shape) = Sum(List(left, right))
  private def to(result: Shape)(parameters: Shape*) = Function(parameters.toList, result)

  private val elements =
    List(a, Product(List(a, b)), option(a), either(a, b), either(a, either(b, c)), to(b)(a))

  private val supplied = List(
    Nil,
    List(a),
    List(b, c),
    List(to(b)(a)),
    List(to(a)(b, c)),
    List(to(either(b, c))(a)),
    List(to(option(b))(a), to(c)(b)),
    List(to(either(b, c))(a), to(a)(b, c)),
    List(to(Sum(Nil))(a), b),
    List(either(to(Sum(Nil))(a), b), b)
  )

  private val goals = List(
    a,
    b,
    option(a),
    either(unit, unit),
    option(Product(List(b, c))),
    Product(List(option(b), option(c))),
    Repeated(a)
  )

  private def count(environment: List[Shape], goal: Shape): Count =
    Inhabitation.count(environment.zipWithIndex.map((s, i) => Binding(s"x$i", s)), goal)

  private def over(environments: List[List[Shape]]) = for {
    element <- elements
    environment <- environments
    goal <- goals
  } yield (element, environment, goal)

  private val systems = over(supplied)

  // A proof reads one element only where it reads none beside it: two As below a sum are refused.
  private val proved = over(
    List(List(Evidence(a, either(b, c), false)), List(Evidence(a, b, true)))
  )

  // The environments the supplied sums open to: a sequence is measured in each.
  private def cases(environment: List[Shape]): List[List[Shape]] =
    environment.foldRight(List(List.empty[Shape])) {
      case (Sum(parts), rest) => parts.flatMap(part => rest.map(part :: _))
      case (shape, rest)      => rest.map(shape :: _)
    }

  // At length 0 to 4: at most three types are told apart, so a choice shows by length 3.
  private def product(counts: List[Count]): Count =
    if (counts.exists(_.tier.isEmpty)) counts.find(_.tier.isEmpty).get
    else if (counts.head.isZero) Count.Finite(0)
    else if (counts.exists(!_.tier.contains(Tier.Finite))) Count.Epsilon
    else if (counts.last.atLeast(2)) Count.Countable
    else counts.head

  private def times(counts: List[Count]): Count =
    if (counts.exists(_.isZero)) Count.Finite(0)
    else
      counts
        .find(_.tier.isEmpty)
        .getOrElse(
          Count.product(
            counts.collect {
              case Count.Finite(value)  => Card.exact(value)
              case Count.Infinite(card) => card
            },
            Nil,
            Count.Finite(1)
          )
        )

  // Each system's count, which is read wherever the expected one is, and is that one.
  private def agree(
      count: (Shape, List[Shape], Shape) => (Count, Count),
      systems: List[(Shape, List[Shape], Shape)] = systems
  ): Result = {
    val read = systems.map(system => system -> count.tupled(system)).filter(_._2._2.tier.nonEmpty)
    val wrong = read.collect {
      case (system, (counted, expected)) if counted != expected =>
        s"$system: $counted, not $expected"
    }
    (wrong must beEmpty).and(read.size must be_>(300))
  }

  def lengths: Result = agree(
    (element, environment, goal) => {
      val expected = cases(environment).map(supplied =>
        product((0 to 4).toList.map(n => count(supplied ++ List.fill(n)(element), goal)))
      )
      count(Repeated(element) :: environment, goal) -> times(expected)
    },
    systems ++ proved
  )

  def returned: Result = agree { (element, environment, goal) =>
    count(to(Repeated(element))() :: environment, goal) ->
      count(Repeated(element) :: environment, goal)
  }

  def cased: Result = agree { (element, environment, goal) =>
    count(option(Repeated(element)) :: environment, goal) ->
      times(List(count(environment, goal), count(Repeated(element) :: environment, goal)))
  }

  def fields: Result = agree { (element, environment, goal) =>
    val read = to(goal)(Repeated(element))
    count(environment, Product(List(read, read))) ->
      times(List.fill(2)(count(Repeated(element) :: environment, goal)))
  }

}
