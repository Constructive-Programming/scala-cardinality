package cardinality.analysis.inhabitation

import cardinality.capacity.Tier
import org.specs2.Specification
import org.specs2.execute.Result

/** A supplied callable against its results supplied one by one (`ArgumentSpaces`, `Family`): one
  * value for each argument where these are finitely many. Where they are infinitely many, each set
  * of cases the calls may take is one environment, with as many values of each as wanted, for each
  * of the infinitely many ways to take them.
  */
class FamilySpec extends Specification {
  import Inhabitation.{Binding, Count, Shape}
  import Shape.*

  def is = s2"""
    A supplied callable, over every argument type, result, environment and goal listed
      counts as its results at finitely many arguments              $finite
      counts by the cases taken at infinitely many arguments        $infinite
  """

  private val List(a, b, x, y) = List("A", "B", "X", "Y").map(Atom(_))
  private val unit = Product(Nil)
  private val boolean = sum(unit, unit)
  private def sum(parts: Shape*) = Sum(parts.toList)
  private def to(result: Shape)(parameters: Shape*) = Function(parameters.toList, result)

  // Argument types over A and B, and how many arguments two As and one B build of each.
  private val arguments = List(
    List(a) -> 2,
    List(sum(unit, a)) -> 3,
    List(sum(a, b)) -> 3,
    List(a, sum(unit, b)) -> 4,
    List(sum(a, Product(List(a, b)))) -> 4,
    List(boolean) -> 2,
    List(sum(a, Sum(Nil))) -> 2,
    List(Product(List(a, boolean))) -> 4,
    List(b, Sum(Nil)) -> 0
  )

  private val results = List(
    boolean,
    sum(unit, x),
    sum(x, y),
    sum(x, x),
    sum(boolean, x),
    sum(Sum(Nil), x),
    sum(unit, Product(List(x, y))),
    sum(unit, to(y)(x)),
    sum(x, to(Sum(Nil))(x))
  )

  private val environments =
    List(Nil, List(x), List(y), List(to(y)(x)), List(to(x)(y), y), List(to(Sum(Nil))(y)))

  private val goals = List(x, y, sum(unit, x), boolean, Product(List(sum(x, y), sum(unit, y))))

  private def count(environment: List[Shape], goal: Shape): Count =
    Inhabitation.count(environment.zipWithIndex.map((s, i) => Binding(s"x$i", s)), goal)

  // Every system whose two counts are read and differ.
  private def agree[S, C](systems: List[S])(counts: S => (Option[C], Option[C])): Result = {
    val read = systems.map(system => system -> counts(system)).collect {
      case (system, (Some(counted), Some(expected))) => (system, counted, expected)
    }
    (read.filterNot((_, counted, expected) => counted == expected) must beEmpty)
      .and(read.size must be_>(systems.size * 9 / 10))
  }

  private def known(count: Count) = Option.when(count.tier.nonEmpty)(count)

  def finite: Result = agree(for {
    argument <- arguments
    result <- results
    environment <- environments
    goal <- goals
  } yield (argument, result, environment, goal)) {
    case ((parameters, size), result, environment, goal) =>
      val given3 = List(a, a, b) ++ environment
      known(count(to(result)(parameters*) :: given3, goal)) ->
        known(count(List.fill(size)(result) ++ given3, goal))
  }

  // Values and producers that build infinitely many arguments of a type.
  private val endless = List(
    List(a, to(a)(a)) -> List(a),
    List(a, to(b)(a), to(a)(b)) -> List(b),
    List(a) -> List(Repeated(a)),
    List(a, b, to(a)(a, b)) -> List(sum(b, a)),
    List(a, to(a)(Ground("Int", Card.exact(BigInt(2).pow(32))), a)) -> List(Product(List(a, a)))
  )

  // What a count is told by here: its number, or whether it is ε₀.
  private enum Told {
    case Exactly(n: BigInt)
    case Infinite(epsilon: Boolean)
  }

  private def told(count: Count): Option[Told] = count match {
    case Count.Finite(n) => Some(Told.Exactly(n))
    case other           =>
      other.tier.collect {
        case Tier.Epsilon                => Told.Infinite(true)
        case tier if tier != Tier.Finite => Told.Infinite(false)
      }
  }

  // With the cases `taken` by one call or more, each as often as wanted: once more tells whether
  // more of them are more answers. Two or more are taken in infinitely many ways.
  private def under(taken: List[Shape], environment: List[Shape], goal: Shape): Option[Told] = {
    def at(n: Int) = told(count(List.fill(n)(taken).flatten[Shape] ++ environment, goal))
    val (fewer, more) = (at(3), at(4))
    val limit = if (fewer == more) more else Some(Told.Infinite(false))
    limit.map {
      case Told.Exactly(n) if n > 1 && taken.sizeIs > 1 => Told.Infinite(false)
      case Told.Infinite(_) if taken.sizeIs > 1         => Told.Infinite(true)
      case one                                          => one
    }
  }

  // The cases of a result, a closed one once for each value.
  private def cases(result: Shape): List[Shape] = result match {
    case Sum(parts) => parts.flatMap(cases)
    case part       => List(part)
  }

  private def product(counts: List[Told]): Told =
    if (counts.contains(Told.Exactly(0))) Told.Exactly(0)
    else
      counts
        .collectFirst { case Told.Infinite(true) => Told.Infinite(true) }
        .orElse(counts.collectFirst { case infinite: Told.Infinite => infinite })
        .getOrElse(Told.Exactly(counts.collect { case Told.Exactly(n) => n }.product))

  def infinite: Result = agree(for {
    supply <- endless
    result <- results :+ sum(unit, a)
    environment <- environments
    goal <- goals
  } yield (supply, result, environment, goal)) {
    case ((values, parameters), result, environment, goal) =>
      val supplied = values ++ environment
      val each = cases(result).zipWithIndex.toSet
        .subsets()
        .filter(_.nonEmpty)
        .map(taken => under(taken.toList.map(_._1), supplied, goal))
        .toList
      told(count(to(result)(parameters*) :: supplied, goal)) ->
        Option.when(each.forall(_.nonEmpty))(product(each.flatten))
  }

}
