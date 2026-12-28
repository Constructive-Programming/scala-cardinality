package cardinality.compiled

import cardinality.EstimatesSpec
import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Card
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.mutable.Specification

/** A row read both ways (`Readings.estimated`): a site with a reading each way (`Estimates.ranged`)
  * makes the row's estimate a range, which shows its upper bound and is checked: a lower bound
  * above the upper one is a contradiction, a bug in one of the readings, and the row is `?`.
  */
final class EstimateRangeSpec extends Specification {

  private val up = "an upper bound, read up"
  private val down = "a lower bound, read down"

  // A row whose one two-way site reads `high` up and `low` down.
  private def row(high: Int, low: Int): Count = read(Estimates.ranged(up, high, down, low))

  // The same where the reading down only confirms.
  private def confirmed(high: Int, low: Int) =
    Estimates.directed(up -> Estimates.Site.Confirmed, down -> Estimates.Site.Confirmed)(high, low)

  private def read(site: => Option[Int]): Count =
    Estimates
      .estimating(Readings.estimated(Right(Count.Finite(site.get) -> ())))
      .map(_._1)
      .fold(why => Count.Unresolved(List(why)), identity)

  "A two-way estimate" should {
    "show its upper bound" in {
      row(5, 2) === Count.Estimate(Count.Finite(5), List(up))
    }
    "be a contradiction where its lower bound is above its upper one" in {
      row(2, 5) === Count.Unresolved(
        List("estimates contradict: a lower bound 5 above an upper bound 2")
      )
    }
    "be the count where its two bounds agree" in {
      (row(3, 3) === Count.Finite(3))
        .and(read(confirmed(3, 3)) === Count.Finite(3))
    }
    "show no lower bound that only confirms, and not read it for a count of none" in {
      def beside(high: Int, low: Int) =
        read(
          Estimates.fallback("a guess")(0).flatMap(_ => confirmed(high, low))
        )
      (beside(5, 2) === Count.Estimate(Count.Finite(5), List("a guess", up)))
        .and(
          read(confirmed(5, 2)) === Count.Estimate(Count.Finite(5), List(up))
        )
        .and(read(confirmed(0, 1)) === Count.Finite(0))
    }
    "compare infinite counts tier by tier, and nothing it cannot read" in {
      (Count.above(Count.Infinite(Card.Omega), Count.Finite(7)) must beTrue)
        .and(Count.above(Count.Infinite(Card.Epsilon), Count.Infinite(Card.Omega)) must beTrue)
        .and(Count.above(Count.Infinite(Card.Omega), Count.Infinite(Card.Epsilon)) must beFalse)
        .and(Count.above(Count.Finite(3), Count.Infinite(Card.Omega)) must beFalse)
        .and(Count.above(Count.Infinite(double(Card.Omega)), Count.Countable) must beTrue)
        .and(
          Count.above(
            Count.Infinite(double(Card.Epsilon)),
            Count.Infinite(Card.Epsilon)
          ) must beFalse
        )
    }
  }

  // Between the list of its entries and the one entry it may hold. Exact where the two agree:
  // without a `K`, or without a `V`, the empty map alone is built (`empty`, `valued`, and `use`,
  // `f(Map.empty)`); an element of a set that may be empty is none (`pick`); `f(∅)`,
  // `f(Set(f(∅)))`, ... are ω (`feed`); the lists of the elements of `xs` under one key are ε₀
  // already (`group`). As a rigid constructor's argument the map is itself, no list and no option
  // (`list`, `option`).
  // Else the upper bound: a set of `x` alone is `Set()` or `Set(x)`, 2, and the lists of `x` ω;
  // `look` has two answers at least at every size (`None`, `m.get(k)`), ω.
  private lazy val open = EstimatesSpec.counts("""package e
    |object G {
    |  def empty[K, V]: Map[K, V] = Map.empty
    |  def valued[K, V](v: V): Map[K, V] = Map.empty
    |  def use[K, V, B](f: Map[K, V] => B): B = f(Map.empty)
    |  def pick[A](s: Set[A]): A = ???
    |  def feed[A](f: Set[A] => A): A = f(Set.empty)
    |  def group[A, B](xs: List[A], f: A => B): Map[B, List[A]] = xs.groupBy(f)
    |  def list[F[_], K, V](m: F[Map[K, V]]): F[List[(K, V)]] = ???
    |  def option[F[_], K, V](m: F[Map[K, V]]): F[Option[(K, V)]] = ???
    |  def one[A](x: A): Set[A] = Set(x)
    |  def look[K, V](m: Map[K, V], k: K): Option[V] = m.get(k)
    |}
    |""".stripMargin)

  "A map or set over an open type" should {
    "be counted where the list of its entries and one entry agree" in {
      List("empty", "valued", "use", "pick", "feed", "group", "list", "option")
        .map(name => open(s"e.G.$name")) === List(
        Count.Finite(1),
        Count.Finite(1),
        Count.Finite(1),
        Count.Finite(0),
        Count.Countable,
        Count.Infinite(Card.Epsilon),
        Count.Finite(0),
        Count.Finite(0)
      )
    }
    "be at most the list of its entries elsewhere" in {
      def listed(name: String) = Count.Estimate(
        Count.Countable,
        List(
          "an upper bound, a map or set over an open type read as the list of its entries: " +
            s"scala.collection.immutable.$name"
        )
      )
      (open("e.G.one") === listed("Set")).and(open("e.G.look") === listed("Map"))
    }
  }

  private def double(card: Card): Card = card + card

}
