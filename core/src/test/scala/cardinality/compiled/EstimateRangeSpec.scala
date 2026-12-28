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

  // A map built is one optional value for each key: `(1 + v)^k` over `k` keys and `v` values. One
  // supplied is read as the list of its entries, or as the one it may hold.
  private lazy val open = EstimatesSpec.counts("""package e
    |object G {
    |  def empty[K, V]: Map[K, V] = Map.empty
    |  def valued[K, V](v: V): Map[K, V] = Map.empty
    |  def none[K](k: K): Map[K, Nothing] = Map.empty
    |  def two[A](x: A, y: A): Set[A] = Set(x, y)
    |  def four[K, V](k: K, l: K, v: V, w: V): Map[K, V] = Map(k -> v, l -> w)
    |  def flags[V](v: V): Map[Boolean, V] = Map(true -> v)
    |  def sets[A](x: A): Set[Set[A]] = Set(Set(x))
    |  def every[A](g: A => A, x: A): Set[A] = Set(x, g(x))
    |  def pick[A](s: Set[A]): A = ???
    |  def use[K, V, B](f: Map[K, V] => B): B = f(Map.empty)
    |  def apply[A, B](f: Set[A] => B, x: A, y: A): B = f(Set(x))
    |  def ask[A](f: Set[A] => Boolean, x: A, y: A): Boolean = f(Set(x))
    |  def feed[A](f: Set[A] => A): A = f(Set.empty)
    |  def edges[A](from: List[(A, A)]): Map[A, Set[A]] = ???
    |  def group[A, B](xs: List[A], f: A => B): Map[B, List[A]] = xs.groupBy(f)
    |  def list[F[_], K, V](m: F[Map[K, V]]): F[List[(K, V)]] = ???
    |  def option[F[_], K, V](m: F[Map[K, V]]): F[Option[(K, V)]] = ???
    |  def add[A](s: Set[A], x: A): Set[A] = s + x
    |  def look[K, V](m: Map[K, V], k: K): Option[V] = m.get(k)
    |}
    |""".stripMargin)

  private def reads(counts: (String, Count)*) =
    counts.map((name, _) => name -> open(s"e.G.$name")) === counts

  "A map or set over an open type" should {
    // No key, or no value, leaves the empty map (1). Two keys: 2² sets, 3² maps to two values. A
    // Boolean key: 2². The sets of `x` are 2, so the sets of those 2². `gⁿ(x)` are ω keys, 2^ω.
    "be built as one optional value for each key" in {
      reads(
        "empty" -> Count.Finite(1),
        "valued" -> Count.Finite(1),
        "none" -> Count.Finite(1),
        "two" -> Count.Finite(4),
        "four" -> Count.Finite(9),
        "flags" -> Count.Finite(4),
        "sets" -> Count.Finite(4),
        "every" -> Count.Countable
      )
    }
    // `use` has the empty map alone to pass, `apply` 4 sets. `f(∅)`, `f(Set(f(∅)))`, ... are ω
    // (`feed`). A set that may be empty gives no element
    // (`pick`). `n` edges give finitely many maps, so ω over every `n` (`edges`), and the lists of
    // the elements of `xs` under one key are ε₀ already (`group`). As a rigid constructor's argument
    // the map is itself, no list and no option (`list`, `option`).
    "be counted where both readings of one supplied, or none, agree" in {
      reads(
        "use" -> Count.Finite(1),
        "apply" -> Count.Finite(4),
        "feed" -> Count.Countable,
        "pick" -> Count.Finite(0),
        "edges" -> Count.Countable,
        "group" -> Count.Infinite(Card.Epsilon),
        "list" -> Count.Finite(0),
        "option" -> Count.Finite(0)
      )
    }
    // `look` has two answers at least at every size (`None`, `m.get(k)`), ω. `ask` has the answers
    // of `f` for 4 sets, 2^(2^4), but the sets are not listed: at most as many as over infinitely
    // many.
    "be at most the list of its entries elsewhere" in {
      def listed(name: String) = Count.Estimate(
        Count.Countable,
        List(
          "an upper bound, a map or set over an open type read as the list of its entries: " +
            s"scala.collection.immutable.$name"
        )
      )
      reads("add" -> listed("Set"), "look" -> listed("Map"), "ask" -> listed("Set"))
    }
  }

  // The same maps and sets where cats keeps them from being empty (register D59).
  private lazy val filled = EstimatesSpec.counts("""package cats.data {
    |  object NonEmptySetImpl { private[data] type Base; type Type[A] <: Base }
    |  object NonEmptyMapImpl { private[data] type Base; type Type[K, +A] <: Base }
    |}
    |package e {
    |  import cats.data.{NonEmptySetImpl as S, NonEmptyMapImpl as M}
    |  object G {
    |    def none[A]: S.Type[A] = ???
    |    def one[A](x: A): S.Type[A] = ???
    |    def two[A](x: A, y: A): S.Type[A] = ???
    |    def four[K, V](k: K, l: K, v: V, w: V): M.Type[K, V] = ???
    |    def every[A](g: A => A, x: A): S.Type[A] = ???
    |    def use[A, B](f: S.Type[A] => B): B = ???
    |    def apply[A, B](f: S.Type[A] => B, x: A, y: A): B = ???
    |    def check[A](s: Set[A]): S.Type[A] = ???
    |    def pick[A](s: S.Type[A]): A = ???
    |  }
    |}
    |""".stripMargin)

  "A map or set that is not empty, over an open type" should {
    // One less than the maps and sets that may be: 2^0 - 1, 2^1 - 1, 2^2 - 1, 3^2 - 1, 2^ω - 1. No
    // key makes none to give `f`, and a set that may be empty makes none.
    "be built with one entry at least" in {
      List("none", "one", "two", "four", "every", "use", "apply", "check").map(name =>
        filled(s"e.G.$name")
      ) === List(0, 1, 3, 8).map(Count.Finite(_)) ++
        List(Count.Countable, Count.Finite(0), Count.Finite(3), Count.Finite(0))
    }
    // The one entry it may hold gives one element, a list of them one of `n` at each size.
    "give an entry" in {
      filled("e.G.pick") === Count.Estimate(
        Count.Countable,
        List(
          "an upper bound, a map or set over an open type read as the list of its entries: " +
            "cats.data.NonEmptySetImpl$.Type"
        )
      )
    }
  }

  private def double(card: Card): Card = card + card

}
