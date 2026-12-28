package cardinality.compiled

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
    }
  }

}
