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
  private def row(high: Int, low: Int): Count =
    Estimates
      .estimating(
        Readings.estimated(Right(Count.Finite(Estimates.ranged(up, high, down, low).get) -> ()))
      )
      .map(_._1)
      .fold(why => Count.Unresolved(List(why)), identity)

  "A two-way estimate" should {
    "show its upper bound" in {
      row(5, 2) must_== Count.Estimate(Count.Finite(5), List(up))
    }
    "be a contradiction where its lower bound is above its upper one" in {
      row(2, 5) must_== Count.Unresolved(
        List("estimates contradict: a lower bound 5 above an upper bound 2")
      )
    }
    "compare infinite counts tier by tier, and nothing it cannot read" in {
      (Count.above(Count.Infinite(Card.Omega), Count.Finite(7)) must beTrue)
        .and(Count.above(Count.Infinite(Card.Epsilon), Count.Infinite(Card.Omega)) must beTrue)
        .and(Count.above(Count.Infinite(Card.Omega), Count.Infinite(Card.Epsilon)) must beFalse)
        .and(Count.above(Count.Finite(3), Count.Infinite(Card.Omega)) must beFalse)
    }
  }

}
