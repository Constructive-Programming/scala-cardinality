package cardinality.analysis

import scala.collection.mutable.ListBuffer
import scala.util.DynamicVariable

/** The estimate log of the row being read (docs/plans/estimates.md). A refusal site that has a
  * fallback reading asks `fallback`: inside `collecting` it logs its reason and gets the fallback,
  * outside it gets nothing and refuses as before. A row that logged anything is an estimate.
  */
private[cardinality] object Estimates {

  private val log = new DynamicVariable[Option[ListBuffer[String]]](None)

  /** Runs `body` with a fresh log; its result and the distinct reasons it logged, in order. */
  def collecting[A](body: => A): (A, List[String]) = {
    val reasons = ListBuffer.empty[String]
    val result = log.withValue(Some(reasons))(body)
    (result, reasons.distinct.toList)
  }

  /** `value`, logging `reason`, where a row is collecting; none elsewhere. */
  def fallback[A](reason: String)(value: => A): Option[A] =
    log.value.map { reasons =>
      reasons += reason
      value
    }

}
