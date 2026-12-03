package cardinality.analysis

import scala.collection.mutable.ListBuffer
import scala.util.DynamicVariable

/** The estimate log of the row being read (docs/plans/estimates.md). A refusal site that has a
  * fallback reading asks `fallback`: inside `collecting` it logs its reason and gets the fallback,
  * outside it gets nothing and refuses as before. A row that logged anything is an estimate.
  */
private[cardinality] object Estimates {

  private val log = new DynamicVariable[Option[ListBuffer[String]]](None)

  // Off where the JVM says so (`-Dcardinality.estimates=off`: the exact model's own specs).
  private val off =
    new DynamicVariable[Boolean](sys.props.get("cardinality.estimates").contains("off"))

  /** Runs `body` with a fresh log; its result and the distinct reasons it logged, in order. Inside
    * `exactly`, no log: every refusal stands.
    */
  def collecting[A](body: => A): (A, List[String]) =
    if (off.value) (body, Nil)
    else {
      val reasons = ListBuffer.empty[String]
      val result = log.withValue(Some(reasons))(body)
      (result, reasons.distinct.toList)
    }

  /** `body` with no estimate in any row it reads: the exact counts and refusals alone. */
  def exactly[A](body: => A): A = off.withValue(true)(body)

  /** `body` with estimates on, whatever the JVM says. */
  def estimating[A](body: => A): A = off.withValue(false)(body)

  /** `body` read exactly: no fallback inside it, as where a caller has its own reading of a refusal
    * (a constructor's recursive position takes the stored estimate).
    */
  def exact[A](body: => A): A = log.withValue(None)(body)

  /** How a reason that bounds the count from above begins. */
  val Upper = "an upper bound"

  /** Whether a refusal stands: not where a row is collecting, which logs `reason` and goes on. */
  def refuses(reason: String): Boolean = fallback(reason)(()).isEmpty

  /** `value`, logging `reason`, where a row is collecting; none elsewhere. */
  def fallback[A](reason: String)(value: => A): Option[A] =
    log.value.filterNot(_ => off.value).map { reasons =>
      reasons += reason
      value
    }

}
