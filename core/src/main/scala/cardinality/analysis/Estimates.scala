package cardinality.analysis

import scala.collection.mutable.ListBuffer
import scala.util.DynamicVariable

/** The estimate log of the row being read (docs/plans/estimates.md). A refusal site that has a
  * fallback reading asks `fallback`: inside `collecting` it logs its reason and gets the fallback,
  * outside it gets nothing and refuses as before. A row that logged anything is an estimate.
  */
private[cardinality] object Estimates {

  // Each reason logged, and whether its site had a reading the other way (`ranged`).
  private val log = new DynamicVariable[Option[ListBuffer[(String, Boolean)]]](None)

  /** Which way a site with both readings reads (`ranged`): up, its upper bound, or down. */
  enum Direction {
    case Up, Down
  }

  private val direction = new DynamicVariable[Direction](Direction.Up)

  // Off where the JVM says so (`-Dcardinality.estimates=off`: the exact model's own specs).
  private val off =
    new DynamicVariable[Boolean](sys.props.get("cardinality.estimates").contains("off"))

  /** Runs `body` with a fresh log; its result and the distinct reasons it logged, in order. Inside
    * `exactly`, no log: every refusal stands.
    */
  def collecting[A](body: => A): (A, List[String]) = {
    val (result, reasons, _) = collected(body)
    (result, reasons)
  }

  /** `collecting`, and whether a site with a reading each way applied (`ranged`). */
  def collected[A](body: => A): (A, List[String], Boolean) =
    if (off.value) (body, Nil, false)
    else {
      val reasons = ListBuffer.empty[(String, Boolean)]
      val result = log.withValue(Some(reasons))(body)
      (result, reasons.map(_._1).distinct.toList, reasons.exists(_._2))
    }

  /** `body` with every site that has both readings reading its lower bound. */
  def downward[A](body: => A): A = direction.withValue(Direction.Down)(body)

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

  /** How a reason that bounds the count from below begins. */
  val Lower = "a lower bound"

  /** Whether a refusal stands: not where a row is collecting, which logs `reason` and goes on. */
  def refuses(reason: String): Boolean = fallback(reason)(()).isEmpty

  /** `value`, logging `reason`, where a row is collecting; none elsewhere. */
  def fallback[A](reason: String)(value: => A): Option[A] = logged(reason -> false)(value)

  /** A site with a reading each way, where a row is collecting: `up`, an upper bound logged as
    * `upper`, or, read `downward`, `down`, a lower bound logged as `lower`. A row reads both ways
    * where it needs to: what it shows and the range it checks (`Readings.estimated`).
    */
  def ranged[A](upper: String, up: => A, lower: String, down: => A): Option[A] =
    if (direction.value == Direction.Up) logged(upper -> true)(up) else logged(lower -> true)(down)

  // `value`, with `entry` logged, where a row is collecting.
  private def logged[A](entry: (String, Boolean))(value: => A): Option[A] =
    log.value.filterNot(_ => off.value).map { reasons =>
      reasons += entry
      value
    }

}
