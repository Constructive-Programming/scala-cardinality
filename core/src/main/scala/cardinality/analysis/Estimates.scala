package cardinality.analysis

import scala.collection.mutable.ListBuffer
import scala.util.DynamicVariable

/** The estimate log of the row being read (docs/plans/estimates.md). A refusal site that has a
  * fallback reading asks `fallback`: inside `collecting` it logs its reason and gets the fallback,
  * outside it gets nothing and refuses as before. A row that logged anything is an estimate.
  */
private[cardinality] object Estimates {

  /** Each reason logged, and what readings its site has. */
  type Entry = (String, Site)

  /** The readings a site has: one; its upper bound, and a lower one that only confirms it
    * (`directed`); or one each way, either of which a row may show (`ranged`).
    */
  enum Site {
    case Single, Confirmed, Ranged
  }

  private val log = new DynamicVariable[Option[ListBuffer[Entry]]](None)

  /** Which way a site with both readings reads (`ranged`): up, its upper bound, or down. */
  enum Direction {
    case Up, Down
  }

  private val direction = new DynamicVariable[Direction](Direction.Up)

  // Off where the JVM says so (`-Dcardinality.estimates=off`: the exact model's own specs).
  private val off =
    new DynamicVariable[Boolean](sys.props.get("cardinality.estimates").contains("off"))

  /** Runs `body` with a fresh log; its result and the distinct reasons it logged, in order. With
    * estimates off, no log: every refusal stands.
    */
  def collecting[A](body: => A): (A, List[String]) = {
    val (result, reasons, _) = collected(body)
    (result, reasons)
  }

  /** `collecting`, and the most readings a site that applied has. */
  def collected[A](body: => A): (A, List[String], Site) =
    if (off.value) (body, Nil, Site.Single)
    else {
      val reasons = ListBuffer.empty[Entry]
      val result = log.withValue(Some(reasons))(body)
      val most = reasons.map(_._2).maxByOption(_.ordinal).getOrElse(Site.Single)
      (result, reasons.map(_._1).distinct.toList, most)
    }

  /** `body` with every site that has both readings reading its lower bound. */
  def downward[A](body: => A): A = direction.withValue(Direction.Down)(body)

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
  def fallback[A](reason: String)(value: => A): Option[A] = logged(reason -> Site.Single)(value)

  /** A site with a reading each way, where a row is collecting: `up`, an upper bound logged as
    * `upper`, or, read `downward`, `down`, a lower bound logged as `lower`. A row reads both ways
    * where it needs to: what it shows and the range it checks (`Readings.estimated`).
    */
  def ranged[A](upper: String, up: => A, lower: String, down: => A): Option[A] =
    directed(upper -> Site.Ranged, lower -> Site.Ranged)(up, down)

  /** `ranged` for a site that says which reading a row may show: with `Site.Confirmed` the upper
    * bound alone, the lower one saying only whether that is the count.
    */
  def directed[A](upper: Entry, lower: Entry)(up: => A, down: => A): Option[A] =
    if (direction.value == Direction.Up) logged(upper)(up) else logged(lower)(down)

  /** How a site with a fallback reads here: which way, or not at all where no row is collecting. */
  def mode: Option[Direction] = collector.map(_ => direction.value)

  /** Runs `body`; its result and the distinct entries it would log, for `replay` to log. */
  def recording[A](body: => A): (A, List[Entry]) =
    collector.fold((body, Nil)) { _ =>
      val entries = ListBuffer.empty[Entry]
      val result = log.withValue(Some(entries))(body)
      (result, entries.distinct.toList)
    }

  /** Logs what `recording` found, where a row is collecting. */
  def replay(entries: List[Entry]): Unit = collector.foreach(_ ++= entries)

  private def collector: Option[ListBuffer[Entry]] = log.value.filterNot(_ => off.value)

  // `value`, with `entry` logged, where a row is collecting.
  private def logged[A](entry: Entry)(value: => A): Option[A] =
    collector.map { reasons =>
      reasons += entry
      value
    }

}
