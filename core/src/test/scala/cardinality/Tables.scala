package cardinality

import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.capacity.Definition.Kind
import org.specs2.execute.Result
import org.specs2.execute.ResultLogicalCombinators.*
import org.specs2.matcher.MustMatchers

/** A count refused with exactly this reason, in a table of expected counts. */
final case class Exactly(reason: String)

/** What the specs say of a fixture's rows: tables of what is expected, each value beside the rows
  * that hold it (their names, a space between two). A failure names its row.
  */
trait Tables extends MustMatchers {

  /** A count: itself, a finite one by its number, or refused, by what one of its reasons holds (a
    * text) or by one whole reason (`Exactly`).
    */
  type Expected = Count | Int | BigInt | String | Exactly

  /** The count is refused, one of its reasons holding `fragment`. */
  protected def refused(found: Count, fragment: String): Result =
    found must beLike {
      case Count.Unresolved(reasons) => reasons.mkString("\n") must contain(fragment)
    }

  /** The count is refused, one of its reasons being `reason`. */
  protected def refusedExactly(found: Count, reason: String): Result =
    found must beLike { case Count.Unresolved(reasons) => reasons must contain(reason) }

  /** Counts by row name: `counted(rows)(2 -> "T.f T.g", Count.Countable -> "T.h")`. */
  protected def counted(found: String => Count)(expected: (Expected, String)*): Result =
    named(expected)((value, name) => holds(found(name), value))

  /** Any other reading of the rows, by row name. */
  protected def table[V](found: String => V)(expected: (V, String)*): Result =
    named(expected)((value, name) => found(name) === value)

  /** Definition rows, by kind and name: `stored(rows)("2" -> Class -> "A B", "ω" -> Alias -> "T")`.
    */
  protected def stored(
      found: Map[(String, Kind), String]
  )(expected: ((String, Kind), String)*): Result =
    named(expected) { case ((value, kind), name) => found((name, kind)) === value }

  /** One source a row: its count beside its text. */
  protected def bySource(count: String => Count)(expected: (Expected, String)*): Result =
    expected.map((value, code) => holds(count(code), value)).reduce(_ and _)

  /** One source a row: the count of one of its rows, that row's name, its text. */
  protected def bySources(
      count: (String, String) => Count
  )(expected: ((Expected, String), String)*): Result =
    expected.map { case ((value, name), code) => holds(count(code, name), value) }.reduce(_ and _)

  private def named[E](expected: Seq[(E, String)])(row: (E, String) => Result): Result =
    expected
      .flatMap((value, names) => names.split(' ').map(_ -> value))
      .map { (name, value) =>
        val result = row(value, name)
        result.setMessage(s"$name: ${result.message}")
      }
      .reduce(_ and _)

  private def holds(found: Count, expected: Expected): Result = expected match {
    case count: Count     => found === count
    case number: Int      => found === Count.Finite(number)
    case number: BigInt   => found === Count.Finite(number)
    case fragment: String => refused(found, fragment)
    case Exactly(reason)  => refusedExactly(found, reason)
  }

}
