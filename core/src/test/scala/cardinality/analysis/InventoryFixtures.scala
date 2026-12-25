package cardinality.analysis

import cardinality.analysis.inhabitation.*
import cardinality.reporting.Report
import org.specs2.execute.Result
import org.specs2.matcher.MustMatchers

/** What the specs say of a row that is `?`. */
trait Refusals extends MustMatchers {
  import Inhabitation.Count

  /** The count is refused, one of its reasons holding `fragment`. */
  protected def refused(found: Count, fragment: String): Result =
    found must beLike {
      case Count.Unresolved(reasons) => reasons.exists(_.contains(fragment)) must beTrue
    }

}

/** Source-to-row helpers of the method-side specs: every row of a fixture by name. A single source
  * is read as `Example.scala`.
  */
trait InventoryFixtures extends Refusals {
  import Inhabitation.Count

  protected def inputs(sources: (String, String)*): List[cardinality.Compiled.Input] =
    cardinality.Compiled.inputs(sources*)

  protected def counts(sources: (String, String)*): Map[String, Count] =
    cardinality.Compiled.counts(inputs(sources*))

  protected def entries(code: String): List[Report.Entry] =
    cardinality.Compiled.analyze(inputs("Example.scala" -> code))

  protected def rows(code: String): Map[String, Count] =
    counts("Example.scala" -> code)

  /** The rows of the fixture with its methods open: read with the overriders `Overriders.opened`
    * writes. A `val`, a member written without a type or an inherited one is opened by an overrider
    * the fixture writes itself.
    */
  protected def openRows(code: String): Map[String, Count] =
    cardinality.Compiled.counts(cardinality.Overriders.opened(inputs("Example.scala" -> code)))

  protected def count(code: String, name: String): Count = rows(code)(name)

  protected def rendered(code: String): Map[String, String] =
    rows(code).view.mapValues(_.render).toMap

  protected val getter = "trait Getter[S, A] { def get(s: S): A }\n"

}
