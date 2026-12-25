package cardinality.analysis

import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.reporting.Report
import cardinality.{Compiled, Overriders, Tables}

/** Source-to-row helpers of the method-side specs: every row of a fixture by name. */
trait InventoryFixtures extends Tables {

  /** Where a fixture of one source is read. */
  protected def path: String = "Example.scala"

  protected def inputs(sources: (String, String)*): List[Compiled.Input] =
    Compiled.inputs(sources*)

  protected def counts(sources: (String, String)*): Map[String, Count] =
    Compiled.counts(inputs(sources*))

  protected def entries(code: String): List[Report.Entry] =
    Compiled.analyze(inputs(path -> code))

  protected def entry(code: String, name: String): Report.Entry =
    entries(code).find(_.name == name).get

  protected def rows(code: String): Map[String, Count] = counts(path -> code)

  /** The rows of the fixture with its methods open: read with the overriders `Overriders.opened`
    * writes. A `val`, a member written without a type or an inherited one is opened by an overrider
    * the fixture writes itself.
    */
  protected def openRows(code: String): Map[String, Count] =
    Compiled.counts(Overriders.opened(inputs(path -> code)))

  protected def count(code: String, name: String): Count = rows(code)(name)

  protected def rendered(code: String): Map[String, String] =
    rows(code).view.mapValues(_.render).toMap

  protected val getter = "trait Getter[S, A] { def get(s: S): A }\n"

}
