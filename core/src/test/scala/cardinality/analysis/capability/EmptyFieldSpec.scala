package cardinality.analysis.capability

import cardinality.Pending
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** A class with a field of an empty type, as a parameter: it has no value, whether or not the field
  * is read.
  */
class EmptyFieldSpec extends Specification {

  def is = s2"""
    A field of an empty type
      empties its class, though nothing reads it                   $unwitnessed
      empties an open class whose subclass is never built (X6)     ${Pending.knownLoss(
      unwitnessedOpen
    )}
  """

  private def nothing(more: String): Option[Count] =
    cardinality.Compiled
      .analyze(cardinality.Compiled.inputs("Empty.scala" -> (nothingCode + more)))
      .find(_.name == "U.nothing")
      .map(_.count)

  // No CNothing exists (its constructor takes a Nothing): reading its empty record would give 2,
  // the true count is 1 (vacuous, crosscheck X6). With no subclass (the closed world) CNothing is
  // final and nothing at U reads n: n is one value only where Nothing has one, and it has none, so
  // CNothing is empty and `nothing` the one function from it, 1 (owner ruling 2026-12-21).
  private val nothingCode =
    "class CNothing(n: Nothing)\nobject U { def nothing(c: CNothing): Boolean = true }"

  def unwitnessed = nothing("") === Some(Count.Finite(1))

  // Sub extends CNothing and passes it `???`: Sub is never built (D26), so no value of CNothing
  // exists either, and `nothing` is 1 again; the reading refuses a class something extends that is
  // never built.
  def unwitnessedOpen =
    nothing("\nclass Sub extends CNothing(???)") === Some(Count.Finite(1))

}
