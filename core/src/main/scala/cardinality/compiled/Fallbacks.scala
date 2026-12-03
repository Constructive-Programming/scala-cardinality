package cardinality.compiled

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Shape

/** The fallback readings the shape model gives in place of a refusal, each logged with the reason a
  * row's estimate prints (docs/plans/estimates.md). Each answers whether the refusal stands, or the
  * fallback shape where there is one.
  */
private[compiled] object Fallbacks {

  /** A recursive occurrence as one value: the class observed one level deep. An opaque atom instead
    * would leave a goal of it unbuildable.
    */
  def recursive(name: String): Option[Shape] =
    Estimates.fallback(s"a recursive occurrence read as one value: $name")(Shape.Product(Nil))

  /** A record read without its member that may be the measured one: a lower bound. */
  def clash(member: String): Boolean =
    Estimates.refuses(
      s"a lower bound, the record member that may be the measured one left out: $member"
    )

  /** A record read through its public fields and members alone: a lower bound. */
  def noField(name: String): Boolean =
    Estimates.refuses(s"a lower bound, the parameters that are no public field left out: $name")

}
