package cardinality.compiled

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.{Head, Shape}
import cardinality.types.Traversals

/** The fallback readings the shape model gives in place of a refusal, each logged with the reason a
  * row's estimate prints (docs/plans/estimates.md). Each answers whether the refusal stands, or the
  * fallback shape where there is one.
  */
private[compiled] object Fallbacks {

  /** A recursive occurrence as one value: the class observed one level deep. An opaque atom instead
    * would leave a goal of it unbuildable. A lower bound where the class surely has a value
    * (`Inhabited`), else a guess.
    */
  def recursive(name: String, inhabited: Boolean): Either[Unread, Shape] =
    single("a recursive occurrence", name, inhabited)
      .toRight(Unread.Refused(Shapes.Recursive + name))

  /** A class met once the reading of the class `reader` has taken `limit` others, likewise. */
  def past(reader: String, limit: Int, inhabited: Boolean): Either[Unread, Shape] =
    single(s"a class past $limit others", reader, inhabited)
      .toRight(Unread.Refused(s"a class whose reading takes more than $limit others: $reader"))

  private def single(what: String, name: String, inhabited: Boolean): Option[Shape] = {
    val bound = if (inhabited) s"${Estimates.Lower}, " else ""
    Estimates.fallback(s"$bound$what read as one value: $name")(Shape.Product(Nil))
  }

  /** A record read without its member that may be the measured one: a lower bound. */
  def clash(member: String): Boolean =
    Estimates.refuses(
      s"a lower bound, the record member that may be the measured one left out: $member"
    )

  /** A record whose constructor parameters that are no public field are read as public ones: an
    * upper bound, since every member computes from them.
    */
  def noField(name: String): Boolean = Estimates.refuses(Shown + name)

  /** The reason `noField` logs, before the class's name. */
  val Shown = "an upper bound, the parameters that are no public field read as public: "

  /** A standard-library class the standard model does not hold, as one opaque value of its name
    * over its arguments' keys (none where one is not read): no constructor and no eliminator, so
    * only a member returning it supplies one. A guess.
    */
  def standard(name: String, keys: List[Either[Unread, Shape]]): Option[Shape] =
    Traversals
      .sequence(keys)
      .toOption
      .flatMap(read =>
        Estimates.fallback(
          s"a standard-library class the standard model does not hold read as one opaque value: $name"
        )(
          Shape.Applied(Head.Nominal(name), read)
        )
      )

}
