package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** A sealed case with several parameter lists (v1.md §2): the parameters of every list are its
  * fields. The compiler makes only the first list's members of a case class; one of a later list is
  * read by the rules of a class's parameters.
  */
class ParameterListsSpec extends Specification {

  def is = s2"""
  A sealed case with several parameter lists
    holds a later list's `val`                            $member
    holds one value of a parameter nothing reads          $unread
    has no value where such a parameter has none          $empty
    is left where a member reads such a parameter         $observed
    is read alike as a case of an enum                    $enumerated
  """

  // `from` and `to` over a family of `C` and one object.
  private def counts(first: String, body: String = ""): List[Count] = {
    val report = Compiled.report("P.scala" -> s"""package p
      |sealed trait S
      |$first extends S $body
      |case object N extends S
      |object U { def from(s: S): Boolean = ???; def to: S = ??? }
      |""".stripMargin)
    List("p.U.from", "p.U.to").flatMap(name => report.methods.filter(_.name == name).map(_.count))
  }

  // `C` is 2·2 and `N` one: 5 values, 2^5 methods from them.
  def member = counts("final case class C(a: Boolean)(val b: Boolean)") ===
    List(Count.Finite(32), Count.Finite(5))

  // Values of `C` differing in `b` alone are not told apart (owner ruling 2026-12-21): 2 and `N`.
  def unread = counts("final case class C(a: Boolean)(b: Boolean)") ===
    List(Count.Finite(8), Count.Finite(3))

  // No `C` is ever built: `N` alone.
  def empty = counts("final case class C(a: Boolean)(b: Nothing)") ===
    List(Count.Finite(2), Count.Finite(1))

  // `both` tells some values of `b` apart and not others: no field says which.
  def observed =
    counts("final case class C(a: Boolean)(b: Boolean)", "{ def both: Boolean = a & b }") must
      contain(beLike[Count] { case Count.Unresolved(_) => ok }).forall

  def enumerated = Compiled
    .report("E.scala" -> """package p
      |enum E { case C(a: Boolean)(val b: Boolean); case H(a: Boolean)(b: Boolean); case N }
      |object U { def from(e: E): Boolean = ??? }
      |""".stripMargin)
    .methods
    .filter(_.name == "p.U.from")
    .map(_.count) === List(Count.Finite(128))

}
