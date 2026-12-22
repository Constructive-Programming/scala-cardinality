package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.capacity.Definition.Unbound
import org.specs2.Specification

/** A case two sealed levels of one family hold (v1.md §2): the family is the sum of its distinct
  * cases, and each level holds the case too.
  */
class DiamondFamiliesSpec extends Specification {

  def is = s2"""
  A case under two levels of a sealed family
    is one case of the family, and one of each level        $once
    is one case where the levels pass the same arguments     $generic
    is left where they pass others                           $conflicting
    is one case of a recursive family                        $recursive
    is one of the values a case clause leaves                $clause
  """

  // Each method's count and each definition's size.
  private def rows(code: String): Map[String, String] = {
    val report = Compiled.report("D.scala" -> s"package d\n$code")
    (report.methods.map(row => row.name.stripPrefix("d.") -> row.count.render) ++
      report.definitionRows.map(row => row.definition.name.stripPrefix("d.") -> row.size)).toMap
  }

  private val family = """sealed trait D
    |sealed trait D1 extends D
    |sealed trait D2 extends D
    |final case class Both(b: Boolean) extends D1 with D2
    |case object One extends D1
    |case object Other extends D
    |""".stripMargin

  // `D` is `Both`'s 2, `One` and `Other`: 4; `D1` 3 and `D2` 2, which sum to 5 with `Both` twice.
  // A method from `D` to `Boolean` is one of 2^4, one to `D` one of 4.
  def once = {
    val found = rows(
      s"${family}object U { def from(d: D): Boolean = ???; def to: D = ???; def one(d: D1): Boolean = ??? }"
    )
    List("U.from", "U.to", "U.one", "D", "D1", "D2").map(found) ===
      List("16", "4", "8", "4", "3", "2")
  }

  // `G[Boolean]` is `GB[Boolean]` whichever level names it: its `a`, 2. From it to `Boolean`, 2^2.
  def generic = {
    val found = rows("""sealed trait G[A]
      |sealed trait G1[A] extends G[A]
      |sealed trait G2[A] extends G[A]
      |final case class GB[A](a: A) extends G1[A] with G2[A]
      |final case class Use(g: G[Boolean])
      |object U { def from(g: G[Boolean]): Boolean = ??? }
      |""".stripMargin)
    List("U.from", "Use").map(found) === List("4", "2")
  }

  // `C[X]` is a `P[X, Nothing]` and a `P[Nothing, X]`, so every `C[X]` is in `P[Boolean, Boolean]`:
  // no one argument of its own says what it holds there.
  def conflicting = {
    val report = Compiled.report("D.scala" -> """sealed trait P[+A, +B]
      |sealed trait P1[+A] extends P[A, Nothing]
      |sealed trait P2[+A] extends P[Nothing, A]
      |final case class C[X](x: X) extends P1[X] with P2[X]
      |final case class Use(p: P[Boolean, Boolean])
      |object U { def from(p: P[Boolean, Boolean]): Boolean = ??? }
      |""".stripMargin)
    def why(side: String) = s"not read from compiled classes yet: a ${side}subtype reached twice: C"
    (report.methods.find(_.name == "U.from").map(_.count) must beSome(
      Count.Unresolved(List(why("sealed ")))
    )).and(
      report.definitionRows.find(_.definition.name == "Use").map(_.definition.unbound) must beSome(
        List(Unbound.Refusal(why("")))
      )
    )
  }

  // `T = N(T) + E`: a natural number, ω. `One` holds an `N` of any `T`, or `E`; `Two` an `N` alone.
  def recursive = {
    val found = rows("""sealed trait T
      |sealed trait One extends T
      |sealed trait Two extends T
      |final case class N(t: T) extends One with Two
      |case object E extends One
      |""".stripMargin)
    List("T", "One", "Two", "N").map(found) === List("ω", "ω + 1", "ω", "ω")
  }

  // Past `Other`, `d` is one of `Both`'s 2 and `One`: `g` is one of 2^3.
  def clause =
    rows(
      s"${family}object U { def c(d: D): Boolean = d match { case Other => true; case _ => def g: Boolean = ???; g } }"
    )("U.c.<case#1>.g") === "8"

}
