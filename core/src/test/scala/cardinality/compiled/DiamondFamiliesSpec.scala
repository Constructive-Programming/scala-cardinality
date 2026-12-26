package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.capacity.Definition.Unbound
import org.specs2.Specification

/** A case two sealed levels of one family hold (v1.md §2), or two families of a union: the family,
  * or the union, is the sum of its distinct cases, and each level or family holds the case too.
  */
class DiamondFamiliesSpec extends Specification {

  def is = s2"""
  A case under two levels of a sealed family
    is one case of the family, and one of each level        $once
    is one case where the levels pass the same arguments     $generic
    is left where they pass others                           $conflicting
    is one case of a recursive family                        $recursive
    is one of the values a case clause leaves                $clause
  A case two sealed families of a union share
    is one case of the union                                 $union
    is one case at the same type arguments                   $genericUnion
    is one case of a recursive union                         $recursiveUnion
    is left at other type arguments, or in a library type    $unionApart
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

  // `P` is `P1`, `PQ`'s 2 and one object of `Mid`, 4; `Q` is `PQ`'s 2, that object and `Q1`, 4; `R`
  // that object alone. `P | Q` is the four cases, 1 + 2 + 1 + 1 = 5 (8 with the shared ones twice),
  // and `R` adds nothing; a Boolean is no case, 5 + 2.
  def union = {
    val found = rows("""sealed trait P
      |sealed trait Q
      |sealed trait R
      |sealed trait Mid extends P with Q
      |case object P1 extends P
      |final case class PQ(b: Boolean) extends P with Q
      |case object Q1 extends Q
      |case object All extends Mid with R
      |final case class Two(x: P | Q)
      |final case class Three(x: P | (Q | R))
      |final case class Beside(x: P | Boolean | Q)
      |""".stripMargin)
    List("P", "Q", "R", "Two", "Three", "Beside").map(found) === List("4", "4", "1", "5", "5", "7")
  }

  private val generic2 = """sealed trait L[A]
    |sealed trait R[A]
    |final case class B[A](a: A) extends L[A] with R[A]
    |final case class O[A](a: A, b: Boolean) extends L[A]
    |""".stripMargin

  // `L[Boolean]` is `B`'s 2 and `O`'s 4, `R[Boolean]` the same `B[Boolean]`: 6.
  def genericUnion =
    rows(s"${generic2}final case class Use(x: L[Boolean] | R[Boolean])")("Use") === "6"

  // `P = 1 + (P | Q)`, and `Q` has the same cases: a natural number, ω. `P | Q` is `Z` and `S`,
  // 1 + ω, not twice that.
  def recursiveUnion = {
    val found = rows("""sealed trait P
      |sealed trait Q
      |case object Z extends P with Q
      |final case class S(n: P | Q) extends P with Q
      |final case class Use(x: P | Q)
      |""".stripMargin)
    List("P", "Q", "S", "Use").map(found) === List("ω", "ω", "ω", "ω + 1")
  }

  // `B[Boolean]` and `B[Unit]` are two types of one class, which nothing here tells apart; `None` is
  // of both `Option`s. Each sum is at most that: 2 + 4 + 1, and 3 + 2.
  def unionApart = {
    val code = s"package d\n${generic2}final case class Mixed(x: L[Boolean] | R[Unit])\n" +
      "final case class Library(x: Option[Boolean] | Option[Unit])"
    def sizes(report: => cardinality.reporting.Report) = report.definitionRows
      .filter(row => Set("d.Mixed", "d.Library")(row.definition.name))
      .map(row => row.definition.name -> row.size)
      .toMap
    (sizes(Compiled.report("D.scala" -> code)) === Map("d.Mixed" -> "?", "d.Library" -> "?")).and(
      sizes(Estimates.estimating(Compiled.report("D.scala" -> code))) ===
        Map("d.Mixed" -> "~7", "d.Library" -> "~5")
    )
  }

  // Past `Other`, `d` is one of `Both`'s 2 and `One`: `g` is one of 2^3.
  def clause =
    rows(
      s"${family}object U { def c(d: D): Boolean = d match { case Other => true; case _ => def g: Boolean = ???; g } }"
    )("U.c.<case#1>.g") === "8"

}
