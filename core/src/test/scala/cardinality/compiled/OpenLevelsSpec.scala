package cardinality.compiled

import cardinality.Compiled
import org.specs2.Specification

/** A sealed family with a subtype that is itself an open trait or abstract class (v1.md §2): in the
  * family it is the sum of the supplied classes that extend it (owner ruling 2026-12-22).
  */
class OpenLevelsSpec extends Specification {

  def is = s2"""
  An open subtype of a sealed family
    is the sum of the classes that extend it, wherever   $summed
    holds a class the family lists too once              $once
    passes the family's arguments on                     $generic
    is one level of a recursive family                   $recursive
    is what a case clause leaves of it                   $clause
    is not read where nothing extends it                 $childless
    is any tuple of its members by itself                $alone
  """

  // Each method's count and each definition's size, of two files.
  private def rows(code: String, other: String = ""): Map[String, String] = {
    val report =
      Compiled.report("D.scala" -> s"package d\n$code", "E.scala" -> s"package d\n$other")
    (report.methods.map(row => row.name.stripPrefix("d.") -> row.count.render) ++
      report.definitionRows.map(row => row.definition.name.stripPrefix("d.") -> row.size)).toMap
  }

  private val family = """sealed trait S
    |trait Mid extends S
    |abstract class Low extends Mid
    |case object K extends S
    |""".stripMargin

  // `A`'s 2, `B` under `Low`, and `K`: 4 values, 2^4 methods from them to `Boolean`.
  private val below = "final case class A(b: Boolean) extends Mid\ncase object B extends Low"

  def summed = {
    val found = rows(
      s"${family}final case class Use(s: S)\nobject U { def from(s: S): Boolean = ???; def to: S = ??? }",
      below
    )
    List("U.from", "U.to", "S", "Use").map(found) === List("16", "4", "4", "4")
  }

  // `Both` extends the family and its open level: 2 values, and `K`.
  def once = {
    val found = rows(
      """sealed trait S
        |trait Mid extends S
        |final case class Both(b: Boolean) extends Mid with S
        |case object K extends S
        |object U { def from(s: S): Boolean = ???; def left(s: S): Boolean = s match { case K => true; case _ => def g: Boolean = ???; g } }
        |""".stripMargin
    )
    List("U.from", "U.left.<case#1>.g", "S").map(found.getOrElse(_, "none")) === List("8", "4", "3")
  }

  // `G[Boolean]` is `V[Boolean]`: 2 values, 2^2.
  def generic = {
    val found = rows("""sealed trait G[A]
      |trait M[A] extends G[A]
      |final case class V[A](a: A) extends M[A]
      |final case class Use(g: G[Boolean])
      |object U { def from(g: G[Boolean]): Boolean = ??? }
      |""".stripMargin)
    List("U.from", "Use").map(found) === List("4", "2")
  }

  // `T = N(T) + E`, a natural number.
  def recursive = rows("""sealed trait T
    |trait M extends T
    |final case class N(t: T) extends M
    |case object E extends T
    |""".stripMargin)("T") === "ω"

  // Past `K`, `A`'s 2 and `B`: 2^3. Past `A` too, `B` alone: 2.
  def clause = {
    val found = rows(
      s"""$family
        |object U {
        |  def c(s: S): Boolean = s match { case K => true; case _ => def g: Boolean = ???; g }
        |  def e(s: S): Boolean = s match { case K => true; case _: A => false; case _ => def g: Boolean = ???; g }
        |}""".stripMargin,
      below
    )
    found.filter(_._1.endsWith(".g")).values.toList.sorted === List("2", "8")
  }

  // A new body may still implement `Mid`: neither no value nor one is right by the ruling alone.
  def childless = {
    val found = rows(
      "sealed trait S\ntrait Mid extends S\ncase object K extends S\nobject U { def from(s: S): Boolean = ??? }"
    )
    (found("U.from") === "?").and(found("S") must not(beMatching("[0-9]+")))
  }

  // `Mid` has no member: one value, 2 methods.
  def alone =
    rows(s"${family}object U { def from(m: Mid): Boolean = ??? }", below)("U.from") === "2"

}
