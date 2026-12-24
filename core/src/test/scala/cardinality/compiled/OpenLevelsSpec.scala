package cardinality.compiled

import cardinality.Compiled
import org.specs2.Specification

/** A sealed family with a subtype that is itself an open trait or abstract class (v1.md §2): in the
  * family it is the sum of the supplied classes that extend it, any tuple of its members where none
  * does (owner rulings 2026-12-22). A concrete one is that sum and its own values (2026-12-24).
  */
class OpenLevelsSpec extends Specification {

  def is = s2"""
  An open subtype of a sealed family
    is the sum of the classes that extend it, wherever   $summed
    holds a class the family lists too once              $once
    passes the family's arguments on                     $generic
    is one level of a recursive family                   $recursive
    is what a case clause leaves of it                   $clause
    is any tuple of its members where nothing extends it $childless
    is that tuple at the family's arguments              $childlessGeneric
    is that tuple, or gone, past a case clause           $childlessClause
    is any tuple of its members by itself                $alone
  A concrete subtype of a sealed family that something extends
    is its own values and those of its subclasses        $concrete
    is so at the family's arguments, once, never built   $concreteForms
  A type parameter a level hides
    is each value's own                                  $hidden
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

  // A new body may still implement `Mid`, so it is any tuple of its members (owner ruling
  // 2026-12-22): none is 1 value, `S` = 1 + 1; an abstract `Boolean` of its own is 2, 2 + 1; `S`'s
  // own abstract member `a` is one of `Mid`'s and final in `K`, 2 * 2 + 1; and where `Mid` holds an `S`,
  // `S = S + 1`, ω. `from` is 2 to that.
  def childless = {
    def both(code: String) = {
      val found = rows(code)
      (found("S"), found("U.from"))
    }
    val k = "case object K extends S\nobject U { def from(s: S): Boolean = ??? }"
    (both(s"sealed trait S\ntrait Mid extends S\n$k") === ("2", "4"))
      .and(both(s"sealed trait S\nabstract class Mid extends S\n$k") === ("2", "4"))
      .and(both(s"sealed trait S\ntrait Mid extends S { def b: Boolean }\n$k") === ("3", "8"))
      .and(
        both(
          "sealed trait S { def a: Boolean }\ntrait Mid extends S { def b: Boolean }\n" +
            "case object K extends S { def a = true }\nobject U { def from(s: S): Boolean = ??? }"
        ) === ("5", "32")
      )
      .and(both(s"sealed trait S\ntrait Mid extends S { def s: S }\n$k")._1 === "ω")
  }

  // `M[Boolean]` holds a `Boolean`: 2 values, and `K`.
  def childlessGeneric = {
    val found = rows("""sealed trait G[A]
      |trait M[A] extends G[A] { def a: A }
      |final case class K[A]() extends G[A]
      |final case class Use(g: G[Boolean])
      |object U { def from(g: G[Boolean]): Boolean = ??? }
      |""".stripMargin)
    List("U.from", "Use").map(found) === List("8", "3")
  }

  // Past `K`, `Mid`'s 2 values: 2^2. Past `Mid`, `K`: 2.
  def childlessClause = {
    val found = rows("""sealed trait S
      |trait Mid extends S { def b: Boolean }
      |case object K extends S
      |object U {
      |  def c(s: S): Boolean = s match { case K => true; case _ => def g: Boolean = ???; g }
      |  def e(s: S): Boolean = s match { case _: Mid => true; case _ => def g: Boolean = ???; g }
      |}""".stripMargin)
    found.filter(_._1.endsWith(".g")).values.toList.sorted === List("2", "4")
  }

  // `Mid` has no member: one value, 2 methods.
  def alone =
    rows(s"${family}object U { def from(m: Mid): Boolean = ??? }", below)("U.from") === "2"

  // `Variant` is 2, `Grown` 1, `Last` under it 2, `Flat` 1: 6 values, 2^6. A sealed `Only` and its
  // `Sub` are 2 and 1: 2^3.
  def concrete = {
    val found = rows("""sealed trait Shape
      |class Variant(val b: Boolean) extends Shape { def c: Boolean = b }
      |class Grown extends Variant(true) { override def c: Boolean = false }
      |final class Last(val d: Boolean) extends Grown
      |case object Flat extends Shape
      |final case class Use(s: Shape)
      |sealed trait One
      |sealed class Only(val b: Boolean) extends One
      |final class Sub extends Only(true)
      |object U {
      |  def from(s: Shape): Boolean = ???; def to: Shape = ???; def one(o: One): Boolean = ???
      |}
      |""".stripMargin)
    List("U.from", "U.to", "Shape", "Use", "U.one", "One").map(found) ===
      List("64", "6", "6", "6", "8", "3")
  }

  // `V[Boolean]` is 2 and `W[Boolean]`, with one more field, 4: 6 values, 2^6. `Two` extends the
  // family and its concrete level, and counts once: 2 + 1, 2^3. `Never`, whose construction throws,
  // takes its subclass with it: `Else` alone, 2.
  def concreteForms = {
    val found = rows("""sealed trait G[A]
      |class V[A](val a: A) extends G[A]
      |final class W[A](val w: A, val n: Boolean) extends V[A](w)
      |sealed trait T
      |class T1(val b: Boolean) extends T
      |final class Two extends T1(true) with T
      |sealed trait N
      |class Never extends N { val z: Boolean = ??? }
      |class Below extends Never
      |case object Else extends N
      |final case class Use(g: G[Boolean])
      |object U {
      |  def g(g: G[Boolean]): Boolean = ???; def t(t: T): Boolean = ???; def n(n: N): Boolean = ???
      |}
      |""".stripMargin)
    List("U.g", "Use", "U.t", "T", "U.n", "N").map(found) === List("64", "6", "8", "3", "2", "1")
  }

  // `C`'s A is the value's own, and `f(a)` one Boolean of it: `x.f` takes no `y.a`, so two values
  // show 2 Booleans, 2^4. A level between that names the parameter changes
  // nothing. `K` and `L` show one Boolean each: 4 cases, 2^4.
  def hidden = {
    val found = rows("""sealed trait P
      |final case class C[A](a: A, f: A => Boolean) extends P
      |sealed trait Q
      |sealed trait M[A] extends Q
      |final case class D[A](a: A, f: A => Boolean) extends M[A]
      |sealed trait R
      |class K[A](val a: A, val f: A => Boolean) extends R
      |final class L[A](val m: A, val g: A => Boolean) extends K[A](m, g)
      |object U {
      |  def p(x: P, y: P): Boolean = ???
      |  def q(x: Q, y: Q): Boolean = ???
      |  def r(x: R): Boolean = ???
      |}
      |""".stripMargin)
    List("U.p", "U.q", "U.r").map(found) === List("16", "16", "16")
  }

}
