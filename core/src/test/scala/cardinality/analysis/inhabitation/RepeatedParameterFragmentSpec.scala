package cardinality.analysis.inhabitation

import cardinality.reporting.Report
import org.specs2.Specification

class RepeatedParameterFragmentSpec extends Specification {
  import Inhabitation.{Binding, Count, Shape}
  import Shape.*

  def is = s2"""
    Repeated argument sequences
      construct only Nil without an element producer              $emptyIntroduction
      prove infinitely many lengths with an element producer      $nonemptyIntroduction
      do not confuse an unproductive element cycle with a seed    $unproductiveElement
      construct repeated functions by arrow introduction          $functionIntroduction
      ignore sequence elimination for a Unit result               $unitResult
      preserve normal lists with an always-empty repeated list    $normalLists
      preserve choices when an empty sequence is captured         $emptyCapture
      count an empty repeated constructor                         $emptyConstructor
      eliminate a constructor slot's sequence by length           $ordinaryConstructor
      eliminate repeated functions by length                      $repeatedFunctions
      count length-dependent selection beside a fallback          $fallback
      eliminate a sequence introduced under a result arrow        $negativeArrow
      reject a sequence under a deeper arrow                      $nestedArrow
      retain unsupported element-type diagnostics                 $unknownElement
  """

  private val a = Atom("A")
  private val unit = Product(Nil)
  private val nothing = Sum(Nil)

  private def entry(code: String, name: String): Report.Entry = {
    cardinality.Compiled
      .analyze(cardinality.Compiled.inputs("Repeated.scala" -> code))
      .find(_.name == name)
      .get
  }

  private def unsupported(count: Count) =
    count must beLike {
      case Count.Unresolved(reasons) =>
        reasons.exists(_.contains("Repeated-argument sequence elimination is unsupported")) must
          beTrue
    }

  def emptyIntroduction =
    (Inhabitation.count(Nil, Repeated(a)) === Count.Finite(1)).and(
      Inhabitation.count(Nil, Repeated(nothing)) === Count.Finite(1)
    )

  def nonemptyIntroduction =
    (Inhabitation.count(List(Binding("seed", a)), Repeated(a)) === Count.Countable).and(
      Inhabitation.count(Nil, Repeated(unit)) === Count.Countable
    )

  def unproductiveElement =
    Inhabitation.count(List(Binding("step", Function(List(a), a))), Repeated(a)) ===
      Count.Finite(1)

  def functionIntroduction =
    Inhabitation.count(Nil, Repeated(Function(List(a), a))) === Count.Countable

  def unitResult =
    entry("def ignore[A](xs: A*): Unit = ()", "ignore").count === Count.Finite(1)

  def normalLists =
    entry("def pick[A](x: A)(xs: Nothing*): A = x", "pick").count === Count.Finite(1)

  def emptyCapture =
    entry(
      "class Env(xs: Nothing*) { def pick[A](x: A, y: A): A = x }",
      "Env.pick"
    ).count === Count.Finite(2)

  def emptyConstructor =
    entry("case class Empty(xs: Nothing*)", "Empty.<init>").count === Count.Finite(1)

  // The slot `xs: A*` is filled from `xs` itself: Nil alone at length 0, every list of e₁ at length
  // 1, infinitely many (identity, tail, reverse, …): infinitely many infinite factors, ε₀.
  def ordinaryConstructor =
    entry("case class Many[A](xs: A*)", "Many.<init>").count === Count.Epsilon

  // No f: only x. One f: x, f(x), f(f(x)), … — infinitely many at length 1, so ε₀.
  def repeatedFunctions =
    (entry("def use[A](x: A)(fs: (A => A)*): A = x", "use").count === Count.Epsilon).and(
      entry("def ignore[A](fs: (A => Unit)*): Unit = ()", "ignore").count === Count.Finite(1)
    )

  // x or y at every length, so infinitely many length tests tell implementations apart: ω.
  def fallback =
    entry("def pick[A](x: A, y: A)(xs: A*): A = if xs.isEmpty then x else y", "pick").count ===
      Count.Countable

  // `(xs: A*, y: A) => A` is its body under xs and y: y at length 0, y or e₁ at length 1 — ω.
  def negativeArrow =
    Inhabitation.count(Nil, Function(List(Repeated(a), a), a)) === Count.Countable

  // A sequence parameter of a function the goal returns is not an input of the outer environment.
  def nestedArrow =
    unsupported(
      Inhabitation.count(List(Binding("x", a)), Product(List(a, Function(List(Repeated(a)), a))))
    )

  def unknownElement =
    entry(
      "def ignore(xs: Missing*): Boolean = true" + cardinality.Compiled.withheld("class Missing"),
      "ignore"
    ).count must beLike {
      case Count.Unresolved(reasons) => reasons.exists(_.contains("Missing")) must beTrue
    }

}
