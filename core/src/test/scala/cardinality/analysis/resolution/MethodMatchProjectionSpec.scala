package cardinality.analysis.resolution

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import cardinality.reporting.Report
import org.specs2.Specification

class MethodMatchProjectionSpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    Method match-type tuple projections
      reduce concrete first and second components                  $concrete
      preserve argument identities through aliases                 $application
      normalize tuple aliases and nested projections               $nesting
      reduce direct and nested tuple patterns                       $direct
      project constructor inputs                                   $constructor
      keep owner and method binders distinct                       $hygiene
      keep pattern binders separate from alias parameters          $patternHygiene
      keep a free scrutinee's projection stuck                       $inert
      report a nonmatching tuple                                   ${Pending.knownLoss(nonmatching)}
      do not confuse a case-class product with a tuple              ${Pending.knownLoss(nominal)}
      do not guess fixed-pattern identity or skip an unknown case   ${Pending.knownLoss(fixed)}
      do not skip a nested pattern on an abstract component         ${Pending.knownLoss(
      nestedInert
    )}
  """

  private val projections =
    "type Fst[T] = T match { case (f, s) => f }\n" +
      "type Snd[T] = T match { case (f, s) => s }\n"

  private def entry(code: String, name: String = "pick"): Report.Entry =
    cardinality.Compiled
      .analyze(
        List(cardinality.Compiled.Input("MatchProjection.scala", code))
      )
      .find(_.name == name)
      .get

  private def unresolved(code: String, reason: String) =
    entry(code).count must beLike {
      case Count.Unresolved(reasons) if reasons.exists(_.contains(reason)) => ok
    }

  def concrete = {
    val first = entry(projections + "def pick(): Fst[(Boolean, Unit)] = true")
    val second = entry(projections + "def pick(): Snd[(Boolean, Unit)] = ()")
    (first.count === Count.Finite(2)).and(second.count === Count.Finite(1))
  }

  def application =
    entry(projections + "def pick[A, B](x: A, y: A, z: B): Fst[(A, B)] = x").count ===
      Count.Finite(2)

  def nesting =
    entry(
      projections + "type Pair[A, B] = (A, B)\n" +
        "type Wrapped[T] = Fst[T]\n" +
        "def pick[A, B, C](x: A, y: B, z: C): Wrapped[Fst[Pair[Pair[A, B], C]]] = x"
    ).count === Count.Finite(1)

  def constructor =
    entry(projections + "case class Box[A, B](x: Fst[(A, B)], y: A)", "Box.<init>").count ===
      Count.Finite(4)

  def direct =
    entry(
      "def pick[A, B, C](x: A): ((A, B), C) match { case ((f, s), t) => f } = x"
    ).count === Count.Finite(1)

  def hygiene =
    entry(
      "class Outer[A](val outer: A) {\n" +
        "type Fst[T] = T match { case (f, s) => f }\n" +
        "def pick[A](x: A): Fst[(A, Unit)] = x\n}",
      "Outer.pick"
    ).count === Count.Finite(1)

  def patternHygiene =
    entry(
      "type Pick[f, T] = T match { case (f, s) => f }\n" +
        "def pick[A, B](x: A, y: B): Pick[B, (A, Unit)] = x"
    ).count === Count.Finite(1)

  // `Fst[T]` on an abstract `T` is stuck: its own atom, which nothing in scope produces (no `T` is
  // destructured; Scala 3.9.0 rejects `x` as the body) — 0, like the reviewed `CanGet.get`.
  def inert =
    entry(projections + "def pick[T](x: T): Fst[T] = ???").count === Count.Finite(0)

  def nonmatching =
    unresolved(projections + "def pick[A, B, C](x: A): Fst[(A, B, C)] = ???", "nonmatching tuple")

  // `Pair` is no tuple and both are classes: `Fst[Pair[A, B]]` matches no case and never reduces
  // (scalac 3.10.1: "matches none of the cases"), a rigid atom no term builds from x — 0, as
  // `Fst[T]` from a T above. The front end refuses it today.
  def nominal =
    entry(
      projections + "case class Pair[A, B](x: A, y: B)\n" +
        "def pick[A, B](x: A): Fst[Pair[A, B]] = ???"
    ).count === Count.Finite(0)

  def fixed =
    unresolved(
      "type Pick[T] = T match {\ncase (Boolean, s) => Boolean\ncase (f, s) => f\n}\n" +
        "def pick[A](x: A): Pick[(A, Unit)] = ???",
      "type-identity/disjointness proof"
    )

  def nestedInert =
    unresolved(
      "type Pick[T] = T match {\ncase ((f, s), t) => f\ncase (f, s) => f\n}\n" +
        "def pick[A](x: A): Pick[(A, Unit)] = ???",
      "nested scrutinee is not a proven tuple"
    )

}
