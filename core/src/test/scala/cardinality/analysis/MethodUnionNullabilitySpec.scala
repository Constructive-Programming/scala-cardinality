package cardinality.analysis

import cardinality.analysis.inhabitation.*
import cardinality.reporting.Report
import org.specs2.Specification

class MethodUnionNullabilitySpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    Untagged union method shapes
      collapse duplicate alternatives rather than tag them          $duplicates
      remove Nothing alternatives                                  $bottom
      preserve aliases of one free binder                           $binderAlias
      reject distinct potentially overlapping free binders           $overlapping
      count distinct nominal types with equal shapes as two cases     $nominal
      add disjoint builtin classes as a sum                          $builtins
      add open traits nothing supplied extends together              $openTraits
      keep overlapping concrete alternatives unresolved              $unsupported
    Null-free implementation semantics
      erase explicit nullability without adding a constructor        $nullable
      treat Null alone as empty                                      $nullOnly
      use the same normalization for constructor signatures          $constructor
      respect a source declaration shadowing Null                    $shadowedNull
  """

  private def entry(code: String, name: String = "pick"): Report.Entry =
    cardinality.Compiled
      .analyze(List(cardinality.Compiled.Input("Union.scala", code)))
      .find(_.name == name)
      .get

  def duplicates =
    entry("def pick[A](x: A, y: A): (A | A) | A = x").count === Count.Finite(2)

  def bottom =
    entry("def pick[A](x: Nothing | A, y: A): A | scala.Nothing = x").count === Count
      .Finite(2)

  def binderAlias =
    entry(
      "class E[A] { type Same = A; def pick(x: A, y: Same): A | Same = x }",
      "E.pick"
    ).count === Count.Finite(2)

  def overlapping =
    entry("def pick[A, B](x: A, y: B): A | B = x").count must beLike {
      case Count.Unresolved(reasons) =>
        reasons.exists(_.contains("overlap and discrimination proof")) must beTrue
    }

  // Two non-final case classes, neither deriving from the other: single inheritance means no value
  // is both, so the union is their sum.
  def nominal =
    entry("case class One()\ncase class Two()\ndef pick(): One | Two = One()").count === Count
      .Finite(2)

  // `String` and `Boolean` are distinct final classes: the result has ω + 2 values, and a String
  // input makes it (ω + 2)^ω, an infinite base over an infinite exponent: ε₀.
  def builtins =
    entry("def pick(x: String): String | Boolean = x").count === Count.Epsilon

  // Owner ruling 2026-12-22 (register D44): a union of open traits is the plain sum, each value under
  // one alternative, although a new class may implement both. `V | W` is 1 + 1 = 2, so `pick` from a
  // Boolean is 2^2 = 4; `A | B` is 2 + 2 = 4, so a Boolean of it is 2^4 = 16.
  def openTraits =
    (entry("trait V\ntrait W\ndef pick(c: Boolean): V | W = ???").count === Count.Finite(4))
      .and(
        entry(
          "trait A { def a: Boolean }\ntrait B { def b: Boolean }\ndef pick(x: A | B): Boolean = true"
        ).count === Count.Finite(16)
      )

  // `Both` is a `P` and a `Q`: no class test tells which alternative it was injected from. The
  // refusal names the union as the compiler spells it, from the empty package (it no longer names
  // the witness `Both`).
  def unsupported =
    entry(
      "sealed trait P\nsealed trait Q\ncase object Both extends P with Q\ncase object Q1 extends Q\n" +
        "def pick(p: P): P | Q = p"
    ).count must beLike {
      case Count.Unresolved(reasons) =>
        reasons.exists(
          _.contains("overlap and discrimination proof: P | Q")
        ) must
          beTrue
    }

  def nullable =
    entry("def pick[A](x: A | Null, y: A): (A | scala.Null) | Null = x").count === Count
      .Finite(2)

  def nullOnly = {
    val empty = entry("def pick(): Null = null").count
    val absurd = entry("def pick(x: Null | Nothing): Boolean = true").count
    (empty === Count.Finite(0)).and(absurd === Count.Finite(1))
  }

  def constructor =
    entry(
      "case class NullablePair[A](x: A | Null, y: A | Null)",
      "NullablePair.<init>"
    ).count === Count.Finite(4)

  def shadowedNull =
    entry("type Null = Boolean\ndef pick(): Null | scala.Null = true").count === Count
      .Finite(2)

}
