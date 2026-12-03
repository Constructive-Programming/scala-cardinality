package cardinality

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.analysis.inhabitation.NaturalSyntax.pow
import org.specs2.Specification

/** The estimates that replace a refusal (docs/plans/estimates.md): one fixture per fallback, read
  * with estimates on (the other specs pin the exact model, `-Dcardinality.estimates=off`). Each
  * expected count is derived in its example's comment, with the exact count it stands for where one
  * is known.
  */
class EstimatesSpec extends Specification {

  def is = s2"""
  A refusal with a fallback reading is a marked estimate
    a type member through a parameter is one opaque value         $typeMember
    a recursive occurrence is one value                           $recursive
    a record member that may be the measured one is left out      $selfView
    a member that may call the measured one is a capability       $reentry
    a parameter without `val` of a case is read as public         $hiddenParameter
    a family with an anonymous subclass is its named cases        $namedCases
    a transparent inline result is its declared type              $transparent
    a construction the solver does not vouch for is left out      $unvouched
    an estimate of no implementation keeps the exact reading      $zero
    with estimates off, every refusal stands                      $off
  """

  private def counts(code: String): Map[String, Count] =
    Estimates.estimating(
      Compiled
        .analyze(List(Compiled.Input("E.scala", code)))
        .map(entry => entry.name -> entry.count)
        .toMap
    )

  private def estimate(count: Count, reasons: String*) = Count.Estimate(count, reasons.toList)

  // `m.X` is no type the reading resolves: one opaque value, which `m.mk` supplies. ~1 (exact 1).
  def typeMember =
    counts("package e\ntrait Mk { type X; def mk: X }\ndef k(m: Mk): m.X = m.mk")("e.k") must_==
      estimate(Count.Finite(1), "a type member read as one opaque value: m.X")

  // The inner `R` reads as one value, so an `R` is observed one level deep: its `k`, 2^32 values.
  // `f(r: R): Int` is Int^(2^32) = 2^(32·2^32) = 2^(2^37); exactly, `r.self.k`, `r.self.self.k`, …
  // are more inputs, so this is low. Mutually recursive `A`: its `k` and its `b`'s `j` (the inner
  // `A` one value), 2^64 inputs, Int^(2^64) = 2^(2^69).
  def recursive = {
    val rows = counts("""package e
      |trait R { def self: R; def k: Int }
      |trait A { def b: B; def k: Int }
      |trait B { def a: A; def j: Int }
      |object U { def f(r: R): Int = ???; def g(a: A): Int = ??? }
      |""".stripMargin)
    (rows("e.U.f") must_== estimate(
      Count.Symbolic(pow(2, BigInt(2).pow(37))),
      "a recursive occurrence read as one value: e.R"
    )).and(
      rows("e.U.g") must_== estimate(
        Count.Symbolic(pow(2, BigInt(2).pow(69))),
        "a recursive occurrence read as one value: e.A"
      )
    )
  }

  // `Node.size(n)` may be the definition again on `n`: the record `n` is read without it, its
  // `size` beside the receiver's, 2·2 inputs, Boolean^4 = 16. Exactly, `n.size(n)`, `n.size(this)`,
  // … are inputs too: a lower bound.
  def selfView =
    counts("package e\ntrait Node { def size: Boolean; def size(n: Node): Boolean }")(
      "e.Node.size"
    ) must_== estimate(
      Count.Finite(16),
      "a lower bound, the record member that may be the measured one left out: e.Node.size"
    )

  // `Loop2` overrides `more`, which calls `get`: kept as a capability, `get` reads `b` and `more`,
  // 2·2 inputs, Boolean^4 = 16, an upper bound.
  def reentry =
    counts("""package e
      |class Loop(b: Boolean) { def get: Boolean = more; def more: Boolean = if b then get else b }
      |class Loop2 extends Loop(true) { override def more: Boolean = false }
      |""".stripMargin)("e.Loop.get") must_== estimate(
      Count.Finite(16),
      "an upper bound, with the members that may call it as free capabilities: among the members of an enclosing class: more"
    )

  // `H(b)` keeps `b` from the site: read as a field, `S` is `H`'s 2 values or `K`, 3, and a
  // Boolean of it Boolean^3 = 8, an upper bound (values differing only in `b` may be one).
  def hiddenParameter =
    counts("""package e
      |sealed trait S
      |final class H(b: Boolean) extends S
      |case object K extends S
      |object U { def f(s: S): Boolean = ??? }
      |""".stripMargin)("e.U.f") must_== estimate(
      Count.Finite(8),
      "an upper bound, the fields of a case read as public: e.H"
    )

  // `F`'s file builds an anonymous `F`: the named `G` alone, 2 values, and a Boolean of it
  // Boolean^2 = 4, a lower bound.
  def namedCases =
    counts("""package e
      |sealed trait F
      |final case class G(b: Boolean) extends F
      |object Mk { val any: F = new F {} }
      |object U { def f(x: F): Boolean = ??? }
      |""".stripMargin)("e.U.f") must_== estimate(
      Count.Finite(4),
      "a lower bound, the named cases of a sealed family: F"
    )

  // A call site sees the expansion's type, within the declared `Option[Boolean]`: from `b`, one of
  // 3^2 = 9 functions, an upper bound.
  def transparent =
    counts(
      "package e\nobject U { transparent inline def t(b: Boolean): Option[Boolean] = Some(b) }"
    )("e.U.t") must_== estimate(
      Count.Finite(9),
      "an upper bound, a transparent inline method read at its declared result: scala.Option[scala.Boolean]"
    )

  // `test(s)`, `test(step(s))`, … is an unbounded family the solver does not eliminate: without
  // it, `None` alone, ~1; exactly, each of them may be returned, ω.
  def unvouched =
    counts("""package e
      |object U { def first[S, A](s: S, step: S => S, test: S => Option[A]): Option[A] = test(s) }
      |""".stripMargin)("e.U.first") must_== estimate(
      Count.Finite(1),
      "a lower bound, the constructions the solver does not vouch for left out: sum elimination over an unbounded argument space: test"
    )

  // `Arb`'s only case is anonymous: no named case, so an `Arb` result has none, a lower bound of
  // 0, which says nothing: the row keeps its refusal. As an input, a function from no case is 1.
  def zero = {
    val rows = counts("""package e
      |sealed trait Arb
      |object Mk { val any: Arb = new Arb {} }
      |object U { def f(x: Arb): Boolean = ???; def g(b: Boolean): Arb = ??? }
      |""".stripMargin)
    (rows("e.U.g") must beLike { case Count.Unresolved(_) => ok })
      .and(
        rows("e.U.f") must_== estimate(
          Count.Finite(1),
          "a lower bound, the named cases of a sealed family: Arb"
        )
      )
  }

  def off =
    Estimates.exactly(
      Compiled
        .analyze(List(Compiled.Input("E.scala", "package e\ntrait N { def size(n: N): Int }")))
        .map(_.count)
    ) must beLike { case List(Count.Unresolved(_)) => ok }

}
