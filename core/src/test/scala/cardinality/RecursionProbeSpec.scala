package cardinality.analysis

import org.specs2.mutable.Specification

/** The reading of self-referential (and mutually recursive) trait types.
  *
  * A concrete instance of a recursive trait reads like any record (its member counts over its own
  * fields). A row read through the abstract recursive type has no exact count: the parameter's
  * record shape would have to count the atom stream the recursive member generates (r.self,
  * r.self.self, …), and the finite first-order atom set undercounts a body that legally walks the
  * stream (`r.self.k + 1` distinguishes more receivers than the first-order atoms admit). The row
  * is an estimate (docs/plans/estimates.md): the inner occurrence reads as one value, so `R` is
  * observed one level deep (`k`, 2^32), and the row is marked `~` with that reason.
  */
class RecursionProbeSpec extends Specification {

  private def counts(code: String): Map[String, String] =
    cardinality.Compiled
      .analyze(List(cardinality.Compiled.Input("P.scala", code)))
      .map(entry => entry.name -> entry.count.toString)
      .toMap

  private val recursive = "trait R { def self: R; def k: Int }"

  "a concrete instance's member reads over its own fields" in {
    val rows = counts(
      s"$recursive\nobject R0 extends R { def self = this; def k = 1 }\n"
    )
    rows("R0.k") must contain("Finite(4294967296)")
  }

  "a member row of the recursive trait is estimated with the record's self-view" in {
    // The member taken as a free capability, the inner `R` one value: an Int result, 2^32.
    val rows = counts(recursive)
    (rows("R.k") must startWith("Estimate(Finite(4294967296),"))
      .and(rows("R.k") must contain("the record member taken as a free capability: R.k"))
      .and(rows("R.k") must contain("a recursive occurrence read as one value: R"))
  }

  "a row read through the abstract recursive type is estimated" in {
    // `r` observed one level deep: its `k`, 2^32 values, so Int^(2^32) = 2^(32·2^32) = 2^(2^37).
    val rows = counts(s"$recursive\ndef f(r: R): Int = ???")
    rows(
      "f"
    ) must_== "Estimate(Symbolic(Pow(Lit(2),Lit(137438953472))),List(a recursive occurrence read as one value: R))"
  }

  "the estimate holds with a seed parameter, at a goal, or through an alias" in {
    val withSeed = counts(s"$recursive\ndef f(r: R, b: Boolean): R = ???")
    val atGoal = counts(s"$recursive\ndef f(b: Boolean): R = ???")
    val throughAlias = counts(s"$recursive\ntype S = R\ndef f(b: Boolean): S = ???")
    val reason = "a recursive occurrence read as one value: R"
    (withSeed("f") must contain(reason))
      .and(atGoal("f") must contain(reason))
      .and(throughAlias("f") must contain(reason))
  }

  "mutually recursive traits are estimated the same way" in {
    val rows = counts(
      "trait A { def b: B; def k: Int }\ntrait B { def a: A; def j: Int }\ndef f(a: A): Int = ???"
    )
    rows("f") must contain("a recursive occurrence read as one value: A")
  }
}
