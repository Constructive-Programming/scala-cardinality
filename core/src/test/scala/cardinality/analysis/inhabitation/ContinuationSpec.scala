package cardinality.analysis.inhabitation

import cardinality.analysis.inhabitation.Inhabitation.Count
import cardinality.{Compiled, Pending}
import org.specs2.Specification

/** Methods whose one argument takes a function back (issue #53, after the `curryhoward` library):
  * what a type variable's answer may be built from is the argument alone.
  */
class ContinuationSpec extends Specification {

  def is = s2"""
  A parametric method over a function that takes a function
    is one value of the answer type                     ${waits("answer")}
    is one of two over a Boolean answer                 ${waits("truth", Count.Finite(2))}
    applies an either eliminator any number of times    ${waits("either")}
    applies a continuation of Peirce's law likewise     ${waits("peirce")}
  A closed method over the same nesting is a tower      $closed
  """

  private lazy val counts: Map[String, Count] = Compiled
    .report("C.scala" -> """package c
      |object U {
      |  def answer[A]: ((A => String) => A) => A = ???
      |  def truth[A]: ((A => Boolean) => A) => A = ???
      |  def either[A, B]: (Either[A, A => B] => B) => B = ???
      |  def peirce[A, B]: ((((A => B) => A) => A) => B) => B = ???
      |  def closed(k: (((Boolean => Boolean) => Boolean) => Boolean) => Boolean): Boolean = ???
      |}
      |""".stripMargin)
    .methods
    .map(row => row.name.stripPrefix("c.U.") -> row.count)
    .toMap

  // The count each has, where the solver refuses: it applies no function to a function it builds
  // that may use the same function again.
  // - `answer`: `g(h)` for an `h: A => String`. `h` is given an `A` it cannot look into, so it is a
  //   constant: one of the Strings, ω (∀A. ((A => S) => A) => A is S). `truth`: likewise 2.
  // - `either`: `k` is an `l: A => B` and an `r: (A => B) => B`. t0 = r(l), t(n + 1) = r(_ => t(n)):
  //   at `A` one value and `B` the naturals, with `r(h) = h(a) + 1`, no two are equal. ω.
  // - `peirce`: with `p(x) = g => g(_ => x)`, x0 = k(g => g(a => k(_ => a))), x(n + 1) = k(p(x(n))).
  //   At `A` two values and `B` the naturals the p(x) are apart, and no `_ => a` is one of them: a
  //   `k` with `k(p(x)) = x + 1`, else 0, tells every x(n) apart. ω.
  private def waits(method: String, count: Count = Count.Countable) =
    Pending.untilFixed(s"a function given back to its own argument: ${count.render}")(
      counts(method) === count
    )

  // 2^2 = 4, 2^4, 2^16 and 2^65536 values of the nested domains: one of 2^(2^65536).
  def closed = counts("closed").render === "2^(2^(2^16))"

}
