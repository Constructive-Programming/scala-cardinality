package cardinality.compiled

import cardinality.Compiled
import org.specs2.Specification

/** The library traits read as their one abstract member (register D47). */
class LawfulTraitsSpec extends Specification {

  def is = s2"""
  A library trait its one abstract member decides is that member
    as a stored value and as a constructor's parameter   $values
    as an input and as a result                          $methods
    whatever a class of the program overrides            $overridden
  """

  private def rows(code: String): Map[String, String] = {
    val report = Compiled.report("L.scala" -> s"package l\n$code")
    (report.methods.map(row => row.name.stripPrefix("l.") -> row.count.render) ++
      report.definitionRows.map(row =>
        row.definition.name.stripPrefix("l.") -> row.size.stripPrefix("≤")
      )).toMap
  }

  // At Boolean, two arguments are 4 inputs and one is 2: Int^4 = 2^128, 2^4 = 16, Int^2 = 2^64.
  // A `Callable[Boolean]` is a Boolean, and a Java function of Booleans 2^2 = 4. A definition prints
  // a wide capacity as a bound.
  def values = {
    val types = List(
      "Ordering[Boolean]" -> "2^128",
      "java.util.Comparator[Boolean]" -> "2^128",
      "Equiv[Boolean]" -> "16",
      "scala.util.hashing.Hashing[Boolean]" -> "2^64",
      "Comparable[Boolean]" -> "2^64",
      "java.util.concurrent.Callable[Boolean]" -> "2",
      "java.util.function.Function[Boolean, Boolean]" -> "4"
    )
    val found = rows(
      types.zipWithIndex
        .map { case ((tpe, _), i) => s"final case class C$i(x: $tpe)" }
        .mkString("\n")
    )
    types.indices.toList.flatMap(i => List(s"C$i", s"C$i.<init>")).map(found) ===
      types.flatMap((_, size) => List(size, size))
  }

  // `same` reads `equiv(x, x)`, one Boolean: 2^2. `flip` builds one from an `Equiv[A]` over any A:
  // at each pair (a, b) it reads `equiv` at the four pairs of a and b, 2^(2^4). `by` has one
  // `B` to compare for each `A`: the same.
  def methods = {
    val found = rows("""object M {
      |  def same[A](e: Equiv[A], x: A): Boolean = ???
      |  def flip[A](e: Equiv[A]): Equiv[A] = ???
      |  def by[A, B](f: A => B)(e: Equiv[B]): Equiv[A] = ???
      |}
      |""".stripMargin)
    List("M.same", "M.flip", "M.by").map(found) === List("4", "2^16", "2^16")
  }

  // `Loud` overrides `lt`: assumed to agree with `compare`.
  def overridden = rows("""final class Loud extends Ordering[Boolean] {
    |  def compare(x: Boolean, y: Boolean): Int = 0
    |  override def lt(x: Boolean, y: Boolean): Boolean = true
    |}
    |final case class Held(o: Ordering[Boolean])
    |""".stripMargin)("Held") === "2^128"

}
