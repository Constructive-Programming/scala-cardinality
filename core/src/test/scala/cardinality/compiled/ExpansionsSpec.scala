package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** Classes read once each (`Expansions`): what a reading kept must not change. */
class ExpansionsSpec extends Specification {

  def is = s2"""
  A class read before
    is read again where another class is being read       $cut
    logs its estimates again                              $logged
    spares the paths between mutually recursive classes  $mutual
    and so where the module declares them                $declared
    is refused past a number of classes                  $limit
  """

  private def counts(code: String): Map[String, Count] =
    Compiled
      .analyze(List(Compiled.Input("E.scala", code)))
      .map(entry => entry.name -> entry.count)
      .toMap

  // A recursive occurrence is one value (`EstimatesSpec.recursive`). Reading `a`, the `B` inside
  // holds `Option` of a cut `A`, 2 values, so `A` has 3; reading `b`, `B` has 3 likewise and not the
  // 2 it had inside `A`. Boolean^(3·3) = 2^9.
  def cut =
    Estimates.estimating(
      counts("""package e
        |final case class A(b: Option[B])
        |final case class B(a: Option[A])
        |object U { def f(a: A, b: B): Boolean = ??? }
        |""".stripMargin)
    )("e.U.f") === Count.Estimate(
      Count.Finite(512),
      List("A", "B").map("a recursive occurrence read as one value: e." + _)
    )

  // What a reading logs is logged by each row that takes it, once each, and by none outside one.
  def logged = Estimates.estimating {
    def read = Estimates.fallback("low")(1).toList ++ Estimates.fallback("low")(2)
    val (kept, _) = Estimates.collecting(Estimates.recording(read))
    (kept === (List(1, 2) -> List("low" -> false)))
      .and(Estimates.collecting(Estimates.replay(kept._2)) === (() -> List("low")))
      .and(Estimates.recording(read) === (Nil -> Nil))
  }

  // Eleven classes of a dependency, each holding every other: about 11! paths, and 2^11 sets of
  // classes being read. The first path back reaches `C0` from its first field's first field.
  def mutual = Compiled
    .reportOver(Nil, Compiled.dependency("lib", classes(11)), "U.scala" -> use)
    .methods
    .map(_.count) === List(recursive)

  // The stored side reads ten of them too: it stops at the first path back, and solves a system.
  def declared = Compiled
    .report("E.scala" -> classes(10), "U.scala" -> use)
    .methods
    .find(_.name.endsWith("f"))
    .map(_.count) must beSome(recursive)

  // With estimates on no path back refuses: each set of the ten classes being read has its own
  // reading, and `C0` reaches 10! paths. The reading stops there and gives no number.
  def limit = Estimates.estimating(
    counts(s"${classes(10)}\nobject U { def f(c: C0): Boolean = ??? }")
  )("e.U.f") must beLike {
    case Count.Unresolved(List(reason)) =>
      reason must startWith("a class whose reading takes more than 2000 others: e.C")
  }

  private val use = "package u\ndef f(c: e.C0): Boolean = ???"
  private val recursive: Count = Count.Unresolved(List("recursive type not read: e.C0"))

  // `size` classes, each holding every other.
  private def classes(size: Int): String = {
    val names = List.tabulate(size)(i => s"C$i")
    val declared = names.map { name =>
      val fields = names.filter(_ != name).map(other => s"${other.toLowerCase}: Option[$other]")
      s"final case class $name(${fields.mkString(", ")})"
    }
    s"package e\n${declared.mkString("\n")}"
  }

}
