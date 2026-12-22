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
  def mutual = {
    val names = List.tabulate(11)(i => s"C$i")
    val classes = names.map { name =>
      val fields = names.filter(_ != name).map(other => s"${other.toLowerCase}: Option[$other]")
      s"final case class $name(${fields.mkString(", ")})"
    }
    val report = Compiled.reportOver(
      Nil,
      Compiled.dependency("lib", s"package e\n${classes.mkString("\n")}"),
      "U.scala" -> "package u\ndef f(c: e.C0): Boolean = ???"
    )
    report.methods.map(_.count) ===
      List(Count.Unresolved(List("recursive type not read: e.C0")))
  }

}
