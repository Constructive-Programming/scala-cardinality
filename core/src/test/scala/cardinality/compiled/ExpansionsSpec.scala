package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** Classes read once each (`Expansions`): what a reading kept must not change. */
class ExpansionsSpec extends Specification with cardinality.Tables {

  def is = s2"""
  A class read before
    is read again where another class is being read       $cut
    logs its estimates again                              $logged
    spares the paths between mutually recursive classes  $mutual
    and so where the module declares them                $declared
    reads each class past a number of them as one value  $limit
    is no bound where the class may have no value        $empty
  """

  private def counts(code: String): Map[String, Count] =
    Compiled.counts(List(Compiled.Input("E.scala", code)))

  // Each cycle goes through a function, whose recursion has no exact reading (`RecursiveData`). A
  // recursive occurrence is one value (`EstimatesSpec.recursive`). Reading `a`, the `B` inside
  // holds an `Option` of a cut `A`, 2 values, so `A` has 3; reading `b`, `B` has 3 likewise and not the
  // 2 it had inside `A`. Boolean^(3·3) = 2^9.
  def cut =
    Estimates.estimating(
      counts("""package e
        |final case class A(b: Option[() => B])
        |final case class B(a: Option[() => A])
        |object U { def f(a: A, b: B): Boolean = ??? }
        |""".stripMargin)
    )("e.U.f") === Count.Estimate(
      Count.Finite(512),
      List("A", "B").map("a lower bound, a recursive occurrence read as one value: e." + _)
    )

  // What a reading logs is logged by each row that takes it, once each, and by none outside one.
  def logged = Estimates.estimating {
    def read = Estimates.fallback("low")(1).toList ++ Estimates.fallback("low")(2)
    val (kept, _) = Estimates.collecting(Estimates.recording(read))
    (kept === (List(1, 2) -> List("low" -> Estimates.Site.Single)))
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
  // reading, and `C0` reaches 9! paths. Past 1000 classes the reading takes each as one value, so
  // `C0` has at least the values left: a Boolean of it is a power of 2 too large to write out.
  def limit = Estimates.estimating(
    counts(s"${classes(10)}\nobject U { def f(c: C0): Boolean = ??? }")
  )("e.U.f") must beLike {
    case Count.Estimate(count, reasons) =>
      count
        .atLeast(2)
        .must(beTrue)
        .and(
          reasons must contain("a lower bound, a class past 1000 others read as one value: e.C0")
        )
  }

  // No `Z` is ever built, so one function takes it: exactly 1. As one value it is taken by 2, which
  // is no lower bound. Nor has `P[Boolean]` a value, whose one case is a `P[Int]`: `Q` has none.
  // `V` has one, though it holds `W` twice: 2 for each `Option`, 4 values, 2^4.
  def empty = {
    val found = Estimates.estimating(counts("""package e
      |final case class Z(z: Z)
      |sealed trait P[A]
      |final case class C(q: Q) extends P[Int]
      |final case class Q(p: P[Boolean], q: Option[() => Q])
      |final case class V(a: W, b: W)
      |final case class W(v: Option[() => V])
      |object U { def f(z: Z): Boolean = ???; def g(q: Q): Boolean = ???; def h(v: V): Boolean = ??? }
      |""".stripMargin))
    def why(name: String) = found(s"e.U.$name") match {
      case Count.Estimate(_, reasons) => reasons
      case count                      => List(count.toString)
    }
    counted(found)(
      Count.Estimate(Count.Finite(2), List(s"${one}Z")) -> "e.U.f",
      Count.Estimate(Count.Finite(16), List(s"a lower bound, ${one}V")) -> "e.U.h"
    ).and(why("g") must contain(s"${one}Q"))
  }

  private val one = "a recursive occurrence read as one value: e."

  private val use = "package u\ndef f(c: e.C0): Boolean = ???"
  private val recursive: Count = Count.Unresolved(List("recursive type not read: e.C0"))

  // `size` classes, each holding every other.
  private def classes(size: Int): String = {
    val names = List.tabulate(size)(i => s"C$i")
    val declared = names.map { name =>
      val fields =
        names.filter(_ != name).map(other => s"${other.toLowerCase}: Option[() => $other]")
      s"final case class $name(${fields.mkString(", ")})"
    }
    s"package e\n${declared.mkString("\n")}"
  }

}
