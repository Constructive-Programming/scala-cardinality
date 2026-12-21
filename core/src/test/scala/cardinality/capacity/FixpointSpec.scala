package cardinality.capacity

import org.specs2.Specification

/** The ν completion of `Fixpoint` over a system built by hand, as `compiled.Stored` builds one: a
  * family too wide to read through the compiled front end in a spec's time. The expected size is
  * derived in its example's comment.
  */
class FixpointSpec extends Specification {

  def is = s2"""
  The coinductive completion of a lazy cycle
    a parent's children past a byte are counted, not wrapped  $wide
  """

  final private case class Values(sizes: Map[String, Size], blocked: Set[String])

  private given Store[String, Values] with {

    extension (values: Values) {
      def value(name: String): Size = values.sizes.getOrElse(name, NothingSize)

      def withValues(more: Iterable[(String, Size)]): Values =
        values.copy(sizes = values.sizes ++ more)

      def withBlocked(more: Iterable[(String, Blocked)]): Values =
        values.copy(blocked = values.blocked ++ more.map(_._1))

    }

  }

  // `sealed trait P` with `n` children `final class Ci(t: => P) extends P`: P = Σ Ci, and each Ci
  // holds a `P` by name, so it demands nothing (its equation reads P, μ 0 from the empty type).
  private def family(n: Int): Values = {
    val children = List.tabulate(n)(i => s"C$i")
    val eqs = ("P" -> ((v: Values) => children.map(v.value).foldLeft(NothingSize)(_ + _))) ::
      children.map(c => c -> ((v: Values) => v.value("P")))
    val edge = Fixpoint.Continuation[String, Values](
      "P",
      Fixpoint.Continuation.Kind.Deterministic,
      _.value("P"),
      _ => UnitSize
    )
    val nu = Fixpoint.Lazy(
      arms =
        children.map(c => c -> List(Fixpoint.Arm(List(edge), _ => UnitSize, Set(), Set()))).toMap,
      parents = Map("P" -> children)
    )
    val deps = Map("P" -> children.toSet) ++ children.map(_ -> Set("P"))
    Fixpoint.solve(eqs, Values(Map.empty, Set.empty), nu, Fixpoint.reaches(deps))
  }

  // Each lap picks one of the n children, and a child's one hole holds no label of its own: the
  // label space per lap is n, and P is an endless stream of it, n^ω = ω for any n ≥ 2 (as an
  // endless Boolean stream, 2^ω); each child holds one P, ω too. Past 127 children the parent's
  // label count wrapped in a byte: 128 read -128 (whose power still read ω) and 256 read 0, which
  // emptied the lap: P and every child read 0, a wrong number.
  private def wide =
    List(2, 127, 128, 256).map { n =>
      val solved = family(n)
      (solved.value("P").render, solved.value(s"C${n - 1}").render, solved.blocked)
    } must_== List.fill(4)(("ω", "ω", Set.empty[String]))

}
