package cardinality.compiled

import scala.collection.mutable
import scala.util.{Random, Try}

import cardinality.types.Graphs
import org.specs2.mutable.Specification

/** `Fixed` against plain reachability: what a node of a graph reaches is the union of what the
  * nodes it names reach, and itself.
  */
class FixedSpec extends Specification {

  final private class Node(val name: Int) { var next: List[Node] = Nil }

  private def graph(size: Int, edges: Int, random: Random): List[Node] = {
    val nodes = List.tabulate(size)(Node(_))
    List.fill(edges)(nodes(random.nextInt(size))).foreach { from =>
      from.next = nodes(random.nextInt(size)) :: from.next
    }
    nodes
  }

  "a union over a graph with cycles is what each node reaches, each node read once" >> {
    val random = Random(20261224)
    List.fill(200)(graph(12, random.nextInt(30), random)).forall { nodes =>
      val fixed = Fixed[Set[Int]](Set.empty, _ => false)
      val reads = mutable.Map.empty[Int, Int].withDefaultValue(0)
      def reaches(node: Node): Set[Int] = fixed(node) {
        reads(node.name) += 1
        node.next.map(reaches).foldLeft(Set(node.name))(_ ++ _)
      }
      nodes.forall(n => reaches(n) == Graphs.reachable[Node](_.next.toSet, Set(n)).map(_.name)) &&
      reads.values.forall(_ == 1)
    } must beTrue
  }

  "a settled answer ends the reading of a cycle, and holds for all of it" >> {
    val random = Random(20261225)
    List.fill(200)(graph(12, random.nextInt(30), random)).forall { nodes =>
      val fixed = Fixed[Boolean](false, identity)
      def finds(node: Node): Boolean = fixed(node)(node.name == 0 || node.next.exists(finds))
      nodes
        .forall(n => finds(n) == Graphs.reachable[Node](_.next.toSet, Set(n)).exists(_.name == 0))
    } must beTrue
  }

  "a read that fails leaves nothing behind" >> {
    val List(a, b) = List("a", "b").map(new String(_)): @unchecked
    val fixed = Fixed[Set[String]](Set.empty, _ => false)
    val failed = Try(fixed(a)(fixed(b)(fixed(a)(Set.empty) + "b") ++ sys.error("unread")))
    (failed.isFailure must beTrue).and(
      fixed(b)(fixed(a)(Set("a")) + "b") must beEqualTo(Set("a", "b"))
    )
  }
}
