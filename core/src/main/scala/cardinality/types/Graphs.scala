package cardinality.types

import scala.annotation.tailrec

/** Reachability in a finite directed graph, given as each node's successors. */
private[cardinality] object Graphs {

  /** Every node a path from `frontier` reaches, the frontier included. */
  @tailrec def reachable[A](
      successors: A => Set[A],
      frontier: Set[A],
      seen: Set[A] = Set.empty[A]
  ): Set[A] = {
    val next = frontier -- seen
    if (next.isEmpty) seen
    else reachable(successors, next.flatMap(successors), seen ++ next)
  }

  /** The graph a list of edges draws: each node to the nodes one edge leads to. */
  def fromEdges[A](edges: Iterable[(A, A)]): Map[A, Set[A]] =
    edges.groupMapReduce(_._1)(edge => Set(edge._2))(_ ++ _)

  /** The first value `step` leaves unchanged, starting from `start`. */
  @tailrec def fixpoint[A](start: A)(step: A => A): A = {
    val next = step(start)
    if (next == start) start else fixpoint(next)(step)
  }

  /** The nodes on a cycle: each one a path of one step or more leads back to. */
  def cyclic[A](graph: Map[A, Set[A]]): Set[A] = {
    val successors = graph.withDefaultValue(Set.empty)
    graph.keySet.filter(node => reachable(successors, successors(node)).contains(node))
  }

}
