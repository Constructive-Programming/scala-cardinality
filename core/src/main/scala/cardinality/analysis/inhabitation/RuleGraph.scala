package cardinality.analysis.inhabitation

import scala.collection.mutable

import cardinality.analysis.Estimates
import cardinality.capacity.{FinitePart, Kleene, Size, Tiers, UnitSize}

import Inhabitation.Count

/** One way to build a goal: its subgoals, and why the solver cannot vouch for it.
  *
  * Its count is `weight · (Π children)^exponent`: a ground goal's literals are its weight, and a
  * uniform split is one child raised to the split value's space. `quotient` marks an application of
  * a polymorphic input at the instantiation a goal fixes (capabilities PB2): a genuine term, so it
  * proves productivity and absurdity, but free theorems may merge it with others, so a count it
  * contributes to is exact only at 0 or 1.
  */
final private[inhabitation] case class Rule(
    children: List[Int],
    reason: Option[String] = None,
    weight: Card = Card.one,
    exponent: Card = Card.one,
    quotient: Option[String] = None
) {

  def count(values: Int => Card): Card = {
    val product = children.distinct.foldLeft(Card.one) { (p, id) =>
      p * (values(id) ^ Card.exact(children.count(_ == id)))
    }
    weight * (product ^ exponent)
  }

  /** The same count in the capacity algebra, whose coefficients round instead of outgrowing a
    * literal.
    */
  def estimate(values: Int => Size): Size = {
    val product = children.distinct.foldLeft(UnitSize) { (p, id) =>
      p * values(id).pow(Size.finite(FinitePart.exact(children.count(_ == id))))
    }
    weight.size * product.pow(exponent.size)
  }

}

/** How far the solver built a goal: by rules that carry no reason (`Proved`), only when every rule
  * is allowed (`Optimistic`), or not at all. A sum, since a proved goal is also built
  * optimistically.
  */
private[inhabitation] enum Standing {
  case Unbuilt, Optimistic, Proved

  def proved: Boolean = this == Proved
  def built: Boolean = this != Unbuilt
}

/** What the solver proved of each goal: its standing, and `absurd` maps a goal to the node of the
  * empty goal in its environment.
  */
final private[inhabitation] case class Verdicts(
    standing: Int => Standing,
    absurd: Int => Option[Int]
)

/** The rules a productive root can actually reach, counted. */
final private[inhabitation] class Live(
    private[inhabitation] val rules: Vector[List[Rule]],
    private[inhabitation] val inspect: String => Unit,
    private[inhabitation] val maxDepth: Int,
    verdicts: Verdicts
) {
  import Live.{Step, Walk}
  import verdicts.{absurd, standing}

  private[inhabitation] val totals = mutable.Map.empty[Int, Card]

  /** The root's count: with reasons, `?` (register C11, option 1), or where estimates are on the
    * reason-free rules alone as a lower bound; through a cycle, the cycle's Kleene sup (ω, ωⁿ or ε₀
    * as it settles), refused past a polymorphic instantiation unless the cycle is surely unbounded;
    * otherwise the exact total, reported past an instantiation only at 0 or 1 (PB2).
    */
  def result(root: Int): Count = {
    val (reasons, quotients) = marks(root)
    if (reasons.nonEmpty)
      // Estimate: the rules without a reason alone, a lower bound (docs/plans/estimates.md).
      Estimates
        .fallback(
          s"a lower bound, the constructions the solver does not vouch for left out: ${reasons.head}"
        )(
          new Live(rules.map(_.filter(_.reason.isEmpty)), inspect, maxDepth, verdicts).result(root)
        )
        .getOrElse(Count.Unresolved(reasons))
    else if (cyclic(root)) throughCycle(root, quotients)
    else total(root, quotients)
  }

  // A cycle settles at the sup of its unfoldings (`Kleene`), exactly where its iterates stay within
  // `Natural`'s representation; past it (`(ω + 1)^(2^32)` on the way) the capacity algebra reads
  // the same iteration, its count exact where every coefficient is, a bound otherwise. Past a
  // polymorphic instantiation a vouched cycle is at least ω, and only that much is sure: any more
  // may merge (PB2).
  private def throughCycle(root: Int, quotients: List[String]): Count =
    if (quotients.nonEmpty && !unbounded(root)) nested(quotients)(certain(root))
    else {
      val read = Natural.attempt(unfolded[Card, Natural](root)(_.count(_)).map(Count.of)) match {
        case Right(count) => Right(count)
        case Left(_)      =>
          Natural.attempt(unfolded[Size, FinitePart](root)(_.estimate(_)).map(Count.estimated))
      }
      read match {
        case Left(reason) => Count.Unresolved(List(reason))
        case Right(None)  => Count.Unresolved(List(Live.Unsettled))
        case Right(Some(count)) if quotients.isEmpty || count == Count.Countable => count
        case Right(Some(_)) => nested(quotients)(certain(root))
      }
    }

  // Estimate: applications free theorems may merge that nest without end (`ifA(c)(x, y)`, itself an
  // `F`) tell nothing of a signature: what is certain without them, a lower bound (owner ruling
  // 2026-12-23, docs/plans/estimates.md).
  private def nested(quotients: List[String])(least: => Card): Count =
    Estimates
      .fallback(
        "a lower bound, polymorphic applications that nest without end left out: " +
          quotients.head
      )(Natural.attempt(least).fold(_ => Count.Finite(1), Count.of))
      .getOrElse(Count.Unresolved(quotients))

  private lazy val unmerged = new Live(
    rules.map(_.filter(_.quotient.isEmpty)),
    inspect,
    maxDepth,
    verdicts
  )

  // At least so many terms of a goal are distinct: those with no such application, one where the
  // goal is built at all, and ω where it surely is (`unbounded`). A goal built one way alone has
  // as many as its parts give it: a record, its members' product.
  private def certain(id: Int): Card = rules(id) match {
    case _ if !standing(id).proved           => Card.zero
    case List(rule) if rule.quotient.isEmpty => rule.count(certain)
    case _                                   =>
      val sure =
        if (unmerged.cyclic(id))
          unmerged.unfolded[Card, Natural](id)(_.count(_)).getOrElse(Card.zero)
        else Live.count((unmerged, id, 0))
      if (!sure.isFinite) sure
      else if (unbounded(id)) Card.Omega
      else if (sure.isZero) Card.one
      else sure
  }

  // Estimate: the count of applications free theorems may merge, each taken as its own term, an
  // upper bound (docs/plans/estimates.md).
  private def merged(quotients: List[String], count: Count): Count =
    Estimates
      .fallback(s"an upper bound, polymorphic applications counted apart: ${quotients.head}")(count)
      .getOrElse(Count.Unresolved(quotients))

  // The Kleene iteration of the goals the root reaches, each the sum of its rules' counts from
  // nothing; None when the budget ends before it settles.
  private def unfolded[V, C](root: Int)(count: (Rule, Int => V) => V)(using
      carrier: Kleene.Carrier[V, C]
  ): Option[V] = {
    val zero = carrier.of(IndexedSeq.fill(Tiers.Count)(carrier.coefficients.zero), Tiers.MinPower)
    val nodes = mutable.LinkedHashSet(root)
    walk(root, Walk(Step.Cycle, rules))(nodes ++= _.children)
    val successors = nodes.iterator.map(id => id -> rules(id).flatMap(_.children).toSet).toMap
    def closure(from: Set[Int]): Set[Int] = {
      val seen = mutable.Set.empty[Int]
      val stack = mutable.Stack.from(from)
      while (stack.nonEmpty) {
        val id = stack.pop(); if (seen.add(id)) stack.pushAll(successors(id))
      }
      seen.toSet
    }
    val reaches = nodes.iterator.map(id => id -> closure(successors(id))).toMap
    val groups = Kleene.Groups(nodes, reaches)
    @annotation.tailrec
    def step(
        values: Map[Int, V],
        grewLastRound: Set[Int],
        tracks: Map[Set[Int], Kleene.Track[Int, V]],
        widened: Set[Int],
        budget: Int
    ): Option[V] = {
      val value = (id: Int) => values.getOrElse(id, zero)
      val evaluated = nodes.iterator
        .filterNot(widened)
        .map { id =>
          inspect("solver count")
          id -> rules(id).foldLeft(zero)((sum, rule) => carrier.plus(sum, count(rule, value)))
        }
        .toMap
      val grown = evaluated.keySet.filter { id =>
        value(id) != evaluated(id) || carrier.degree(value(id)) != carrier.degree(evaluated(id))
      }
      if (grown.isEmpty) Some(value(root))
      else if (budget <= 0) None
      else {
        val (next, limits) =
          Kleene.round(
            groups,
            Kleene.Lap(grown, grewLastRound, value, n => evaluated.getOrElse(n, value(n))),
            tracks
          )
        step(values ++ evaluated ++ limits, grown, next, widened ++ limits.keySet, budget - 1)
      }
    }
    step(Map.empty, Set.empty, Map.empty, Set.empty, Kleene.budget(nodes, groups))
  }

  private def total(root: Int, quotients: List[String]): Count = {
    val card = Live.count((this, root, 0))
    if (quotients.nonEmpty && !card.isZero && !card.isOne) merged(quotients, Count.of(card))
    else Count.of(card)
  }

  // The reasons on the rules this root reads, in the order they were met, and the polymorphic
  // applications it reads (capabilities PB2): one walk.
  private def marks(root: Int): (List[String], List[String]) = {
    val reasons = mutable.LinkedHashSet.empty[String]
    val quotients = mutable.LinkedHashSet.empty[String]
    walk(root, Walk(Step.Reasons, rules)) { rule =>
      reasons ++= rule.reason
      quotients ++= rule.quotient
      ()
    }
    (reasons.toList, quotients.toList)
  }

  // A walk that revisits a goal has a productive cycle behind it: infinitely many constructions,
  // counted at the cycle's Kleene sup.
  private def cyclic(root: Int): Boolean = {
    var found = false
    walk(root, Walk(Step.Cycle, rules))(_ => (), _ => found = true)
    found
  }

  /** Whether a cycle past a polymorphic instantiation is surely at least ω, so that the
    * instantiation's possible merges need not refuse it: the root reaches a cycle along rules that
    * carry no reason and no polymorphic instantiation, every child of every such rule is built by
    * rules without reasons, and the empty goal is not built, even optimistically, at any goal on
    * the way.
    *
    * The cycle's terms are then pairwise distinct terms of every rule along the path, each a real
    * term (its siblings have one), so at least ω; every goal on the way has a consistent context,
    * the only way further producers could merge terms (a context proving the empty type has one
    * term, an empty sibling makes a product empty). It bounds nothing from above: the count is the
    * cycle's Kleene sup. Eager reasons never reach the solver: a reading that fails is refused
    * before.
    */
  private def unbounded(root: Int): Boolean = {
    def sound(id: Int): Boolean = absurd(id).forall(node => !standing(node).built)
    def vouched(id: Int): List[Rule] =
      if (!sound(id)) Nil
      else
        rules(id).filter(r =>
          r.reason.isEmpty && r.quotient.isEmpty && r.children.forall(standing(_).proved)
        )
    var found = false
    if (standing(root).proved)
      walk(root, Walk(Step.Saturation, vouched))(
        _ => (),
        _ => found = true
      )
    found
  }

  /** One depth-budgeted walk of the rule graph from a root — the solver's traversal rule. Every
    * step is counted for the analyzer's budget, a path longer than `maxDepth` is a resource failure
    * rather than an answer, and a rule is read before its children are walked, so a node's reasons
    * are met in the order a reader would meet them.
    *
    * Reaching a rule that is already on the path is a productive cycle behind the goal: `repeat`
    * sees it, and the walk neither reads that rule nor descends into it. What the callers disagree
    * on is the walk's `Walk` mode.
    */
  private def walk(root: Int, mode: Walk)(
      read: Rule => Unit,
      repeat: Int => Unit = _ => ()
  ): Unit = {
    val onPath = mutable.Set.empty[Int]
    val finished = mutable.Set.empty[Int]
    def visit(id: Int, depth: Int): Unit = {
      inspect(mode.step.label)
      if (depth >= maxDepth) throw new Inhabitation.Limit(Inhabitation.Budget.TraversalDepth)
      if (onPath(id)) repeat(id)
      else if (!finished(id)) {
        onPath += id
        mode.rulesOf(id).foreach { rule =>
          read(rule)
          rule.children.foreach(child => visit(child, depth + 1))
        }
        onPath -= id
        finished += id
      }
    }
    visit(root, 0)
  }

}

private[inhabitation] object Live {

  val Unsettled = "a recursion whose count did not settle"

  /** A walk's budget step. Every walk answers each goal once: a goal read once has met all its
    * rules' reasons and quotients, and a second path to it would meet the same ones again, after
    * the first (the reading walk keeps them in the order first met).
    */
  enum Step(val label: String) {
    case Reasons extends Step("solver reasons")
    case Cycle extends Step("solver cycle")
    case Saturation extends Step("solver saturation")
  }

  /** A walk's step and the rules it walks a goal through (`unbounded`, which asks whether a cycle
    * is surely at least ω, keeps the vouched ones).
    */
  final case class Walk(step: Step, rulesOf: Int => List[Rule])

  // With no cycle behind it the reachable graph is a DAG, so a memo-aware hylomorphism counts
  // each goal as the sum of its rules' counts, exactly.
  val count: ((Live, Int, Int)) => Card =
    cardinality.types.Traversals.hylo[(Live, Int, Int), Card](
      (live, id, depth) => {
        live.inspect("solver count")
        if (depth >= live.maxDepth)
          throw new Inhabitation.Limit(Inhabitation.Budget.TraversalDepth)
        if (live.totals.contains(id)) Nil
        else live.rules(id).flatMap(_.children).map(child => (live, child, depth + 1))
      },
      (seed, kids) => {
        val (live, id, _) = seed
        live.totals.getOrElseUpdate(
          id, {
            val values = live.rules(id).flatMap(_.children).zip(kids).toMap
            live.rules(id).foldLeft(Card.zero)((sum, rule) => sum + rule.count(values))
          }
        )
      }
    )

}
