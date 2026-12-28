package cardinality.analysis.inhabitation

import scala.collection.mutable

import cardinality.analysis.Estimates
import cardinality.capacity.{Coefficients, FinitePart, Kleene, Tier, Tiered, Tiers}
import cardinality.types.Graphs
import dev.constructive.eo.data.PSVec
import dev.constructive.eo.schemes.Schemes

import Inhabitation.Count

/** One way to build a goal: its subgoals, and why the solver cannot vouch for it.
  *
  * Its count is `weight · (Π children)^exponent`: a ground goal's literals are its weight, and a
  * uniform split is one child raised to the split value's space. `quotient` marks an application of
  * a polymorphic input at the instantiation a goal fixes (capabilities PB2): a genuine term, so it
  * proves productivity and absurdity, but free theorems may merge it with others, so a count it
  * contributes to is exact only at 0 or 1. The first `once` children are not raised: finitely many
  * branches beside the ones `exponent` counts, the shorter lengths of a sequence (`Sequences`) or
  * the least a callable's calls give (`Family`), or every case of a sum. Infinitely many others
  * absorb them, and the choices of all are one ε₀ where they reach it, as a power's are. `over` is
  * a goal whose count the rest is raised to, a choice for each of its values (a map's keys), which
  * the rule does not need built: over none there is one choice. A `filled` rule builds the maps
  * with an entry from its two children, a value and a key: one optional value for each key, less
  * the empty map.
  */
final private[inhabitation] case class Rule(
    children: List[Int],
    reason: Option[String] = None,
    weight: Card = Card.one,
    exponent: Card = Card.one,
    quotient: Option[String] = None,
    once: Int = 0,
    over: Option[Int] = None,
    filled: Boolean = false
) {

  /** Every goal its count reads. */
  def read: List[Int] = children ++ over

  /** Its count in the algebra `read` takes a card to: exactly in `Card`'s own, or in the capacity
    * algebra, whose coefficients round instead of outgrowing a literal.
    */
  def count[C: Coefficients](values: Int => Tiered[C])(read: Card => Tiered[C]): Tiered[C] = {
    val few = children.take(once).map(values).foldLeft(Tiers.one[C])(_.beside(_))
    val raised = children.drop(once)
    val rest =
      if (filled) (Tiers.one[C] + values(children.head)).pow(values(children.last)).less
      else
        raised.distinct
          .map(id => values(id).repeated(read(Card.exact(raised.count(_ == id)))))
          .foldLeft(Tiers.one[C])(_ * _)
          .pow(over.fold(read(exponent))(values))
    few.top match {
      case Tier.Finite if rest.hasInfinite && !few.isZero => rest
      case _                                              => read(weight) * few.beside(rest)
    }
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

private[inhabitation] object Standing {

  def of(proved: Boolean, built: Boolean): Standing =
    if (proved) Proved else if (built) Optimistic else Unbuilt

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
    verdicts: Verdicts
) {
  import Live.Step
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
          keeping(_.reason.isEmpty).result(root)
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
      val read = Natural.attempt(unfolded[Natural](root)(identity).map(Count.of)) match {
        case Right(count) => Right(count)
        case Left(_)      =>
          Natural.attempt(unfolded[FinitePart](root)(Card.size).map(Count.estimated))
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
      )(Natural.attempt(Natural.rounding(least)).fold(_ => Count.Finite(1), Count.of))
      .getOrElse(Count.Unresolved(quotients))

  private def keeping(rule: Rule => Boolean) =
    new Live(rules.map(_.filter(rule)), inspect, verdicts)

  private lazy val unmerged = keeping(_.quotient.isEmpty)

  // At least so many terms of a goal are distinct: those with no such application, one where the
  // goal is built at all, and ω where it surely is (`unbounded`). A goal built one way alone has
  // as many as its parts give it: a record, its members' product.
  private def certain(id: Int): Card = rules(id) match {
    case _ if !standing(id).proved           => Card.zero
    case List(rule) if rule.quotient.isEmpty => rule.count(certain)(identity)
    case _                                   =>
      val sure =
        if (unmerged.cyclic(id))
          unmerged.unfolded[Natural](id)(identity).getOrElse(Card.zero)
        else Live.count((unmerged, id))
      if (sure.hasInfinite) sure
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
  private def unfolded[C: Coefficients](root: Int)(read: Card => Tiered[C]): Option[Tiered[C]] = {
    val nodes = mutable.LinkedHashSet(root)
    walk(root, Step.Cycle, rules)(nodes ++= _.read)
    val successors = nodes.iterator.map(id => id -> rules(id).flatMap(_.read).toSet).toMap
    val reaches =
      nodes.iterator.map(id => id -> Graphs.reachable(successors, successors(id))).toMap
    def value(values: Map[Int, Tiered[C]], id: Int) = values.getOrElse(id, Tiers.zero)
    val end = Kleene.iterate(new Kleene.Groups(nodes, reaches), Map.empty[Int, Tiered[C]])(
      value,
      _ ++ _,
      (values, limited) =>
        nodes.iterator
          .filterNot(limited)
          .map { id =>
            inspect("solver count")
            id -> rules(id)
              .foldLeft(Tiers.zero[C])((sum, rule) => sum + rule.count(value(values, _))(read))
          }
          .toMap
    )
    Option.when(end.grown.isEmpty)(value(end.state, root))
  }

  private def total(root: Int, quotients: List[String]): Count = {
    val card = Live.count((this, root))
    if (quotients.nonEmpty && !card.isZero && !card.isOne) merged(quotients, Count.of(card))
    else Count.of(card)
  }

  // The reasons on the rules this root reads, in the order they were met, and the polymorphic
  // applications it reads (capabilities PB2): one walk.
  private def marks(root: Int): (List[String], List[String]) = {
    val reasons = mutable.LinkedHashSet.empty[String]
    val quotients = mutable.LinkedHashSet.empty[String]
    walk(root, Step.Reasons, rules) { rule =>
      reasons ++= rule.reason
      quotients ++= rule.quotient
      ()
    }
    (reasons.toList, quotients.toList)
  }

  // A walk that revisits a goal has a productive cycle behind it: infinitely many constructions,
  // counted at the cycle's Kleene sup.
  private def cyclic(root: Int): Boolean = repeats(root, Step.Cycle, rules)

  private def repeats(root: Int, step: Step, rulesOf: Int => List[Rule]): Boolean = {
    var found = false
    walk(root, step, rulesOf)(_ => (), _ => found = true)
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
          r.reason.isEmpty && r.quotient.isEmpty && r.read.forall(standing(_).proved)
        )
    standing(root).proved && repeats(root, Step.Saturation, vouched)
  }

  /** One walk of the rule graph from a root — the solver's traversal rule. Every step is counted
    * for the analyzer's budget, and a rule is read before its children are walked, so a node's
    * reasons are met in the order a reader would meet them.
    *
    * Reaching a rule that is already on the path is a productive cycle behind the goal: `repeat`
    * sees it, and the walk neither reads that rule nor descends into it. Each goal is answered
    * once: a second path to it would meet the same reasons and quotients again. `step` is what the
    * budget names, and `rulesOf` the rules a goal is walked through.
    */
  private def walk(root: Int, step: Step, rulesOf: Int => List[Rule])(
      read: Rule => Unit,
      repeat: Int => Unit = _ => ()
  ): Unit = {
    val onPath = mutable.Set.empty[Int]
    val finished = mutable.Set.empty[Int]
    def visit(id: Int): Unit = {
      inspect(step.label)
      if (onPath(id)) repeat(id)
      else if (!finished(id)) {
        onPath += id
        rulesOf(id).foreach { rule =>
          read(rule)
          rule.read.foreach(child => visit(child))
        }
        onPath -= id
        finished += id
      }
    }
    visit(root)
  }

}

private[inhabitation] object Live {
  val Unsettled = "a recursion whose count did not settle"

  /** A count capped at one implementation: an unresolved one stays so. */
  def atMostOne(count: Count): Count = count match {
    case _: Count.Unresolved               => count
    case Count.Finite(n) if n <= BigInt(1) => count
    case _                                 => Count.Finite(1)
  }

  /** What a walk spends the budget as. */
  enum Step(val label: String) {
    case Reasons extends Step("solver reasons")
    case Cycle extends Step("solver cycle")
    case Saturation extends Step("solver saturation")
  }

  // With no cycle behind it the reachable graph is a DAG, so a memo-aware hylomorphism counts
  // each goal as the sum of its rules' counts, exactly.
  val count: ((Live, Int)) => Card =
    Schemes.untyped
      .hylo[(Live, Int), Card](
        (live, id) => {
          live.inspect("solver count")
          if (live.totals.contains(id)) PSVec.empty
          else PSVec.from(live.rules(id).flatMap(_.read).map(child => (live, child)))
        },
        (seed, kids) => {
          val (live, id) = seed
          live.totals.getOrElseUpdate(
            id, {
              val values = live.rules(id).flatMap(_.read).zip(kids.toList).toMap
              live.rules(id).foldLeft(Card.zero)((sum, rule) => sum + rule.count(values)(identity))
            }
          )
        }
      )
      .get

}
