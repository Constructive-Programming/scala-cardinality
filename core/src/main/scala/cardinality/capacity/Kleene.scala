package cardinality.capacity

import scala.annotation.tailrec

import Tiers.{Algebra, Tiered}

/** The limit of a Kleene iteration that does not settle (omega-polynomials.md, "Decided rules"):
  * each counting algebra iterates its own system and hands every round's growth here.
  *
  * A name on a cycle whose inputs from outside its strongly connected group have stopped moving is
  * read for a window of `2·(|group| + 1)` rounds in which it grows. A cycle multiplying by ω on
  * every lap raises its degree at least once per `|group|` rounds once its group holds values, so a
  * degree that rose in more rounds than the window is unbounded, ε₀ (`List[String]`). A value that
  * grows for a whole window at one degree is the sup of its unfoldings, one unit of the tier above
  * the highest coordinate that grows (`Nat`: ω; `μX. 1 + ω + X`: `ωⁿ`; `2ω + n`: `3ω`). A degree
  * that rises a bounded number of times (an input reaching the group through a chain) only delays
  * the window. The ruling's bound, a degree past `2·(#vars + 1)`, counts rises here, not the degree
  * itself: `String^Int` has degree 2^32 without growing.
  */
private[cardinality] object Kleene {

  /** A settled cycle's reading: rounds a member's degree rose in, grown rounds since, and each
    * member's value where the reading began (`origin`) and where its degree last rose (`start`).
    */
  final case class Track[K, V](rises: Int, steady: Int, origin: Map[K, V], start: Map[K, V])

  /** One lap of the iteration: the names that grew in it and in the one before, and every name's
    * value before and after it.
    */
  final case class Lap[K, V](grown: Set[K], grewLastRound: Set[K], before: K => V, after: K => V)

  /** The cycles of a dependency graph: each name's strongly connected group (empty off a cycle). */
  final class Groups[K](names: Iterable[K], val reach: K => Set[K]) {

    // A group is read once, for all its members.
    private val groups = names.foldLeft(Map.empty[K, Set[K]]) { (found, n) =>
      if (found.contains(n)) found
      else {
        val group = reach(n).filter(reach(_)(n))
        found ++ (group + n).map(_ -> group)
      }
    }

    def group(name: K): Set[K] = groups.getOrElse(name, Set.empty)
    def cyclic(name: K): Boolean = group(name)(name)

    /** A round budget the windows fit in, each group's degree rising once a lap. */
    lazy val budget: Int =
      names.size + 8 +
        names.map(group).toSet.toList.map(g => (g.size + 1) * 2 * (g.size + 1)).sum

  }

  /** One round: the tracks carried on, and the names whose limit is read, with it. A cycle is read
    * as one: its members' sups are read together from where its reading began, so the order the
    * iteration reaches them in does not show (`A = 2·S, S = 1 + 2·A`: each ω). A member of a mutual
    * cycle may grow every other round: a track is kept between, and restarts only while an input
    * from outside the group moves (`moving`: grown this round or the last).
    */
  def round[K, V <: Tiered[C], C](
      groups: Groups[K],
      lap: Lap[K, V],
      tracks: Map[Set[K], Track[K, V]]
  )(using
      algebra: Algebra[V, C]
  ): (Map[Set[K], Track[K, V]], Map[K, V]) = {
    import algebra.coefficients
    import lap.{after, before, grown}
    val moving = grown ++ lap.grewLastRound
    // The members of a cycle reach the same names.
    def settled(g: Set[K]) = {
      val reached = groups.reach(g.head)
      !moving.exists(n => reached(n) && !g(n))
    }
    val kept = tracks.filter((g, _) => settled(g))
    val updated = grown
      .filter(groups.cyclic)
      .map(groups.group)
      .filter(settled)
      .map { g =>
        val now = g.iterator.map(n => n -> after(n)).toMap
        val was = g.iterator.map(n => n -> before(n)).toMap
        val t = kept.getOrElse(g, Track(0, 0, was, was))
        g ->
          (if (g.exists(n => now(n).degree > was(n).degree))
             t.copy(rises = t.rises + 1, steady = 0, start = now)
           else t.copy(steady = t.steady + 1))
      }
      .toMap
    val limits = updated.toList.flatMap { (g, t) =>
      val window = 2 * (g.size + 1)
      def moved(from: Map[K, V]) = g.filter(n => from(n) != after(n))
      if (t.rises > window)
        moved(t.origin).map(n => n -> algebra.keep(after(n), algebra.unit(Tier.Epsilon)))
      else if (t.steady >= window) moved(t.start).map(n => n -> limit(t.start(n), after(n)))
      else Nil
    }.toMap
    ((kept ++ updated).filter((g, _) => !g.exists(limits.contains)), limits)
  }

  /** Where an iteration ended: the state its last lap read, what each name evaluated to there, and
    * the names still growing, none where it settled and some where the budget ended first.
    */
  final case class End[K, V, S](state: S, evaluated: Map[K, V], grown: Set[K])

  /** The iteration of a system from `start`, each cycle's limit read from its iterates and kept:
    * `evaluate` gives each name but those with a limit its next value in a state.
    */
  def iterate[K, V <: Tiered[C], C, S](groups: Groups[K], start: S)(
      value: (S, K) => V,
      update: (S, Map[K, V]) => S,
      evaluate: (S, Set[K]) => Map[K, V]
  )(using algebra: Algebra[V, C]): End[K, V, S] = {
    import algebra.coefficients
    @tailrec
    def step(
        state: S,
        grewLastRound: Set[K],
        tracks: Map[Set[K], Track[K, V]],
        limited: Set[K],
        budget: Int
    ): End[K, V, S] = {
      val evaluated = evaluate(state, limited)
      val before = value(state, _: K)
      val grown = evaluated.keySet.filter { name =>
        val (was, now) = (before(name), evaluated(name))
        was != now || was.degree != now.degree
      }
      if (grown.isEmpty || budget <= 0) End(state, evaluated, grown)
      else {
        val lap = Lap(grown, grewLastRound, before, n => evaluated.getOrElse(n, before(n)))
        val (next, limits) = round(groups, lap, tracks)
        step(update(state, evaluated ++ limits), grown, next, limited ++ limits.keySet, budget - 1)
      }
    }
    step(start, Set.empty, Map.empty, Set.empty, groups.budget)
  }

  /** The sup of a value growing at one degree: the coordinates above the highest one that grows
    * stay, the tier above it (`Tiers.above`: finite to ω, ω to `ωⁿ`) gains one unit, and everything
    * under that tier goes (`2ω + n` to `3ω`). At `ωⁿ` and ε₀ the tier is its own limit, normalized
    * to one unit (policy B), an `ωⁿ` one degree higher.
    */
  def limit[V <: Tiered[C], C](before: V, after: V)(using algebra: Algebra[V, C]): V = {
    val c = algebra.coefficients
    val (was, now) = (before.coordinates, after.coordinates)
    val growing =
      Tier.falling.find(i => i.of(was) != i.of(now)).getOrElse(Tier.Power)
    val target = Tiers.above(growing)
    val coefficient = if (target == growing) c.one else c.add(target.of(now), c.one)
    algebra.keep(
      after,
      algebra.of(
        Tier.rising.map(i =>
          if (i.ordinal > target.ordinal) i.of(now) else if (i == target) coefficient else c.zero
        ),
        if (growing == Tier.Power) Tiers.saturated(BigInt(after.powerDegree) + 1)
        else after.powerDegree
      )
    )
  }

}
