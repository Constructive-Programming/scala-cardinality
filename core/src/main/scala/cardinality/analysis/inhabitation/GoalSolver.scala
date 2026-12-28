package cardinality.analysis.inhabitation

import scala.PartialFunction.cond
import scala.collection.mutable

import cardinality.analysis.Estimates
import cardinality.capacity.Tier
import cardinality.types.Graphs

import Inhabitation.{Binder, Binding, Count, Head, Shape}
import Shape.*

/** The proof-counting search behind `Inhabitation.count`: goals are memoised environments and
  * targets, each with the rules that build it, counted over the rules a productive root reaches.
  */
final private[inhabitation] class GoalSolver(
    maxStates: Int,
    inspect: String => Unit,
    values: Shape => Option[Shape]
) {
  import GoalSolver.*

  private val nodes = mutable.ArrayBuffer.empty[List[Rule]]
  private val memo = mutable.Map.empty[(List[Value], Shape), Int]
  private val prepared = mutable.Map.empty[List[Value], Reads]
  private val absurd = mutable.Map.empty[Int, Int]
  // The context each absurdity goal reads, and whether a context has a model (`ContextModels`).
  private val absurdContexts = mutable.Map.empty[Int, List[Value]]
  private val models = mutable.Map.empty[List[Shape], Boolean]
  // The goals left without constructions by a cut: past the state budget (`StateCut`, `FamilyCut`)
  // or nesting too deep (`DepthCut`).
  private val cuts = mutable.Set.empty[Int]
  private val witnesses = mutable.Map.empty[(List[String], Int), Atom]
  private val reservedAtoms = mutable.Set.empty[String]
  // A neutral's place in a path: its structure, numbered once per solver run.
  private val neutrals = mutable.Map.empty[NeutralSaturation.Neutral, Int]
  // The path of the value each spent marker calls.
  private val cased = mutable.Map.empty[List[String], NeutralSaturation.Neutral]
  // The source name of each binding the measurement named, by id.
  private val labels = mutable.Map.empty[String, String]
  // An instance's place in a path: its shape, numbered once per solver run.
  private val instanceNumbers = mutable.Map.empty[Shape, Int]
  // What a context supplies its polymorphic paths (PB5), read once per context.
  private val supplies = mutable.Map.empty[List[Shape], PolymorphicMembers.Supply]
  // The value space of each closed shape met (`closedSplit`), read once.
  private val spaces = mutable.Map.empty[Shape, Option[Card]]
  // The values of a declared type's key, read once.
  private val keyed = mutable.Map.empty[Shape, Option[Shape]]
  // Whether a sequence was split by its length, and the length that settles it (`Sequences`).
  private var sequences = false
  private var reach = Option.empty[Int]
  private var witnessNumber = 0
  private var work = 0
  // How deep each type constructor nests in the types supplied: the inputs' and the result's.
  private var largest = Map.empty[Head, Int]

  def run(bindings: List[Binding], result: Shape): Count = {
    largest = Shape.nesting(result :: bindings.map(_.shape))
    reservedAtoms ++= bindings.flatMap(_.shape.names)
    reservedAtoms ++= result.names
    reach = Sequences.reach(bindings, result)
    labels ++= bindings.flatMap(binding => binding.label.map(binding.id -> _))
    val env = bindings.distinct.map(binding => Value(List("input", binding.id), binding.shape))
    val root = goal(env, result)
    // Estimate: a cut goal an absurdity proof reaches may hide that the context is absurd, where
    // the count is 1; else it is at least the cut count. The lesser of the two, a lower bound.
    val hidden = hidesAbsurdity && estimated(HiddenCut, spentStates)
    val count = solved(root)
    // Estimate: the count at the lengths read, a lower bound.
    val decided =
      if (settles(count) || !Estimates.refuses(s"${Estimates.Lower}, ${Sequences.Undecided}")) count
      else Count.Unresolved(List(Sequences.Undecided))
    if (hidden) Live.atMostOne(decided) else decided
  }

  // Whether the lengths read settle a count: none is needed, or it can be no larger.
  private def settles(count: Count): Boolean =
    !sequences || reach.nonEmpty || count.isZero ||
      count.tier.forall(_ == Tier.Epsilon)

  private def solved(root: Int): Count = {
    val productive = leastProductive(allowUnresolved = true)
    // A root with no productive rule has no implementation at all, not an unknown one.
    if (!productive(root)) covered(Count.Finite(0), vacuous = false)
    else {
      val proved = leastProductive(allowUnresolved = false)
      val live = nodes.indices.map { id =>
        // An inhabited empty type proves the context impossible. All expressions under that
        // assumption are observationally equal (the unique map out of the empty type). In
        // particular, two different ways to call an A => Nothing are not two inhabitants.
        if (absurd.get(id).exists(proved)) List(Rule(Nil))
        else nodes(id).filter(_.children.forall(productive))
      }.toVector
      val standing = (id: Int) =>
        if (proved(id)) Standing.Proved
        else if (productive(id)) Standing.Optimistic
        else Standing.Unbuilt
      val verdicts = Verdicts(standing, absurd.get)
      covered(
        new Live(live, inspect, verdicts).result(root),
        absurd.get(root).exists(proved)
      )
    }
  }

  // PB2's boundary: a polymorphic input whose result is a bare binder may be instantiated at a
  // compound type whose value is then applied, projected or cased (`run[(B, B)](swap, (b1, b2))._1`
  // is b1 for even numerals and b2 for odd ones), a term no goal-fixed instantiation represents.
  // Such terms do not make a context proved absurd consistent; any other count is refused, an
  // infinite one included.
  private def covered(count: Count, vacuous: Boolean): Count = {
    val reasons = memo.keys.toList.flatMap { (env, _) =>
      val shapes = live(env).map(_.shape)
      shapes
        .collect { case poly: Poly => poly }
        .flatMap(PolymorphicMembers.uncovered(_, supply(shapes)))
    }.distinct
    count match {
      // An infinite count is no longer a cap the uncovered members cannot raise (D2's ω): it
      // carries their reasons as a finite one does.
      case _ if reasons.isEmpty || vacuous => count
      case _: Count.Unresolved             => count
      // Estimate: the goal-fixed instantiations alone, a lower bound (docs/plans/estimates.md).
      case _ =>
        Estimates
          .fallback(s"a lower bound, instantiations not searched for left out: ${reasons.head}")(
            count
          )
          .getOrElse(Count.Unresolved(reasons))
    }
  }

  // The least set of goals that can be built from nothing: a rule counts once every child does.
  private def leastProductive(allowUnresolved: Boolean): mutable.Set[Int] = {
    val productive = mutable.Set.empty[Int]
    var changed = true
    while (changed) {
      changed = false
      nodes.indices.foreach { id =>
        inspect("solver productivity")
        val available = nodes(id).filter(r => allowUnresolved || r.reason.isEmpty)
        if (!productive(id) && available.exists(_.children.forall(productive))) {
          productive += id
          changed = true
        }
      }
    }
    productive
  }

  // A goal is the environment it can read plus the shape it must produce, memoised so a cycle
  // becomes a re-visited node rather than another pass.
  private def goal(raw: List[Value], target: Shape): Int = {
    inspect("solver goal")
    // Estimate: a goal nesting a type constructor deeper than any type supplied does, one level more
    // allowed, is built by none of its constructions, a lower bound (a polymorphic capability may
    // ask for `F[F[A]]` to build `F[A]`, without end).
    val nested = target.nesting.exists((head, n) => n > largest.getOrElse(head, 0) + 1)
    if (nested && estimated(DepthCut, Nested)) {
      nodes += Nil
      cuts += nodes.size - 1
      nodes.size - 1
    } else readGoal(raw, target)
  }

  private def readGoal(raw: List[Value], target: Shape): Int = {
    val reads = prepared.getOrElseUpdate(raw, prepare(raw))
    val normalized = rewriting(reads.evidence)(target)
    // A Unit goal has its one construction whatever the context holds.
    if (normalized != Product(Nil))
      reads.refused(normalized).foreach(reason => throw new Inhabitation.Unsupported(reason))
    memo.getOrElse((reads.env, normalized), record(Recorded(reads, normalized, nodes.size)))
  }

  // An environment as goals read it, the same for every target: its values flattened, with the
  // views and instances its proofs and polymorphic paths give. Read once per environment.
  private def prepare(raw: List[Value]): Reads = {
    val flat = flatten(raw)
    val evidence = EvidenceAnalysis
      .context(live(flat).map(_.shape), valued)
      .fold(reason => throw new Inhabitation.Unsupported(reason), identity)
    val rewrite = (shape: Shape) => settled(evidence.supplied(shape))
    // An available proof stays in the environment, so a value a later split or binder brings is
    // read under it too.
    val viewed = (value: Value) => withViews(value, evidence, rewrite)
    val impossible =
      Option.when(evidence.fixed.contradictory)(Value(List("contradiction"), Sum(Nil)))
    val read = uncounted(flat, evidence).flatMap(viewed) ++ impossible
    new Reads(instantiated(MappingMembers.read(read.distinct), viewed), evidence)
  }

  // An environment without the callables whose calls say all of them. A proof met after a callable
  // was called may fix what it takes or gives, or leave it closed: read again, by its values or at
  // the cases of an argument, it would be counted beside the calls already split. One that takes
  // nothing is its one call; any other is refused.
  private def uncounted(env: List[Value], evidence: EvidenceAnalysis.Context): List[Value] = {
    val called =
      spentIn(env).collect {
        case NeutralSaturation.Neutral.Call(callee, _)   => callee.value
        case NeutralSaturation.Neutral.Family(callee, _) => callee.value
      }
    env.filterNot {
      case Value(path, shape: (Function | Poly), reading) if reading != Reading.Spent =>
        val again = called.contains(path) &&
          (evidence.fixed.mentions(shape) || ClosedSpaces.closed(rewriting(evidence)(shape)))
        if (again && !NeutralSaturation.isOneCall(shape))
          throw new Inhabitation.Unsupported(ProvedAfterCall)
        again
      case _ => false
    }
  }

  // The structural types a lower bound lets a type be built as: one more way per bound.
  private def lowers(evidence: EvidenceAnalysis.Context)(target: Shape): List[Shape] =
    evidence.lowers(target).map(rewriting(evidence))

  private def rewriting(evidence: EvidenceAnalysis.Context)(shape: Shape): Shape =
    settled(evidence.rewrite(shape))

  private def settled(shape: Either[String, Shape]): Shape =
    shape.fold(reason => throw new Inhabitation.Unsupported(reason), identity)

  // A view is the same value read as a supertype, once: a structural one is flattened or split
  // like a value, and must not come back after it was eliminated. The fields a view is flattened
  // into are values of their own, read through their own bounds in the same pass (`A <: P[B]`,
  // `B <: C`: `a.x` is a C), so what the goal can read does not depend on whether a later goal is
  // recorded. The proofs rule out a bound whose structure holds its own type, so this ends.
  private def withViews(
      value: Value,
      evidence: EvidenceAnalysis.Context,
      rewrite: Shape => Shape
  ): List[Value] =
    value match {
      case Value(_, _: Evidence, _) | Value(_, _, Reading.Spent) => List(value)
      case Value(path, shape, Reading.Unread)                    =>
        val own = rewrite(shape)
        val (upcasts, bounds) =
          evidence.views(own).filterNot(_ == own).partition(EvidenceAnalysis.endpoint)
        val supertypes = bounds.map(_ -> Reading.View) ++
          (upcasts ++ raised(own, evidence)).map(_ -> Reading.Raised)
        Value(path, own, Reading.Read) :: supertypes.zipWithIndex.flatMap {
          case ((above, reading), i) =>
            flatten(List(Value(path :+ s"view:$i", rewrite(above), reading)))
              .flatMap(withViews(_, evidence, rewrite))
        }
      case read => List(read.copy(shape = rewrite(read.shape)))
    }

  // A callable's views: each path whose result the proofs put below another type, giving that
  // type. A function the program builds is taken apart to its parameters and result, so an upcast
  // is needed nowhere but at an atomic type.
  private def raised(shape: Shape, evidence: EvidenceAnalysis.Context): List[Shape] = {
    def paths(callable: Shape): List[Shape] = producerPaths(callable).flatMap { producer =>
      evidence
        .views(producer.output)
        .filter(above => above != producer.output && EvidenceAnalysis.endpoint(above))
        .map(Function(producer.parameters, _))
    }
    shape match {
      case callable: Function  => paths(callable)
      case Poly(binders, body) => paths(body).map(Poly(binders, _))
      case _                   => Nil
    }
  }

  // PB5: each polymorphic path the context's applied values fix joins it as one monomorphic
  // callable per instantiation, named by its member, path and instance. An instance's result may be
  // a new applied value (`get[A](fa: F[A]): A` at `A := F[B]`), always a part of one already
  // supplied, so the closure ends; each path read and each instance is a step of the caller's
  // budget. A path an instance of another opens afterwards is refused, not kept with the instances
  // it gave before.
  @scala.annotation.tailrec
  private def instantiated(env: List[Value], viewed: Value => List[Value]): List[Value] = {
    val context = supply(live(env).map(_.shape))
    val instances = polymorphicPaths(env).flatMap { (path, index, poly, producer) =>
      inspect("solver path")
      supplied(poly, producer, context).getOrElse(Nil).flatMap { shape =>
        inspect("solver instance")
        val number = instanceNumbers.getOrElseUpdate(shape, instanceNumbers.size)
        // An instance may hold another polymorphic member, read as `flatten` reads one.
        flatten(List(Value(path :+ s"instance:$index:$number", shape))).flatMap(viewed)
      }
    }
    val grown = MappingMembers.read((env ++ instances).distinct).distinct
    if (grown.size > env.size) instantiated(grown, viewed)
    else {
      refuseReopened(env, context)
      env
    }
  }

  // Refuses each path an instance of another opens afterwards (PB5).
  private def refuseReopened(env: List[Value], context: PolymorphicMembers.Supply): Unit = {
    lazy val origins = env.flatMap(_.path.inits.collect {
      case init :+ s"instance:$index:$_" =>
        (init, index.toInt)
    })
    polymorphicPaths(env).iterator
      .filter((path, index, _, _) => origins.contains((path, index)))
      .flatMap((_, _, poly, producer) =>
        PolymorphicMembers.supplied(poly.binders, producer, context)
      )
      .foreach(_.left.foreach(why => throw new Inhabitation.Unsupported(why)))
  }

  // Each polymorphic path of a context: the path of its member's value, its index there, the
  // member and the path.
  private def polymorphicPaths(env: List[Value]): List[(List[String], Int, Poly, Producer)] =
    live(env).flatMap {
      case Value(path, poly: Poly, _) =>
        producerPaths(poly.body).zipWithIndex
          .map((producer, index) => (path, index, poly, producer))
      case _ => Nil
    }

  private def record(recorded: Recorded): Int = {
    inspect("solver state")
    val cut = tick()
    val id = recorded.id
    nodes += Nil
    memo((recorded.env, recorded.target)) = id
    if (cut) cuts += id
    else {
      // The absurdity goal first, while the budget lasts: a cut below it is refused (above).
      val impossible = absurdRule(recorded.env, recorded.target, id)
      nodes(id) = rules(recorded) ++ impossible
    }
    id
  }

  // A cut goal an absurdity proof reaches may hide that proof, and a context proved absurd counts
  // one implementation where its unproved reading counts more: the cut is then no lower bound. A
  // context with a model has no such proof, so only the absurdity goals of the others are read.
  private def hidesAbsurdity: Boolean = cuts.nonEmpty && {
    val absurd = absurdContexts.collect {
      case (id, env) if !modelled(env.map(_.shape)) =>
        id
    }
    Graphs.reachable((id: Int) => nodes(id).flatMap(_.read).toSet, absurd.toSet).exists(cuts)
  }

  // Whether a two-valued model of a context is found: it is then not absurd.
  private def modelled(shapes: List[Shape]): Boolean =
    models.getOrElseUpdate(shapes, ContextModels.satisfiable(shapes))

  private def absurdRule(env: List[Value], shape: Shape, id: Int): List[Rule] =
    shape match {
      case Product(Nil) => Nil // Unit already has its unique construction.
      case Sum(Nil)     =>
        absurd(id) = id
        absurdContexts(id) = live(env)
        Nil
      case _ =>
        val impossible = goal(env, Sum(Nil))
        absurd(id) = impossible
        absurdContexts(impossible) = live(env)
        List(Rule(List(impossible)))
    }

  // Context sums split first; then the new neutrals of eliminable callables join the context to be
  // split in turn (capabilities C10). The closed values, those the calls gave included, are split
  // together once no call is left: `(2^2)^ω` is ω where `2^(2ω)` is ωⁿ.
  private def rules(recorded: Recorded): List[Rule] =
    split(recorded.env, recorded.target).map(List(_)).getOrElse(saturated(recorded))

  private def saturated(recorded: Recorded): List[Rule] = {
    import recorded.{env, target}
    val plan = saturation(recorded)
    val (families, calls) = plan.neutrals.partition(isOpenFamily)
    if (calls.nonEmpty)
      List(
        Rule(
          List(
            goal(
              env ++ calls.flatMap { (neutral, output) =>
                List(Value(neutralPath(neutral), output), spent(neutral, output))
              },
              target
            )
          )
        )
      )
    else
      closedSplit(env, target).fold(uncalled(recorded, families, plan.refused))(List(_))
  }

  // The rules of a goal with no call left to split, but the infinitely many of `families`.
  private def uncalled(
      recorded: Recorded,
      families: List[(NeutralSaturation.Neutral, Shape)],
      refused: Refusals
  ): List[Rule] = {
    import recorded.{env, target}
    // Estimate: the calls left out may be what makes the context absurd, as a cut goal's are.
    val left = families.nonEmpty && spare(FamilyCut)
    if (left) cuts += recorded.id
    Option
      .unless(left || families.isEmpty)(divided(env, families, target))
      .orElse(measured(env, target))
      .map(List(_))
      .getOrElse(ordinaryRules(recorded, refused))
  }

  private def isOpenFamily(neutral: NeutralSaturation.Neutral, output: Shape): Boolean =
    neutral.isInstanceOf[NeutralSaturation.Neutral.Family] && !ClosedSpaces.closed(output)

  // Callables called infinitely often, split by the cases their calls take.
  private def divided(
      env: List[Value],
      families: List[(NeutralSaturation.Neutral, Shape)],
      target: Shape
  ): Rule = {
    def under(choice: Family.Choice) = env ++ choice.flatMap { (index, parts) =>
      val (neutral, output) = families(index)
      spent(neutral, output) ::
        parts.map(part => Value(neutralPath(neutral) :+ s"case:$part", part))
    }
    val (least, others, ways) = Family.split(families.map((_, output) => Family.of(output)))(
      choice => modelled(live(flatten(under(choice))).map(_.shape))
    )
    Rule(
      (least ++ others).map(choice => goal(under(choice), target)),
      exponent = ways,
      once = least.size
    )
  }

  // The neutrals an environment is cased on already.
  private def spentIn(env: List[Value]): List[NeutralSaturation.Neutral] =
    env.collect { case Value(path, _, Reading.Spent) => cased.get(path) }.flatten

  // The mark of a neutral that is cased on.
  private def spent(neutral: NeutralSaturation.Neutral, output: Shape): Value = {
    val _ = tick()
    val path = "spent" :: neutralPath(neutral).tail
    cased(path) = neutral
    Value(path, output, Reading.Spent)
  }

  // The name a reason gives a callable: the source name of the binding it was read from — an
  // elimination's suffix kept (`xs#1`, an element of `xs`) — and the fields of it that lead to the
  // callable (`inner#0`: the first field of the record `inner`).
  private def name(path: List[String]): String = path match {
    case "input" :: id :: rest =>
      (source(id) :: rest.collect { case s"field:$index" => index }).mkString("#")
    case "bound" :: _ => "a function the goal binds"
    case _            => "a value a case binds"
  }

  private def source(id: String): String =
    labels.get(id).getOrElse {
      labels.keys
        .filter(id.startsWith)
        .maxByOption(_.length)
        .fold(id)(prefix => labels(prefix) + id.drop(prefix.length))
    }

  private def neutralPath(neutral: NeutralSaturation.Neutral): List[String] =
    List("neutral", neutrals.getOrElseUpdate(neutral, neutrals.size).toString)

  // A goal with one construction whatever the context holds needs no case analysis. An existential
  // goal needs none either: it is refused (`resultBoundary`), or each package choice is a goal of
  // its own, which saturates. A function is taken apart first: its body saturates, unless the calls
  // are to be split with an infinite closed value.
  private def saturation(recorded: Recorded): NeutralSaturation.Plan =
    recorded.target match {
      case Product(Nil) | _: Singleton => NeutralSaturation.Plan.empty
      case _: Existential | _: Function
          if !live(recorded.env).exists(value => space(value.shape).exists(_.hasInfinite)) =>
        NeutralSaturation.Plan.empty
      case _ =>
        val env = live(recorded.env).filter(value => space(value.shape).isEmpty)
        val polymorphic = env.collect { case Value(_, poly: Poly, _) => poly }
        val shapes = env.map(_.shape)
        val planner = new NeutralSaturation.Planner(
          lowers(recorded.evidence),
          recorded.evidence.views,
          recorded.evidence.unprovable,
          shape => polymorphic.exists(poly => builds(poly, shape, shapes))
        )
        planner.plan(
          env.collect {
            case Value(path, shape, _) if !higherOrderValue(shape) => path -> shape
          },
          env.flatMap { value =>
            callees(value).map { (callee, producer) =>
              NeutralSaturation.Path(callee, name(value.path), producer.parameters, producer.output)
            }
          },
          spentIn(recorded.env).toSet
        )
    }

  // Whether some instantiation of a polymorphic input builds `shape`: its paths that mention no
  // binder are ordinary producers, which the planner reads as such.
  private def builds(poly: Poly, shape: Shape, env: List[Shape]): Boolean =
    producerPaths(poly.body)
      .exists(producer =>
        supplied(poly, producer, supply(env)).isEmpty && (PolymorphicMembers
          .offer(poly.binders, producer, shape, supply(env)) match {
          case PolymorphicMembers.Offer.Irrelevant | PolymorphicMembers.Offer.Monomorphic => false
          case _                                                                          => true
        })
      )

  private def ordinaryRules(recorded: Recorded, refused: Refusals): List[Rule] = {
    import recorded.{env, id, target}
    target match {
      case opened: Existential =>
        Estimates
          .fallback(Packages.Reason)(
            Packages.choices(recorded.reads.shapes, opened)(
              rewriting(recorded.evidence)
            )
          )
          .fold(List(Rule(Nil, Some(ExistentialInputs.resultBoundary))))(
            _.map(chosen => Rule(List(goal(env, chosen))))
          )
      case Singleton(_, _) => List(Rule(Nil))
      case Product(fields) =>
        List(Rule(fields.map(goal(env, _))))
      // One the environment proves is `Unit` by now.
      case _: Evidence =>
        Option
          .unless(recorded.evidence.unprovable(target))(
            Rule(Nil, Some(EvidenceAnalysis.Unproved))
          )
          .toList
      case Function(parameters, result) =>
        List(Rule(List(goal(env ++ binders(parameters, id), result))))
      // A polymorphic goal is built for binders no one chooses: fresh rigid atoms (skolems).
      case Poly(bound, body) =>
        List(Rule(List(goal(env, opened(body, bound.map(_.id), List("skolem", id.toString))))))
      case _ =>
        // The values of the types next below are the target's, each type a goal of its own; a value
        // is read as the target itself only where those overlap.
        val built = lowers(recorded.evidence)
        val covered = recorded.evidence.covered(target)
        val bounds = covered.foldLeft(built(target))((all, low) => all.diff(built(low)))
        val values =
          if (covered.isEmpty) live(env) else live(env).filterNot(_.reading == Reading.Raised)
        constructors(env, target) ++
          (bounds ++ covered).map(below => Rule(List(goal(env, below)))) ++
          applied(recorded, refused, values)
    }
  }

  // What the values give. A value maps one like it to itself: where no mapping can be applied, that
  // one still is the goal.
  private def applied(recorded: Recorded, refused: Refusals, values: List[Value]): List[Rule] = {
    val (maps, others) = MappingMembers.split(values)
    def rules(from: List[Value]) = from.flatMap(producers(recorded, refused, _))
    val mapped = rules(maps)
    val stuck = mapped.nonEmpty && mapped.forall(_.reason.nonEmpty)
    val whole = if (stuck) MappingMembers.source(recorded.target).toList else Nil
    whole.map(source => Rule(List(goal(recorded.env, source)))) ++ mapped ++ rules(others)
  }

  // An empty context alternative has a unique absurd eliminator, and the branch's own value
  // joins the environment. A closed sum brings nothing: it is split with the other closed values.
  private def split(env: List[Value], target: Shape): Option[Rule] =
    opened(env, target, "case") {
      case sum @ Sum(alternatives) if space(sum).isEmpty => alternatives
    }.map(cases => Rule(cases, once = cases.size))

  // A sequence is split by its length once no sum is left to split: what an element brings is cased
  // on at each length, and what is there without it is not.
  private def measured(env: List[Value], target: Shape): Option[Rule] =
    opened(env, target, "length") { case sequence: Repeated => lengths(sequence) }.map { children =>
      sequences = true
      if (children.sizeIs > 1) Rule(children, exponent = Card.Omega, once = children.size - 1)
      else Rule(children)
    }

  // The first value `cases` reads, split: the target with each of its shapes in its place.
  private def opened(env: List[Value], target: Shape, name: String)(
      cases: PartialFunction[Shape, List[Shape]]
  ): Option[List[Int]] =
    env.zipWithIndex.collectFirst {
      case (value, at) if value.reading != Reading.Spent && cases.isDefinedAt(value.shape) =>
        cases(value.shape).zipWithIndex.map((shape, branch) =>
          goal(env.patch(at, List(Value(value.path :+ s"$name:$branch", shape)), 1), target)
        )
    }

  // The environments a sequence is split to. Estimate: with half the state budget spent, the empty
  // one alone, a lower bound (`EmptyCut`).
  private def lengths(sequence: Repeated): List[Shape] =
    if (spare(EmptyCut)) List(sequence.end)
    else Sequences.lengths(sequence, reach.getOrElse(1))

  // Closed values are split uniformly: every branch is the same goal without them, once per
  // combination of their values, so the one memoised branch is raised to their joint space. An
  // empty closed value (a function into Nothing from an inhabited domain) makes the context absurd.
  private def closedSplit(env: List[Value], target: Shape): Option[Rule] = {
    val (closed, open) =
      env.partition(value => value.reading != Reading.Spent && space(value.shape).nonEmpty)
    Option.when(closed.nonEmpty) {
      val exponent = closed.flatMap(value => space(value.shape)).foldLeft(Card.one)(_ * _)
      if (exponent.isZero) Rule(Nil) else Rule(List(goal(open, target)), exponent = exponent)
    }
  }

  private def space(shape: Shape): Option[Card] =
    spaces.getOrElseUpdate(
      shape,
      Option.when(ClosedSpaces.closed(shape))(ClosedSpaces.space(shape))
    )

  private def binders(parameters: List[Shape], id: Int): List[Value] =
    parameters.zipWithIndex.map((shape, i) => Value(List("bound", s"$id", s"$i"), shape))

  private def constructors(env: List[Value], target: Shape): List[Rule] = target match {
    case Sum(alternatives) => alternatives.map(shape => Rule(List(goal(env, shape))))
    // Every literal, and nothing the environment adds: its transparent values were split away
    // and a producer of a ground result is eliminated (or carries a reason).
    case Ground(_, size) => List(Rule(Nil, weight = size))
    // The end, Nil, is the base case. Cons is productive only when an element can be constructed;
    // the ordinary productive-cycle proof then establishes infinitely many distinct lengths.
    case Repeated(element, end) =>
      List(Rule(List(goal(env, end))), Rule(List(goal(env, element), goal(env, target))))
    // One optional value for each key: the empty map where there is none.
    case Entries(key, value, _) =>
      List(Rule(List(goal(env, Shape.optional(value))), over = Some(goal(env, key))))
    case _ => Nil
  }

  private def producers(recorded: Recorded, refused: Refusals, value: Value): List[Rule] =
    value.shape match {
      case atom: Atom if atom == recorded.target          => List(Rule(Nil))
      case applied: Applied if applied == recorded.target => List(Rule(Nil))
      case _: Function                                    =>
        callees(value).flatMap { (callee, producer) =>
          application(recorded, producer, refused.get(callee))
        }
      case poly: Poly => polymorphic(recorded, value.path, poly, refused)
      case _          => Nil
    }

  // A polymorphic input's paths: one its binders do not reach is an ordinary producer (PB0),
  // planned and applied like any callable's; the others are instantiated at what the goal fixes
  // (PB2), irrelevant here (PB3) or refused (PB4).
  private def polymorphic(
      recorded: Recorded,
      path: List[String],
      poly: Poly,
      refused: Refusals
  ): List[Rule] = {
    import recorded.target
    val context = supply(recorded.reads.shapes)
    producerPaths(poly.body).zipWithIndex.flatMap { (producer, index) =>
      val fixing = PolymorphicMembers.supplied(poly.binders, producer, context)
      PolymorphicMembers.offer(poly.binders, producer, target, context) match {
        case _ if fixing.exists(_.isRight)        => Nil
        case PolymorphicMembers.Offer.Irrelevant  => Nil
        case PolymorphicMembers.Offer.Monomorphic =>
          application(recorded, producer, refused.get(NeutralSaturation.Callee(path, index)))
        case PolymorphicMembers.Offer.Refused(reason) =>
          List(Rule(Nil, Some(fixing.flatMap(_.left.toOption).getOrElse(reason))))
        case PolymorphicMembers.Offer.Instantiated(instance, quotient) =>
          application(recorded, instance, None).map(_.copy(quotient = quotient))
      }
    }
  }

  // Functional arguments are synthesized only when the complete environment proves that no
  // higher-order result can feed argument synthesis. Otherwise retain the diagnostic rule. An
  // eliminable result is a neutral the context splits (C10), unless `refusal` says why not.
  private def application(
      recorded: Recorded,
      value: Producer,
      refusal: Option[String]
  ): List[Rule] = {
    import recorded.{env, target}
    // Empty-result callables are negations, not opaque tagged choices. A proved call to one
    // is handled by absurd elimination above; only nonempty sum results need case analysis.
    val eliminable = NeutralSaturation.eliminable(value.output)
    val opaque = value.output match {
      case _ if eliminable   => refusal
      case Existential(_, _) => Some(ExistentialInputs.callableBoundary)
      case _                 => None
    }
    // A call with no reason is a rule only where it is the goal: an eliminable result is saturated
    // (every case of it is in the context already). Case analysis of a ground result has every
    // literal's branch in the same environment, and proves no context absurd: no rule toward the
    // empty goal.
    val idle = opaque.isEmpty && (eliminable || value.output != target)
    val noAbsurdRule = target == Sum(Nil) &&
      value.output.isInstanceOf[Ground]
    if (idle || noAbsurdRule) Nil
    else {
      val certified = recorded.reads.certified
      val dependencies =
        value.parameters.filter(p => certified || !higherOrder(p)).map(goal(env, _))
      val higher = Option.when(!certified && value.parameters.exists(higherOrder))(
        "Higher-order application is unsupported"
      )
      List(Rule(dependencies, opaque.orElse(higher)))
    }
  }

  // The instances PB5 reads a polymorphic path at; `None` where its binders are not so fixed, or
  // the set is open (the path keeps its reason).
  private def supplied(
      poly: Poly,
      producer: Producer,
      context: PolymorphicMembers.Supply
  ): Option[List[Shape]] =
    PolymorphicMembers.supplied(poly.binders, producer, context).flatMap(_.toOption)

  private def supply(env: List[Shape]): PolymorphicMembers.Supply =
    supplies.getOrElseUpdate(
      env,
      PolymorphicMembers.Supply(env, valued)
    )

  private def valued(key: Shape): Option[Shape] = keyed.getOrElseUpdate(key, values(key))

  // Whether this state is past the budget. Estimate: past it, a new goal is built by none of its
  // constructions, a lower bound (`StateCut`); exactly, the search is refused.
  private def tick(): Boolean = {
    work += 1
    work > maxStates && estimated(StateCut, spentStates)
  }

  // Whether half the state budget is spent, and the rest is kept for a lower bound (`reason`).
  private def spare(reason: String): Boolean =
    work * 2 > maxStates && !Estimates.refuses(reason)

  private def spentStates = s"Inhabitation state budget exceeded ($maxStates)"

  // Whether a cut is estimated as `reason` says; refused as `refusal` where it is not.
  private def estimated(reason: String, refusal: String): Boolean =
    !Estimates.refuses(reason) || (throw new Inhabitation.Unsupported(refusal))

  private def flatten(values: List[Value]): List[Value] =
    values.flatMap {
      case spent @ Value(_, _, Reading.Spent)       => List(spent)
      case Value(path, Existential(bound, body), _) =>
        // Binder positions, not display names, keep identity stable under alpha-renaming.
        flatten(List(Value(path :+ "existential", opened(body, bound, path))))
      case Value(_, Singleton(id, Some(underlying)), _) =>
        flatten(List(Value(List("input", id), underlying)))
      case Value(_, Singleton(_, None), _) => Nil
      case Value(path, map: Entries, _)    => flatten(List(Value(path, Shape.held(map))))
      // A value of an intersection is a value of each part too: its views.
      case value @ Value(path, Applied(Shape.Meet, parts), reading) =>
        value :: flatten(
          parts.zipWithIndex.map((part, index) => Value(path :+ s"meet:$index", part, reading))
        )
      case Value(path, Product(fields), _) =>
        flatten(fields.zipWithIndex.map {
          case (shape, index) =>
            Value(path :+ s"field:$index", shape)
        })
      case value @ Value(path, _: (Function | Poly), _) =>
        hoisted(value.shape) match {
          case value.shape => List(value)
          case read        => flatten(List(Value(path, read)))
        }
      case value => List(value)
    }.distinct

  // A polymorphic member held in what a callable returns (a record's `def` whose value is a record
  // with a polymorphic `apply`, at any depth) is read as a polymorphic member of its own, taking the
  // callable's parameters first: a function into a product is a product of functions, and a
  // binder commutes with an arrow, a product or another binder that does not mention it. A binder
  // is one per declaration (`Binder.id`), so the same member met at two instantiations, one inside
  // the other, would be captured: such a member is not moved (its record is still split, which
  // changes no count). Only values that hold a polymorphic member are rewritten.
  private def hoisted(shape: Shape): Shape = shape match {
    case Function(parameters, result) =>
      under(
        Function(parameters, _),
        b => parameters.exists(Shape.mentions(_, Set(b.id))),
        hoisted(result)
      )
    case Poly(binders, body) => under(Poly(binders, _), binders.contains, hoisted(body))
    case Product(fields)     => Product(fields.map(hoisted))
    case other               => other
  }

  // `wrap` around each polymorphic member of `shape` whose binders `wrap` does not `meet`, or around
  // `shape` itself.
  private def under(wrap: Shape => Shape, meets: Binder => Boolean, shape: Shape): Shape =
    shape match {
      case Poly(binders, body) if !binders.exists(meets) =>
        wrap(body) match {
          case Poly(outer, read) => Poly(outer ++ binders, read)
          case read              => Poly(binders, read)
        }
      case Product(fields) if fields.exists(holdsPoly) => Product(fields.map(under(wrap, meets, _)))
      case other                                       => wrap(other)
    }

  private def holdsPoly(shape: Shape): Boolean = shape match {
    case _: Poly         => true
    case Product(fields) => fields.exists(holdsPoly)
    case _               => false
  }

  // `body` with each of `names` a rigid atom of its own, the same whenever `place` is opened.
  private def opened(body: Shape, names: List[String], place: List[String]): Shape = {
    val fresh = names.zipWithIndex.map { (name, index) =>
      name -> witnesses.getOrElseUpdate((place, index), freshWitness())
    }.toMap
    ExistentialInputs.mapAtoms(body)(atom => fresh.getOrElse(atom.id, atom))
  }

  private def freshWitness(): Atom = {
    val (name, next) = Shape.freshName("existential:", witnessNumber + 1)(reservedAtoms)
    witnessNumber = next - 1
    reservedAtoms += name
    Atom(name)
  }

}

private[inhabitation] object GoalSolver {

  val StateCut =
    "a lower bound, the constructions through goals past the state budget left out"

  val EmptyCut =
    "a lower bound, the terms that read a sequence past half the state budget left out"

  val FamilyCut =
    "a lower bound, the terms that call a value infinitely often past half the state budget left out"

  val ProvedAfterCall =
    "unsupported evidence constraint: a proof a call gives, beside a callable already called"

  val HiddenCut =
    "a lower bound, at most one implementation where a cut goal may hide an absurd context"

  val Nested = "goals nesting a type deeper than every type supplied"

  val DepthCut = s"a lower bound, the constructions through $Nested left out"

  // How a value stands to the subtype proofs: not yet read through them, read (its supertypes are
  // values beside it), or one of those supertypes — the same value seen as its bound (`View`) or as
  // an atomic type, itself or in a callable's result (`Raised`), never read further. A mark of its own, not a step of the path: a path is provenance, and its first steps
  // are binding ids, which any spelling may start. `Spent` marks a neutral eliminated on this path
  // (capabilities C10): no value, only the reason the neutral is not cased on again.
  enum Reading {
    case Unread, Read, View, Raised, Spent
  }

  final case class Value(path: List[String], shape: Shape, reading: Reading = Reading.Unread) {
    // Environments are looked up again and again: each value keeps its hash.
    override lazy val hashCode: Int = scala.util.hashing.MurmurHash3.caseClassHash(this)
  }

  // An environment as goals read it, with its proofs, and what every goal over it asks, read once.
  final class Reads(val env: List[Value], val evidence: EvidenceAnalysis.Context) {
    val shapes: List[Shape] = live(env).map(_.shape)

    // The values the certificates read: a proof is no datum, only the unit it was discharged to.
    lazy val data: List[Shape] = shapes.map {
      case _: Evidence => Product(Nil)
      case shape       => shape
    }

    lazy val certified: Boolean = TerminalHigherOrder.certified(data)

    private lazy val (views, own) =
      live(env).partition(v => v.reading == Reading.View || v.reading == Reading.Raised)

    private val judged = mutable.Map.empty[Shape, Option[String]]

    // Why a goal is not read beside the proofs. The interactions are judged on what the goal
    // reads, views and their fields included.
    def refused(target: Shape): Option[String] = judged.getOrElseUpdate(
      target,
      evidence.validate(own.map(_.shape), views.map(_.shape), target).left.toOption
    )

  }

  // A goal being recorded: what it reads, what it builds and its node.
  final case class Recorded(reads: Reads, target: Shape, id: Int) {
    export reads.{env, evidence}
  }

  final case class Producer(parameters: List[Shape], output: Shape)

  // Why each eliminable producer path a goal does not saturate keeps a reason.
  type Refusals = Map[NeutralSaturation.Callee, String]

  /** Each producer a value is eliminated to, by its curried parameters and its products' fields.
    * The parameters themselves, which may be large, are not read.
    */
  def producerPaths(shape: Shape, above: List[Shape] = Nil): List[Producer] = shape match {
    case Function(parameters, result) => producerPaths(result, above ++ parameters)
    case Product(fields)              => fields.flatMap(producerPaths(_, above))
    case output                       => List(Producer(above, output))
  }

  // What every rule reads: a marker of an eliminated neutral is no value.
  def live(env: List[Value]): List[Value] = env.filterNot(_.reading == Reading.Spent)

  // A value's producer paths, each with who it is: the one key saturation and application share. A
  // polymorphic member's paths that mention none of its binders are ordinary producers (PB0).
  def callees(value: Value): List[(NeutralSaturation.Callee, Producer)] = value.shape match {
    case function: Function  => indexed(value.path, producerPaths(function))
    case Poly(binders, body) =>
      indexed(value.path, producerPaths(body)).filter((_, producer) =>
        PolymorphicMembers.monomorphic(binders, producer)
      )
    case _ => Nil
  }

  private def indexed(path: List[String], producers: List[Producer]) =
    producers.zipWithIndex.map((producer, index) =>
      NeutralSaturation.Callee(path, index) -> producer
    )

  // A value saturation enumerates as a variable: neither a callable nor a polymorphic member.
  private def higherOrderValue(shape: Shape): Boolean =
    cond(shape) { case _: Function | _: Poly => true }

  def higherOrder(shape: Shape): Boolean =
    Shape.exists(shape) {
      case _: Function | _: Existential | _: Poly => true
    }

}
