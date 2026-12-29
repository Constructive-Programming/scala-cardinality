package cardinality.analysis.inhabitation

import scala.PartialFunction.cond
import scala.annotation.tailrec

import cardinality.analysis.*
import cardinality.analysis.resolution.TopTypes
import cardinality.types.{Graphs, Traversals}
import dev.constructive.eo.optics.Plated

import GoalSolver.producerPaths
import Inhabitation.Shape
import Inhabitation.Shape.*

/** Proofs are constraints and identity-preserving transports, not opaque functions or fresh data.
  *
  * Endpoints are free atoms or rigid applications: structural shapes erase nominal identity, so
  * equality of their representations is not enough to prove Scala type equality. Available equality
  * proofs identify endpoints locally (a cycle of subtype proofs is one); subtype proofs instead add
  * directed, provenance-preserving views. Proofs appearing under a callable or a sum do not become
  * assumptions.
  *
  * A binder's bound to a closed structural type is the one proof with a structural side: an upper
  * bound views each of the binder's values as the bound, for elimination only, and a lower bound
  * lets the binder's goal be built as the bound.
  *
  * A side that is a declared type is its key. A proof supplied beside one is a bound: the atom
  * beside the key is bounded by the values the key names.
  *
  * A proof a shape asks for is judged where it is needed: `Unit` where the environment proves it,
  * else itself, since a function the goal builds may be handed it further in. As a goal it has no
  * value where nothing available may give one (`Context.unprovable`).
  */
private[cardinality] object EvidenceAnalysis {

  def resolve(name: String, left: Shape, right: Shape): Either[String, Shape] =
    // `A <:< Any` (`AnyRef`, `Object`, `Matchable`) imposes nothing on `A`: the proof carries
    // nothing, `Unit`'s one value (v1.md §2).
    if (name.endsWith("<:<") && right == TopTypes.terminal) Right(Product(Nil))
    else if (endpoint(left) && endpoint(right)) Right(Evidence(left, right, name.endsWith("=:=")))
    else
      Left(
        s"unsupported evidence relationship: $name requires free-atom or rigid-application endpoints"
      )

  /** A structural bound whose values the solver can eliminate and build: no path, proof or
    * constructor inside it, and no sequence or package but one a member takes or gives.
    */
  def closed(shape: Shape): Boolean =
    !holding(shape) && !Shape.exists(shape) {
      case _: Singleton | _: Evidence | _: Constructor => true
    }

  // Whether a shape's own data holds a sequence or a package.
  private def holding(shape: Shape): Boolean = shape match {
    case _: Repeated | _: Entries | _: Existential => true
    case _: Function | _: Applied                  => false
    case other                                     => Shape.children(other).exists(holding)
  }

  /** A shape a proof may relate by identity: a free atom or a rigid application. */
  def endpoint(shape: Shape): Boolean = cond(shape) { case _: Atom | _: Applied => true }

  /** The proofs a goal's environment makes available: how they rewrite a goal and a value supplied
    * (refused where it may give a proof not available yet), whether a proof has none, the types a
    * value may be read as, the types whose values are among a goal's (`SubtypeClosure.covered`),
    * the structural types a goal may be built as, and whether a goal's values — its own values and
    * the views read beside them — interact with the proofs in a way the solver counts.
    */
  final case class Context(
      rewrite: Shape => Either[String, Shape],
      supplied: Shape => Either[String, Shape],
      unprovable: Shape => Boolean,
      views: Shape => List[Shape],
      covered: Shape => List[Shape],
      lowers: Shape => List[Shape],
      validate: (List[Shape], List[Shape], Shape) => Either[String, Unit],
      fixed: FixedTypes
  ) {

    /** A callable's views: each path whose result the proofs put below another type, giving that
      * type. A function the program builds is taken apart to its parameters and result, so an
      * upcast is needed nowhere but at an atomic type.
      */
    def raised(shape: Shape): List[Shape] = {
      def paths(callable: Shape): List[Shape] = producerPaths(callable).flatMap { producer =>
        views(producer.output)
          .filter(above => above != producer.output && endpoint(above))
          .map(Function(producer.parameters, _))
      }
      shape match {
        case callable: Function  => paths(callable)
        case Poly(binders, body) => paths(body).map(Poly(binders, _))
        case _                   => Nil
      }
    }

  }

  private def named(proof: Evidence): Boolean =
    Shape.declared(proof.left) || Shape.declared(proof.right)

  // Whether a proof is among what a shape gives where it is `supplied`, now or once a callable is
  // applied; or among what a body building it is given. The solver splits a supplied sum before
  // anything is built, and one a callable gives once the call exists (`isCased`), so a proof in a
  // case is judged when the case is read.
  private def gives(shape: Shape, supplied: Boolean, isCased: Boolean): Boolean = shape match {
    case _: Evidence                  => supplied
    case _: Sum if isCased            => false
    case Function(parameters, result) =>
      gives(result, supplied, isCased) || parameters.exists(gives(_, !supplied, isCased = false))
    case Poly(_, body) => gives(body, supplied, isCased = false)
    case other         => Shape.children(other).exists(gives(_, supplied, isCased))
  }

  private def keys(shape: Shape): List[Shape] =
    Plated.universe(shape).filter(declared)

  // Whether the values a key names hold a proof, at any depth; past `Hidden` keys, they may.
  @tailrec private def hidden(
      pending: List[Shape],
      met: Set[Shape],
      values: Shape => Option[Shape]
  ): Boolean = pending match {
    case Nil                       => false
    case key :: rest if met(key)   => hidden(rest, met, values)
    case _ if met.sizeIs >= Hidden => true
    case key :: rest               =>
      val held = values(key).filter(_ != key).toList
      held.exists(_.holdsEvidence) || hidden(held.flatMap(keys) ++ rest, met + key, values)
  }

  private val Hidden = 256

  /** Why a proof is not read. */
  val Unproved = "unsupported evidence constraint: no available proof for distinct binders"

  def context(shapes: List[Shape], values: Shape => Option[Shape]): Either[String, Context] =
    for {
      available <- AvailableProofs.extract(shapes)
      (pins, written) = available.partition(FixedTypes.pin(_).nonEmpty)
      proofs <- Traversals.sequence(written.distinct.map(AvailableProofs.bounding(_, values)))
      equality = new EqualityClosure(proofs)
      subtypes = new SubtypeClosure(proofs, equality, written.toSet)
      _ <- SupportedInteractions.consistent(subtypes)
      fixed = fixing(pins, equality, values)
      _ <- Either.cond(written.forall(p => related(p) || !fixed.mentions(p)), (), FixedTypes.Unread)
    } yield {
      // Without a proof nothing is rewritten, and only a proof a shape asks for is judged.
      def rewrite(shape: Shape) =
        if (available.isEmpty && !shape.holdsEvidence) Right(shape)
        else
          fixed
            .read(shape)
            .flatMap(equality.settle)
            .flatMap(discharged.get(_)(equality, subtypes))
      lazy val concealed = hidden(shapes.diff(pins).flatMap(keys), Set.empty, values)
      Context(
        rewrite,
        shape =>
          rewrite(shape).filterOrElse(
            read => !read.holdsEvidence || !gives(read, supplied = true, isCased = true),
            Unproved
          ),
        {
          case proof: Evidence => subtypes.unprovable(proof) && !concealed
          case _               => false
        },
        subtypes.views,
        subtypes.covered,
        subtypes.lowers,
        SupportedInteractions.validate(_, _, _, subtypes),
        fixed
      )
    }

  // The types proofs fix, each for every type parameter the others make one with the proof's.
  private def fixing(
      pins: List[Evidence],
      equality: EqualityClosure,
      values: Shape => Option[Shape]
  ): FixedTypes = {
    val keys = for {
      (atom, key) <- pins.flatMap(FixedTypes.pin)
      same <- equality.same(atom).flatMap(Shape.atomPrism.getOption)
    } yield same.id -> key
    new FixedTypes(keys.groupMap(_._1)(_._2).view.mapValues(_.toSet).toMap, values)
  }

  // Whether a proof says of two type parameters that they are one type.
  private def related(proof: Evidence): Boolean =
    cond(proof) { case Evidence(_: Atom, _: Atom, true) => true }

  private object AvailableProofs {

    private val endpointError =
      "unsupported evidence relationship: proofs require free-atom or rigid-application endpoints"

    // Only already available proofs participate: do not descend into sums or callables.
    def extract(shapes: List[Shape]): Either[String, List[Evidence]] = {
      val proofs = shapes.flatMap(Shape.evidencePrism.getOption)
      Traversals.sequence(proofs.map(validate)).map(_ => proofs)
    }

    def validate(proof: Evidence): Either[String, Unit] =
      if (atomic(proof) || bound(proof)) Right(()) else Left(endpointError)

    // A proof beside a declared type, as the bound it puts on the atom beside it: the values of the
    // type its key names. A type read as one opaque value is its own key.
    def bounding(proof: Evidence, values: Shape => Option[Shape]): Either[String, Evidence] = {
      def side(shape: Shape) = if (declared(shape)) values(shape) else Some(shape)
      if (!named(proof)) Right(proof)
      else
        side(proof.left)
          .zip(side(proof.right))
          .map((left, right) => new Evidence(left, right, proof.equality))
          .filter(read => read == proof || (!proof.equality && bound(read) && whole(read)))
          .toRight(endpointError)
    }

    // Whether the solver reads a bound's structural side.
    private def whole(proof: Evidence): Boolean =
      List(proof.left, proof.right).forall(side =>
        endpoint(side) || (closed(side) && !TopTypes.holds(side))
      )

    // A structural side is a binder's bound: a subtype proof whose other side is the binder's atom.
    private def bound(proof: Evidence): Boolean =
      cond(proof) { case Evidence(_: Atom, _, false) | Evidence(_, _: Atom, false) => true }

  }

  private def atomic(proof: Evidence): Boolean = endpoint(proof.left) && endpoint(proof.right)

  private def atomicSubtypes(proofs: List[Evidence]): List[Evidence] =
    proofs.filter(p => !p.equality && atomic(p))

  /** Reflexive transitive closure; equality supplies both directions, subtyping only one. */
  final private class Closure(edges: List[(Shape, Shape)]) {
    private val graph = Graphs.fromEdges(edges)

    def reachable(start: Shape): List[Shape] =
      Graphs.reachable(graph.withDefaultValue(Set.empty), Set(start)).toList.sortBy(_.toString)

  }

  // Two endpoints each below the other are one type: `A >: B <: B` makes A and B equal.
  final private class EqualityClosure(proofs: List[Evidence]) {

    private val below = new Closure(atomicSubtypes(proofs).map(p => p.left -> p.right))

    private val cycles = atomicSubtypes(proofs).collect {
      case p if below.reachable(p.right).contains(p.left) => p.left -> p.right
    }

    private val closure = new Closure(
      (proofs.filter(_.equality).map(p => p.left -> p.right) ++ cycles)
        .flatMap((l, r) => List(l -> r, r -> l))
    )

    private val representatives = proofs
      .filter(atomic)
      .flatMap(p => List(p.left, p.right))
      .distinct
      .map(endpoint => endpoint -> closure.reachable(endpoint).head)
      .toMap

    def canonical(shape: Shape): Shape = representatives.getOrElse(shape, shape)

    /** The types proved equal to a type, itself included. */
    def same(shape: Shape): List[Shape] = closure.reachable(shape)

    def proves(proof: Evidence): Boolean = canonical(proof.left) == canonical(proof.right)

    // A representative may be an application whose own arguments another proof rewrites: rewrite
    // until nothing changes. Each step replaces an occurrence by its class's representative, which
    // depends on the class alone, so a rewriting that ends unfolds every class at most once along a
    // chain; one still changing after a step per class has met a class again and never ends
    // (`A =:= F[A]`, an equation no finite type solves for every F) — refused.
    def settle(shape: Shape): Either[String, Shape] =
      settled(shape, representatives.values.toSet.size + 1)

    @tailrec private def settled(shape: Shape, fuel: Int): Either[String, Shape] = {
      val next = canonicalized.get(shape)(this)
      if (next == shape) Right(shape)
      else if (fuel == 0)
        Left("unsupported evidence relationship: an equality proof keeps unfolding")
      else settled(next, fuel - 1)
    }

  }

  final private class SubtypeClosure(
      proofs: List[Evidence],
      equality: EqualityClosure,
      written: Set[Evidence]
  ) {

    private val edges = atomicSubtypes(proofs).map { proof =>
      equality.canonical(proof.left) -> equality.canonical(proof.right)
    }

    private val closure = new Closure(edges)

    private val upper = bounds(proofs.collect {
      case Evidence(atom: Atom, bound, false) if !endpoint(bound) => atom -> bound
    })

    private val lower = bounds(proofs.collect {
      case Evidence(bound, atom: Atom, false) if !endpoint(bound) => atom -> bound
    })

    private def bounds(pairs: List[(Shape, Shape)]): Map[Shape, List[Shape]] =
      pairs.groupMap((atom, _) => equality.canonical(atom))(_._2)

    /** Whether a proof puts a rigid application below another type. */
    val applied: Boolean = edges.exists {
      case (from: Applied, to) => from != to
      case _                   => false
    }

    val structural: Boolean = upper.nonEmpty

    /** Some binder bounded below by a structural type and some bounded above by one have a common
      * supertype (either may be that supertype).
      */
    val meeting: Boolean =
      lower.keys.exists(low =>
        upper.keys.exists(high => reachable(low).exists(reachable(high).contains))
      )

    /** Every atom whose values an upper bound views as a structural type. */
    val viewed: Set[Shape] =
      endpoints.filter(atom => reachable(atom).exists(upper.contains)).toSet

    def reachable(start: Shape): List[Shape] =
      closure.reachable(equality.canonical(start))

    /** The atoms whose values may be read as `top`: itself and every atom the proofs put below it.
      */
    def below(top: Shape): Set[Shape] = {
      val canonical = equality.canonical(top)
      (canonical :: endpoints).filter(reachable(_).contains(canonical)).toSet
    }

    /** The types next below `target`, where no type is below two of them: `target`'s values are
      * theirs, each counted once, beside its own. None where one is (`A <: B <: D`, `A <: C <: D`).
      */
    def covered(target: Shape): List[Shape] = {
      val under = below(target) - equality.canonical(target)
      val next = under.filterNot(low => under.exists(mid => mid != low && below(mid)(low))).toList
      if (next.map(below(_).size).sum == under.size) next else Nil
    }

    /** Some atom two structural bounds, or two that reach it, say different things of. */
    val doubled: Boolean =
      (upper.values ++ lower.values).exists(_.sizeIs > 1) ||
        endpoints.exists(views(_).count(!endpoint(_)) > 1)

    private def endpoints: List[Shape] =
      upper.keys.toList ++ edges.flatMap((from, to) => List(from, to))

    /** Some atom's structural views hold a value of a type read through those views again (`A <:
      * P[A]`, or `A <:< B` beside `B <: P[A]`): reading the views would never end, and whether such
      * a type has any value at all is a fixpoint question the shapes do not answer. An
      * application's arguments are keys, not values, so `A <: P[F[A]]` holds no A.
      */
    val recursive: Boolean = {
      def holds(atom: Shape): Set[Shape] =
        views(atom)
          .filterNot(endpoint)
          .flatMap(valueAtoms)
          .map(equality.canonical)
          .toSet
          .intersect(viewed)
      Graphs.cyclic(viewed.map(atom => atom -> holds(atom)).toMap).nonEmpty
    }

    /** A value's types: its own, each supertype the atomic proofs reach, and each structural upper
      * bound of those.
      */
    def views(start: Shape): List[Shape] = {
      val above = reachable(start)
      above ++ above.flatMap(upper.getOrElse(_, Nil))
    }

    /** The structural types a goal may be built as: the lower bounds of every atom below it. */
    def lowers(target: Shape): List[Shape] =
      lower.toList.flatMap { (atom, bounds) =>
        if (reachable(atom).contains(equality.canonical(target))) bounds else Nil
      }

    def proves(proof: Evidence): Boolean =
      written(proof) || views(proof.left).contains(equality.canonical(proof.right)) ||
        lowers(proof.right).contains(proof.left)

    /** Whether no proof can be built of one no available proof gives. A proof is a chain of the
      * available ones, so there is none where the types above the left side, or those below the
      * right one, are all type parameters without a structural bound: every step from them is
      * known. An intersection a proof names is below its parts without one, so the types below a
      * type are then not all known. An equality is a proof each way.
      */
    def unprovable(proof: Evidence): Boolean =
      apart(proof.left, proof.right) || (proof.equality && apart(proof.right, proof.left))

    private def apart(low: Shape, high: Shape): Boolean =
      !universal(low) && !universal(high) &&
        (reachable(low).forall(free(_, upper)) ||
          (!endpoints.exists(universal) && below(high).forall(free(_, lower))))

    private def free(shape: Shape, bounds: Map[Shape, List[Shape]]): Boolean =
      !bounds.contains(shape) && equality.same(shape).forall(_.isInstanceOf[Atom])

    // `Nothing` is below every type, and an intersection below its parts.
    private def universal(side: Shape): Boolean = side match {
      case Applied(head, _) =>
        head == Shape.Meet || head == Inhabitation.Head.Nominal(ContextModels.Nothing)
      case _ => false
    }

  }

  private object SupportedInteractions {

    // The empty sum is the absurdity goal every goal carries: it has no value to view.
    private val complexCheck =
      Shape.cata[Boolean] { (node, kids) =>
        node match {
          case _: Atom | _: Evidence | _: Applied | Sum(Nil) => false
          case Product(_)                                    => kids.exists(identity)
          case _                                             => true
        }
      }

    // Where a structural lower bound meets a structural upper one, a value viewed through the upper
    // bound and a construction through the lower one may be the same value (`x: A` in its `On` case
    // and the built `On`, for `A >: Flag <: Flag`), which the solver would count twice; and the two
    // bounds may admit no instantiation at all (`A >: Flag <: Boolean`: every call is rejected, a
    // vacuous context). Neither is decidable from shapes, which erase nominal identity. A view that
    // holds its own type again is never read to its end.
    def consistent(subtypes: SubtypeClosure): Either[String, Unit] =
      if (subtypes.doubled)
        Left("unsupported subtype evidence interaction: two structural bounds of one type")
      else if (subtypes.meeting)
        Left(
          "unsupported subtype evidence interaction: a structural lower bound meets an upper one"
        )
      else if (subtypes.recursive)
        Left(
          "unsupported subtype evidence interaction: a structural view holds a value of its own type"
        )
      else Right(())

    /** Whether the solver counts a goal's values under the proofs: `values` are the goal's own,
      * `views` the supertypes they are read as beside them. A view of a sum is only ever split into
      * its case, which is a value of its own, so it is not a complex value here.
      */
    def validate(
        values: List[Shape],
        views: List[Shape],
        target: Shape,
        subtypes: SubtypeClosure
    ): Either[String, Unit] = {
      val read = values ++ views.filterNot(Shape.sumPrism.getOption(_).nonEmpty)
      if (subtypes.applied && (read :+ target).exists(complexCheck.get))
        Left(
          "unsupported subtype evidence interaction: a type application below another type, " +
            "beside more than atomic values and products"
        )
      else if (subtypes.structural && read.exists(producesViewed(_, subtypes.viewed)))
        Left(
          "unsupported subtype evidence interaction: a callable produces a value its bound views " +
            "as a structural type"
        )
      else if (subtypes.structural && sharedCase(values, target, subtypes))
        Left(
          "unsupported subtype evidence interaction: values a bound views as a structural type " +
            "may be the same case"
        )
      else Right(())
    }

    // Once its view is split, a viewed value is known by its case: two values of one case are one
    // value, not two producers of the goal. Producing a viewed type from two or more values that may
    // be read as it, or a supertype of it, is not read; a single one is. A view is the value it
    // views, never a second one.
    private def sharedCase(values: List[Shape], target: Shape, subtypes: SubtypeClosure): Boolean =
      subtypes.viewed.exists { atom =>
        mentions(target, subtypes.reachable(atom).toSet) &&
        values.count(held(_, subtypes.below(atom))) > 1
      }

    // A value whose own data holds a viewed atom: a callable's parameters and a proof's endpoints
    // are not its data.
    private def held(shape: Shape, viewed: Set[Shape]): Boolean =
      occurs(shape, viewed) {
        case _: Function | _: Evidence | _: Applied => true
        case _                                      => false
      }

    // A value an upper bound views is eliminated as its bound; one a callable produces would need
    // the callable's output eliminated, which the solver does not do for opaque results.
    private def producesViewed(shape: Shape, viewed: Set[Shape]): Boolean =
      Shape.exists(shape) {
        case Function(_, result) => mentions(result, viewed)
      }

    // An application's arguments are keys, never values: `F[A]` is not viewed through A's bound.
    private def mentions(shape: Shape, viewed: Set[Shape]): Boolean =
      occurs(shape, viewed)(_.isInstanceOf[Applied])

  }

  // A viewed atom in a shape, below no node `opaque` stops at.
  private def occurs(shape: Shape, viewed: Set[Shape])(opaque: Shape => Boolean): Boolean =
    shape match {
      case stop if opaque(stop) => false
      case atom: Atom           => viewed(atom)
      case other                => Shape.children(other).exists(occurs(_, viewed)(opaque))
    }

  /** The atoms a shape holds as values: an application's arguments are keys, not values. */
  def valueAtoms(shape: Shape): List[Shape] = shape match {
    case atom: Atom => List(atom)
    case _: Applied => Nil
    case other      => Shape.children(other).flatMap(valueAtoms)
  }

  private val canonicalized =
    Shape.cata[EqualityClosure => Shape] { (node, kids) => equality =>
      node match {
        case atom: Atom               => equality.canonical(atom)
        case existential: Existential =>
          ExistentialInputs.mapAtoms(existential)(atom => equality.canonical(atom))
        case applied: Applied => equality.canonical(Shape.rebuild(applied, kids)(_(equality)))
        case _                => Shape.rebuild(node, kids)(_(equality))
      }
    }

  private val discharged =
    Shape.cata[(EqualityClosure, SubtypeClosure) => Either[String, Shape]] {
      (node, kids) => (equality, subtypes) =>
        node match {
          case proof: Evidence => rewriteProof(proof, equality, subtypes)
          case _               => Shape.tryRebuild(node, kids.map(_(equality, subtypes)))
        }
    }

  private def rewriteProof(
      proof: Evidence,
      equality: EqualityClosure,
      subtypes: SubtypeClosure
  ): Either[String, Shape] =
    AvailableProofs.validate(proof).map { _ =>
      val proved = if (proof.equality) equality.proves(proof) else subtypes.proves(proof)
      if (proved) Product(Nil) else proof
    }

}
