package cardinality.analysis.inhabitation

import scala.PartialFunction.cond
import scala.collection.mutable

import cardinality.analysis.resolution.TopTypes
import cardinality.types.{Graphs, Traversals}
import cats.syntax.foldable.toFoldableOps
import dev.constructive.eo.optics.Plated

import GoalSolver.Producer
import Inhabitation.{Binder, Head, Shape}
import Shape.*

/** The type parameters of a supplied capability's member (capabilities C8, PB0–PB4).
  *
  * Supplied members are parametric (register D3), so a binder is not a free choice of type: free
  * theorems identify terms that instantiate it differently, and naive instantiation can count a
  * known identity as a generator of infinitely many terms. Two readings are exact and done where
  * the member is read, for an input and a goal alike, since both are type isomorphisms:
  *
  *   - PB0: a binder the member's type never mentions is irrelevant; any instantiation gives the
  *     same monomorphic type, once its bounds admit one (`close`).
  *   - PB1 (Yoneda): a binder met only as a generator `P → M` (a bare `M` is `1 → M`) and at
  *     positive positions of the rest `G(M) = Rest → Result` is the sum of its generators' domains:
  *     `∀M. (P₁ → M) → … → (Pₖ → M) → G(M) ≅ G(P₁ + … + Pₖ)` for covariant `G`. So `∀M. (A → M) → S
  *     → M` is `S → A`, `∀C. C → C` is `1`, `∀M. M → M → M` is the two-valued tag and `∀C. C` is
  *     the empty type: a member of that type makes the environment vacuous.
  *
  * Anything else stays polymorphic (`Shape.Poly`). The solver instantiates such an input only where
  * matching its result against a goal fixes every binder (PB2): where no result is a bare binder,
  * every normal form applies it at those instantiations, so the naive count bounds the true one
  * from above (quotienting only merges) and only 0 or 1 is reported, unless nothing in the context
  * takes a value of the result's constructor (`generates`); a bare-binder result may be
  * instantiated at a compound type and eliminated, so beside one no finite count is (`uncovered`).
  * A member whose result meets no goal is irrelevant there (PB3); one whose binders the goal does
  * not fix keeps a reason (PB4), unless an applied parameter's supplied values fix them (PB5,
  * `supplied`).
  */
private[cardinality] object PolymorphicMembers {

  /** A member's own type parameter as `close` reads it: its name, and which bounds it declares (a
    * context bound is the evidence parameter the callable already spells, so it is none).
    */
  final case class Declared(name: String, lower: Boolean, upper: Boolean)

  /** A member's type with its binders read (PB0, PB1), or kept for the solver. A subtype bound
    * restricts the instantiations a reading would need, so such a binder is read only when its type
    * never meets it. Even then the bound must be met by some type, or no call of the member
    * typechecks: a one-sided bound always is (`Nothing` below an upper bound, `Any` above a lower
    * one, whatever other binders it mentions), a two-sided one need not be (`M >: Int <: String`,
    * or `M >: X <: String` for a rigid `X`), so it is refused rather than dropped.
    */
  def close(member: String, parameters: List[Declared], shape: Shape): Either[String, Shape] = {
    val binders = parameters.map(p => p -> Binder(member, p.name))
    val occurring = binders.filter((_, binder) => occurs(shape, binder))
    val twoSided = parameters.find(p => p.lower && p.upper)
    val bounded = occurring.collectFirst { case (p, _) if p.lower || p.upper => p }
    (twoSided.orElse(bounded), instantiating(shape, binders)) match {
      case (Some(p), _)             => Left(s"polymorphic capability binder: ${p.name} (bounded)")
      case (None, Some((p, where))) =>
        Traversing.of(binders.map(_._2), shape).toRight(instantiated(p.name, where))
      case (None, None) =>
        val kept = occurring.map(_._2)
        Right(if (kept.isEmpty) shape else yoneda(kept, shape).getOrElse(Poly(kept, shape)))
    }
  }

  private def instantiated(binder: String, where: String): String =
    s"polymorphic capability binder: $binder ($where instantiates the binder)"

  /** Whether a member read is a traversal. */
  def traverses(shape: Shape): Boolean = Traversing.is(shape)

  /** Why a member whose result applies a binder is not read. */
  def byResult(binder: Binder): String = instantiated(binder.name, "the result")

  /** The estimate that leaves a member out of its record. */
  def absent(member: String, why: String): String =
    s"a polymorphic capability read as absent from its record: $member, $why"

  // The first binder a caller instantiates, and where: the result first, then a parameter.
  private def instantiating(
      shape: Shape,
      binders: List[(Declared, Binder)]
  ): Option[(Declared, String)] =
    binders
      .collectFirst { case (p, b) if appliesResult(shape, b) => (p, "the result") }
      .orElse(binders.collectFirst { case (p, b) if constructs(shape, b.id) => (p, "a parameter") })

  /** Whether the callable's result applies the binder's rigid constructor: a caller instantiates
    * the binder there, and the solver's terms from such a member never search the instantiation
    * (`polymorphic capability binder: G (the result instantiates the binder)`). A parameter that
    * names the binder's constructor (`m[G[_]](g: G[Unit]): H[Int]`) is refused alike
    * (`constructs`): the caller chooses G (`r.m[Option](None)`), so the parameter is not
    * unfillable.
    */
  private def appliesResult(shape: Shape, binder: Binder): Boolean =
    Shape.exists(Shape.uncurried.get(shape)._2) {
      case Applied(Head.Rigid(binder.id), _) => true
      case _                                 => false
    }

  private def constructs(shape: Shape, id: String): Boolean = Shape.exists(shape) {
    case Applied(Head.Rigid(`id`), _) | Constructor(`id`) => true
  }

  def occurs(shape: Shape, binder: Binder): Boolean = mentions(shape, binder.id)

  private def mentions(shape: Shape, id: String): Boolean = shape.atoms(id)

  // PB1: the generators of each binder, removed, and the binder replaced by the sum of their
  // domains — when every binder is covariant in what remains.
  private def yoneda(binders: List[Binder], shape: Shape): Option[Shape] = {
    val ids = binders.map(_.id)
    val bound = ids.toSet
    val (parameters, result) = Shape.uncurried.get(shape)
    val (generators, rest) = parameters.flatMap(spread).partitionMap { parameter =>
      generator(parameter, bound).toLeft(parameter)
    }
    val reduced = if (rest.isEmpty) result else Function(rest, result)
    Option.when(
      ids.forall(b => polarities(reduced, b, positive = true).exists(_.forall(identity)))
    ) {
      val sums = ids.map(b => b -> alternatives(generators.collect { case (`b`, d) => d })).toMap
      normalized(ExistentialInputs.mapAtoms(reduced)(atom => sums.getOrElse(atom.id, atom)))
    }
  }

  // A tuple parameter is its components, uncurried: `(A, B) → C ≅ A → B → C`.
  private def spread(parameter: Shape): List[Shape] = parameter match {
    case Product(fields) => fields.flatMap(spread)
    case other           => List(other)
  }

  // `P → M` with `P` free of every binder, or a bare `M` (`1 → M`): its binder and domain.
  private def generator(parameter: Shape, bound: Set[String]): Option[(String, Shape)] =
    parameter match {
      case Atom(id) if bound(id) =>
        Some(id -> Product(Nil))
      case Function(domain, Atom(id)) if bound(id) && domain.forall(free(_, bound)) =>
        Some(id -> (domain match {
          case List(single) => single
          case several      => Product(several)
        }))
      case _ => None
    }

  private def free(shape: Shape, bound: Set[String]): Boolean =
    !bound.exists(shape.atoms)

  private def alternatives(domains: List[Shape]): Shape = domains match {
    case List(single) => single
    case several      => Sum(several)
  }

  // The polarities a binder occurs at — a function parameter flips — or none where it sits under
  // a constructor whose variance this reading does not know (a rigid application, a sequence, a
  // proof, a package, a singleton or another member's binders). One pass: a part without the binder
  // joins as no polarity, so only a constructor the walk does not enter is searched for it.
  def polarities(shape: Shape, binder: String, positive: Boolean): Option[Set[Boolean]] =
    shape match {
      case Atom(`binder`)               => Some(Set(positive))
      case Function(parameters, result) =>
        joined(
          parameters.map(polarities(_, binder, !positive)) :+ polarities(result, binder, positive)
        )
      case Product(parts)                   => joined(parts.map(polarities(_, binder, positive)))
      case Sum(parts)                       => joined(parts.map(polarities(_, binder, positive)))
      case other if mentions(other, binder) => None
      case _                                => Some(Set.empty)
    }

  private def joined(parts: List[Option[Set[Boolean]]]): Option[Set[Boolean]] =
    Traversals.defined(parts).map(_.flatten.toSet)

  // A Unit parameter adds nothing (`1 → A ≅ A`), and a callable of none is its result.
  private val normalized: Shape => Shape = Plated.transform {
    case Function(parameters, result) =>
      val kept = parameters.filterNot(_ == Product(Nil))
      if (kept.isEmpty) result else Function(kept, result)
    case other => other
  }

  /** What a polymorphic input's producer path offers a goal (PB2–PB4). */
  enum Offer {

    /** Its result meets the goal under no instantiation: it heads no rule here (PB3). */
    case Irrelevant

    /** The path mentions none of the member's binders: an ordinary producer (PB0). */
    case Monomorphic

    /** The goal fixes every binder: an application at those types, whose count is exact only at 0
      * or 1 where free theorems may merge it with another (`quotient`, PB2).
      */
    case Instantiated(instance: Producer, quotient: Option[String])

    /** The member is relevant but the goal fixes no instantiation that covers its uses (PB4). */
    case Refused(reason: String)
  }

  /** Why goal-fixed instantiations do not cover a member: a path whose result is one of its binders
    * may be instantiated at a compound type and eliminated afterwards, which matching at goals
    * never searches (PB2's boundary).
    */
  def uncovered(poly: Poly, supply: Supply): Option[String] =
    GoalSolver
      .producerPaths(poly.body)
      .flatMap { producer =>
        poly.binders.find(b => producer.output == Atom(b.id)).flatMap { binder =>
          supplied(poly.binders, producer, supply) match {
            case Some(Right(_))  => None
            case Some(Left(why)) => Some(why)
            case None => Some(reason(binder, "instantiations at compound types not searched for"))
          }
        }
      }
      .headOption

  /** PB5: a path each of whose binders occurs in an applied parameter (`get[X, A](fa: F[X, A])`) is
    * called only at the types of the applied values its environment supplies. An applied type is
    * built by nothing but a value or a producer, so those values — the context's own, its fields,
    * and the results of its monomorphic producers that can be called (`outer.to(s): F[outer.X, A]`)
    * — fix every instantiation, each a monomorphic instance of the path. `None` where the path is
    * not of that form. The set is open, and the path refused, when a polymorphic producer that can
    * be applied builds such a value at a type its own binders choose (`make[X, A](a: A): F[X, A]`).
    */
  def supplied(binders: List[Binder], producer: Producer, supply: Supply): Instances =
    supply.instances.getOrElseUpdate(binders -> producer, instances(binders, producer, supply))

  private type Instances = Option[Either[String, List[Shape]]]

  private def instances(binders: List[Binder], producer: Producer, supply: Supply): Instances = {
    val bound = mentioned(binders, producer)
    val ids = bound.map(_.id).toSet
    val patterns = producer.parameters.collect { case p: Applied if !free(p, ids) => p }
    val (fixed, rest) = bound.partition(b => patterns.exists(occurs(_, b)))
    Option.when(fixed.nonEmpty) {
      val heads = patterns.map(_.head).toSet
      if (supply.opens(heads))
        Left(
          reason(
            fixed.head,
            "instantiations not closed: a polymorphic producer builds an argument of"
          )
        )
      else {
        val values = supply.values
        val candidates = supply.applied.filter(a => heads(a.head))
        val fixes = patterns.foldLeft(List(Map.empty[String, Shape])) { (found, pattern) =>
          for {
            sofar <- found
            candidate <- candidates
            next <- matching(pattern, candidate, fixed.map(_.id).toSet)
            fix <- agreeing(sofar, next)
          } yield fix
        }
        Traversals
          .sequence(fixes.distinct.map(placed(bound, producer, _, values)))
          .map(_.map { instance =>
            val callable = Function(instance.parameters, instance.output)
            if (rest.isEmpty) callable else Poly(rest, callable)
          })
      }
    }
  }

  /** A context's values as `supplied` reads them for each of its paths, read once. The heads
    * available grow from the context's values to a least fixed point (a parameter of any other form
    * is taken as available); the applied values are the context's and the results of its
    * monomorphic paths that can be called; and a set of heads is open where a polymorphic path that
    * can be called builds a value of one of them at a type its binders choose.
    */
  final class Supply(val env: List[Shape], val values: Shape => Option[Shape]) {

    /** What `supplied` found of each path. */
    val instances = mutable.Map.empty[(List[Binder], Producer), Instances]

    private val callable = {
      val paths = env.flatMap(pathsOf)
      def applicable(p: Producer, found: Set[Head]) =
        p.parameters.collect { case a: Applied => a.head }.forall(found)
      val available = Graphs.fixpoint(env.collect { case Applied(head, _) => head }.toSet) {
        found =>
          found ++ paths.collect {
            case (_, p @ Producer(_, Applied(head, _))) if applicable(p, found) => head
          }
      }
      paths.filter((_, p) => applicable(p, available))
    }

    val applied: List[Applied] =
      (env ++ callable.collect { case (own, p) if free(p.output, own) => p.output }).collect {
        case a: Applied => a
      }.distinct

    def opens(heads: Set[Head]): Boolean =
      callable.exists((own, p) => !keeps(own, p) && chooses(p.output, own, heads))

  }

  // Every producer path of a context value, with the binders it is polymorphic in.
  private def pathsOf(shape: Shape): List[(Set[String], Producer)] = shape match {
    case f: Function         => GoalSolver.producerPaths(f).map(Set.empty -> _)
    case Poly(binders, body) =>
      GoalSolver.producerPaths(body).map(binders.map(_.id).toSet -> _)
    case _ => Nil
  }

  // Whether each argument of an applied result is a type its call was given: a fixed one, or a
  // binder an applied parameter fixes (`compose(f: F[B, C], g: F[A, B]): F[A, C]`). Such a path
  // builds values at the types supplied and no others.
  private def keeps(own: Set[String], producer: Producer): Boolean = {
    val fixed = producer.parameters.collect { case p: Applied => p.atoms }.flatten.toSet
    cond(producer.output) {
      case Applied(_, keys) =>
        keys.forall {
          case Atom(id) if own(id) => fixed(id)
          case key                 => free(key, own)
        }
    }
  }

  // Whether a result holds a value of one of `heads` at a type its call chooses: one of its own
  // binders, or a witness each call opens afresh.
  private def chooses(output: Shape, own: Set[String], heads: Set[Head]): Boolean = {
    def headed(shape: Shape) = Shape.exists(shape) {
      case Applied(head, _) => heads(head)
    }
    Shape.exists(output) {
      case applied: Applied   => headed(applied) && !free(applied, own)
      case Existential(_, in) => headed(in)
    }
  }

  /** A polymorphic member held in what a callable returns (a record's `def` whose value is a record
    * with a polymorphic `apply`, at any depth) is read as a polymorphic member of its own, taking
    * the callable's parameters first: a function into a product is a product of functions, and a
    * binder commutes with an arrow, a product or another binder that does not mention it. A binder
    * is one per declaration (`Binder.id`), so the same member met at two instantiations, one inside
    * the other, would be captured: such a member is not moved (its record is still split, which
    * changes no count). Only values that hold a polymorphic member are rewritten.
    */
  def hoisted(shape: Shape): Shape = shape match {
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

  /** Whether a producer path of a member mentions none of its binders. */
  def monomorphic(binders: List[Binder], producer: Producer): Boolean =
    mentioned(binders, producer).isEmpty

  /** What one producer path of a polymorphic member — its parameters and output, binders free —
    * offers `target`. A path whose output is eliminated rather than matched (a sum, a ground value,
    * a sequence, an existential) is relevant to every goal and fixed by none. One PB5 instantiates
    * (`supplied`) offers nothing further itself.
    */
  def offer(
      binders: List[Binder],
      producer: Producer,
      target: Shape,
      supply: Supply
  ): Offer = {
    val offered = mentioned(binders, producer) match {
      case Nil                                       => Offer.Monomorphic
      case named :: _ if eliminated(producer.output) => Offer.Refused(undetermined(named))
      case bound => instantiated(bound, producer, target, supply)
    }
    (offered, supplied(binders, producer, supply)) match {
      case (_, Some(Right(_)))                 => Offer.Irrelevant
      case (_: Offer.Refused, Some(Left(why))) => Offer.Refused(why)
      case _                                   => offered
    }
  }

  // A path mentioning `bound`, its output matched against the goal (PB2–PB4).
  private def instantiated(
      bound: List[Binder],
      producer: Producer,
      target: Shape,
      supply: Supply
  ): Offer =
    matching(producer.output, target, bound.map(_.id).toSet).fold(Offer.Irrelevant) { fixed =>
      (
        bound.find(b => !fixed.contains(b.id)),
        placed(bound, producer, fixed, supply.values)
      ) match {
        case (Some(free), _) => Offer.Refused(undetermined(free))
        case (_, Left(why))  => Offer.Refused(why)
        case (_, Right(instance)) if eliminated(instance.output) =>
          Offer.Refused(quotient(bound.head))
        case (_, Right(instance)) =>
          val merged = Option.unless(generates(producer, supply.env))(quotient(bound.head))
          Offer.Instantiated(instance, merged)
      }
    }

  // A path at an instantiation of its binders, or why the instance is not read. A type argument is
  // matched as a key, the name of a type (`F[Boolean]`), and a declared type's key holds none of
  // its values: a path that takes or gives a value of a binder so fixed (`pure[A](a: A): F[A]` for
  // a goal `F[Boolean]`) is read at the values `values` gives the key, and refused where it gives
  // none, or where a proof or an intersection takes the binder's type. Those values may bring a top
  // type, read by its place in the instance as in any argument.
  private def placed(
      bound: List[Binder],
      producer: Producer,
      fixed: Map[String, Shape],
      values: Shape => Option[Shape]
  ): Either[String, Producer] = {
    val parts = producer.output :: producer.parameters
    def valueless(binder: Binder)(key: Shape): Boolean = {
      val placed = parts.map(valued(_, Set(binder.id)))
      placed.exists(typed(_, binder.id)) || (placed != parts && values(key).isEmpty)
    }
    val declared = bound.filter(b => fixed.get(b.id).exists(Shape.declared))
    val instance = at(fixed, values)(Function(producer.parameters, producer.output))
    declared
      .find(b => fixed.get(b.id).exists(valueless(b)))
      .map(reason(_, "a declared type's values are not read from its key for"))
      .toLeft(TopTypes.argument(instance) match {
        case Function(parameters, output) => Producer(parameters, output)
        case value                        => Producer(Nil, value)
      })
  }

  // Whether a proof or an intersection takes the binder as a type.
  private def typed(shape: Shape, id: String): Boolean = Shape.exists(shape) {
    case part @ (_: Evidence | Applied(Shape.Meet, _)) => mentions(part, id)
  }

  // A shape at an instantiation of its binders: each is its type in an application's arguments, and
  // the values of that type elsewhere.
  private def at(fixed: Map[String, Shape], values: Shape => Option[Shape])(shape: Shape): Shape = {
    val held = fixed.collect {
      case (id, key) if Shape.declared(key) => values(key).map(id -> _)
    }.flatten
    val all = fixed ++ held.map((id, value) => valueOf(id) -> value)
    ExistentialInputs.mapAtoms(valued(shape, held.map(_._1).toSet))(a => all.getOrElse(a.id, a))
  }

  // Each binder that stands for values, outside an application's arguments and a proof, by a name
  // of its own.
  private def valued(shape: Shape, ids: Set[String]): Shape = shape match {
    case Atom(id) if ids(id)      => Atom(valueOf(id))
    case _: Applied | _: Evidence => shape
    case other                    => Shape.descend(other)(valued(_, ids))
  }

  private def valueOf(binder: String): String = s"$binder#value"

  // Whether applications of a path whose result is a rigid application are told apart by their
  // arguments: nothing in the context takes a value of that constructor, so it may be the type
  // whose constructors are the context's producers of it, each keeping its arguments. Then no free
  // theorem merges two applications.
  private def generates(producer: Producer, env: List[Shape]): Boolean =
    cond(producer.output) { case Applied(Head.Rigid(id), _) => !env.exists(consumes(_, id)) }

  private def consumes(shape: Shape, id: String): Boolean = shape match {
    case Function(parameters, result) =>
      // The key of a source is a type's name.
      parameters.filterNot(MappingMembers.isSource).exists(constructs(_, id)) ||
      consumes(result, id)
    case Evidence(lower, upper, false) => constructs(lower, id) || consumes(upper, id)
    case _: Evidence | _: Constructor  => constructs(shape, id)
    case _: Applied                    => false
    case other                         => Shape.children(other).exists(consumes(_, id))
  }

  private def mentioned(binders: List[Binder], producer: Producer): List[Binder] =
    binders.filter(b => (producer.output :: producer.parameters).exists(occurs(_, b)))

  // A result the solver eliminates by cases rather than matches against a goal.
  private def eliminated(output: Shape): Boolean =
    NeutralSaturation.eliminable(output) || cond(output) { case _: Existential | _: Poly => true }

  // First-order matching: the binders in `pattern` are variables, every other node must agree.
  def matching(
      pattern: Shape,
      target: Shape,
      bound: Set[String]
  ): Option[Map[String, Shape]] =
    pattern match {
      case Atom(id) if bound(id)           => Some(Map(id -> target))
      case _ if free(pattern, bound)       => Option.when(pattern == target)(Map.empty)
      case _: (Existential | Poly)         => None
      case _ if !sameNode(pattern, target) => None
      case _                               =>
        val pairs = Shape.children(pattern).zip(Shape.children(target))
        pairs.foldLeftM(Map.empty[String, Shape]) {
          case (sofar, (p, t)) =>
            matching(p, t, bound).flatMap(agreeing(sofar, _))
        }
    }

  // Two sets of binder fixes joined, when they agree on every binder both fix.
  private def agreeing(
      sofar: Map[String, Shape],
      next: Map[String, Shape]
  ): Option[Map[String, Shape]] =
    Option.when(next.forall((b, s) => sofar.get(b).forall(_ == s)))(sofar ++ next)

  // The same node with the same non-shape fields, whatever its children.
  private def sameNode(pattern: Shape, target: Shape): Boolean = {
    val kids = Shape.children(target)
    Shape.children(pattern).size == kids.size &&
    Shape.rebuild(pattern, kids)(identity) == target
  }

  private def undetermined(binder: Binder): String =
    reason(binder, "not determined by the result of")

  private def quotient(binder: Binder): String =
    reason(binder, "free-theorem quotient not modelled for")

  private def reason(binder: Binder, why: String): String =
    s"polymorphic capability binder: ${binder.name} ($why ${binder.member})"

}
