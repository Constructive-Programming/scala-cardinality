package cardinality.analysis.inhabitation

import cardinality.analysis.Estimates
import cardinality.analysis.resolution.TopTypes
import cardinality.capacity.{Size, Tier, Tiers}
import cardinality.types.Traversals
import dev.constructive.eo.generics.prism
import dev.constructive.eo.optics.{Getter, Plated}
import dev.constructive.eo.schemes.Schemes

/** Counts observationally distinct inhabitants in a restricted pure, total parametric calculus.
  *
  * Supported: free atoms, products, finite sums in the context, arrow introduction, and reusable
  * first-order producers (including curried ones and projections of product results). Products are
  * eta-expanded; Unit has one implementation. Sum contexts are exhaustively split, with independent
  * implementations in each branch. Provenance distinguishes opaque values.
  *
  * Sequences use finite sequence introduction (Nil/Cons); a supplied one is eliminated by length
  * (`SequenceElimination`) where it is a value of the environment, and refused elsewhere.
  *
  * A supplied callable with a sum or ground result is eliminated once per argument tuple and path
  * (`NeutralSaturation`); the isolated-observation certificate in OpaqueSumForwarding answers where
  * nothing was eliminated yet. A supplied member's own type parameters are read by
  * `PolymorphicMembers`. TerminalHigherOrder certifies terminal atomic higher-order outputs and
  * first-order functional arguments. Other elimination and higher-order application remain
  * unresolved when potentially relevant. No equations on opaque functions, effects, recursion, or
  * casts are assumed. The search itself is `GoalSolver`; its rule graph is counted by `Live`.
  */
object Inhabitation {

  enum Shape {
    case Atom(id: String)
    // A validated accessible stable reference has one value, not one interchangeable Unit.
    // Its widened binding remains usable, with the reference's original provenance.
    case Singleton(id: String, underlying: Option[Shape])
    case Product(fields: List[Shape])
    case Sum(alternatives: List[Shape])
    case Function(parameters: List[Shape], result: Shape)
    case Repeated(element: Shape)
    case Evidence(left: Shape, right: Shape, equality: Boolean)
    case Existential(witnesses: List[String], body: Shape)
    // A transparent scalar: every value is a literal and the type's own equality tells them apart,
    // so a supplied one is split by case analysis and a goal of it is built from its literals.
    case Ground(name: String, size: Card)
    // A rigid type constructor applied to nominal argument keys: no constructor and no eliminator,
    // so a value of it is produced only by one of the same head over the same keys.
    case Applied(head: Head, arguments: List[Shape])
    // A name bound to a type constructor in a binding environment, never a value type.
    case Constructor(token: String)
    // A supplied member's own type parameters over its type (`∀M. τ`): an input is instantiated at
    // the goals its result meets, a goal is built for fresh rigid binders. Binder atoms are unique to
    // their member, so they are never captured (`PolymorphicMembers`).
    case Poly(binders: List[Binder], body: Shape)

    // The solver looks deep shapes up again and again: each keeps its hash.
    override lazy val hashCode: Int = scala.util.hashing.MurmurHash3.caseClassHash(this)

    /** The cases of every node in it. */
    lazy val kinds: Set[Class[?]] =
      Shape.children(this).foldLeft(Set[Class[?]](getClass))(_ ++ _.kinds)

    /** Whether a proof is anywhere in it. */
    def holdsEvidence: Boolean = kinds(classOf[Shape.Evidence])

    /** Its value space, when it is closed and its arithmetic is computed. */
    lazy val space: Option[Card] = ClosedSpaces.count(this)

    /** Every atom in it, bound ones included. */
    lazy val atoms: Set[String] = named(_.atoms)

    /** The atoms no binder in it binds. */
    lazy val free: Set[String] = named(_.free) -- Shape.bound(this)

    /** Every name in it, a binder of an atom it does not hold included. */
    lazy val names: Set[String] = named(_.names) ++ Shape.bound(this)

    // An atom's own name; what `read` gives the children of any other shape.
    private def named(read: Shape => Set[String]): Set[String] = this match {
      case Shape.Atom(id) => Set(id)
      case _              => Shape.children(this).flatMap(read).toSet
    }

    /** How deep each head of an application nests in it. */
    lazy val nesting: Map[Head, Int] = {
      val below = Shape.nesting(Shape.children(this))
      this match {
        case Shape.Applied(head, _) => below.updated(head, below.getOrElse(head, 0) + 1)
        case _                      => below
      }
    }

  }

  /** A supplied member's own type parameter, named by its member's identity and its own name: the
    * atom it is read as is unique to that member.
    */
  final case class Binder(member: String, name: String) {
    val id: String = s"∀$member:$name"
  }

  /** The head of an application: a rigid binder, or a declared or builtin type (a key's head). */
  enum Head {
    case Rigid(binder: String)
    case Nominal(declaration: String)
  }

  object Shape {

    /** The head of an intersection of abstract types (`S & B`): a type of its own below each part.
      * A goal of it is built only from a value of it; a value of it is also each part
      * (`GoalSolver`).
      */
    val Meet: Head = Head.Nominal("<meet>")

    /** The intersection of abstract types `parts`, in one order whatever the written one. */
    def meet(parts: List[Shape]): Shape = Applied(Meet, parts.distinct.sortBy(_.toString))

    // A node's children, and the same node over new ones.
    private val parts: Shape => (List[Shape], List[Shape] => Shape) = {
      case Singleton(id, Some(u))       => List(u) -> (kids => Singleton(id, Some(kids.head)))
      case Product(fields)              => fields -> Product.apply
      case Sum(alternatives)            => alternatives -> Sum.apply
      case Function(parameters, result) =>
        (parameters :+ result) -> (kids => Function(kids.take(parameters.size), kids.last))
      case Repeated(element)         => List(element) -> (kids => Repeated(kids.head))
      case Evidence(left, right, eq) =>
        List(left, right) -> (kids => Evidence(kids.head, kids(1), eq))
      case Existential(w, body) => List(body) -> (kids => Existential(w, kids.head))
      case Poly(binders, body)  => List(body) -> (kids => Poly(binders, kids.head))
      case Applied(head, args)  => args -> (kids => Applied(head, kids))
      case leaf                 => Nil -> (_ => leaf)
    }

    given platedShape: Plated[Shape] = cardinality.types.Traversals.plated(parts)

    /** A rigid binder applied to its arguments' keys. */
    def rigid(binder: String, keys: List[Shape]): Shape = Applied(Head.Rigid(binder), keys)

    def cata[A](alg: (Shape, Iterable[A]) => A): Getter[Shape, A] =
      Schemes.untyped.cata[Shape, A]((node, kids) => alg(node, kids.toList))

    /** `node` over new children: `node` itself, with what it keeps, where they are its own. */
    def rebuild[A](node: Shape, kids: Iterable[A])(f: A => Shape): Shape = {
      val (own, over) = parts(node)
      val made = kids.iterator.map(f).toList
      if (made.corresponds(own)(_ eq _)) node else over(made)
    }

    def children(shape: Shape): List[Shape] = shape match {
      case Singleton(_, Some(u))      => List(u)
      case Product(fields)            => fields
      case Sum(alternatives)          => alternatives
      case Function(parameters, rest) => parameters :+ rest
      case Repeated(element)          => List(element)
      case Evidence(left, right, _)   => List(left, right)
      case Existential(_, body)       => List(body)
      case Poly(_, body)              => List(body)
      case Applied(_, args)           => args
      case _                          => Nil
    }

    // The atoms a node binds over its body: an existential's witnesses, a member's own binders.
    private def bound(node: Shape): List[String] = node match {
      case Existential(witnesses, _) => witnesses
      case Poly(binders, _)          => binders.map(_.id)
      case _                         => Nil
    }

    /** How deep each head of an application nests in the deepest of these shapes. */
    def nesting(shapes: List[Shape]): Map[Head, Int] =
      shapes.flatMap(_.nesting).groupMapReduce(_._1)(_._2)(math.max)

    /** Every shape in a shape, itself first. */
    def universe(shape: Shape): List[Shape] = shape :: children(shape).flatMap(universe)

    def exists(shape: Shape)(predicate: Shape => Boolean): Boolean =
      predicate(shape) || children(shape).exists(exists(_)(predicate))

    /** Whether a key names a declared type. */
    def declared(key: Shape): Boolean = key match {
      case Applied(head: Head.Nominal, _) => head != Meet
      case _                              => false
    }

    /** Whether a shape holds one of these atoms, or an application of one. */
    def mentions(shape: Shape, names: Set[String]): Boolean = exists(shape) {
      case Atom(id)                   => names(id)
      case Applied(Head.Rigid(id), _) => names(id)
      case _                          => false
    }

    val atomPrism = prism[Shape, Atom]
    val functionPrism = prism[Shape, Function]
    val sumPrism = prism[Shape, Sum]
    val evidencePrism = prism[Shape, Evidence]

    def tryRebuild(node: Shape, kids: Iterable[Either[String, Shape]]): Either[String, Shape] =
      Traversals.sequence(kids).map(rebuild(node, _)(identity))

    def freshName(prefix: String, start: Int = 0)(taken: String => Boolean): (String, Int) = {
      val index = Iterator.from(start).find(i => !taken(s"$prefix$i")).get
      s"$prefix$index" -> (index + 1)
    }

    val dataAtoms: Getter[Shape, Option[List[Atom]]] =
      cata[Option[List[Atom]]] { (node, kids) =>
        node match {
          case a: Atom    => Some(List(a))
          case Product(_) => Traversals.defined(kids).map(_.flatten)
          case _          => None
        }
      }

    val uncurried: Getter[Shape, (List[Shape], Shape)] =
      cata[(List[Shape], Shape)] { (node, kids) =>
        node match {
          case Function(parameters, _) =>
            val (rest, leaf) = kids.last
            (parameters ++ rest, leaf)
          case leaf => (Nil, leaf)
        }
      }

  }

  /** A value of the environment: its identity, its type, and the source name a reason gives it
    * (none for a value the analysis introduces).
    */
  case class Binding(id: String, shape: Shape, label: Option[String] = None)

  enum Count {
    case Finite(value: BigInt)

    /** An exact count too large for a literal: `2^(2^37)` for an `Int` endomorphism. */
    case Symbolic(value: Natural)

    /** An infinite count: `a·ε₀ + b·ωⁿ + c·ω + n`, every coefficient exact (`Count.Countable` is
      * one unit of ω).
      */
    case Infinite(card: Card)

    /** A value space the estimate read: the capacity `≤2^32` for an `Int`, `ω` for a sealed family,
      * `ε₀` for a function space. The size's own rendering, bound and not proof — an exact count
      * still renders as `Finite`. What is known: more than 127 values, since every count to 127 is
      * an exact coefficient (`FinitePart.exact`) and the algebra keeps zero and one exact; a space
      * with no infinite tier is a finite count; and an unmarked infinite tier is an infinite count.
      * A space marked as an upper bound (`Size.bounds`: a finite power too wide to raise read as
      * `ω`, a coefficient read as the tier above) proves nothing of its tier; it is held only
      * inside an estimate, and is `?` where estimates are off (`Count.estimated`).
      */
    case Bounded(size: Size)
    case Unresolved(reasons: List[String])

    /** A count read with a fallback where the exact reading refuses (docs/plans/estimates.md): a
      * measured guess, never a claim. `reasons` say how it was obtained and what would make it
      * exact.
      */
    case Estimate(count: Count, reasons: List[String])

    def render: String = this match {
      case Finite(value)   => Natural.Lit(value).render
      case Symbolic(value) => value.render
      case Infinite(card)  => Count.render(card)
      case Bounded(size)   => size.render
      case Unresolved(_)   => "?"
      case Estimate(c, _)  => "~" + c.render
    }

    /** At most this count, each number in it short (`Natural.leading`). */
    private[inhabitation] def leading: Count = this match {
      case Symbolic(value)      => Count.of(Card.Exact(Natural.leading(value)))
      case Infinite(card)       => Infinite(card.leading)
      case Estimate(c, reasons) => Estimate(c.leading, reasons)
      case other                => other
    }

    /** The exact count zero: no implementation at all. */
    def isZero: Boolean = this == Finite(0)

    def isFinite: Boolean = this match {
      case Finite(_) | Symbolic(_)     => true
      case Bounded(space)              => !space.hasInfinite
      case Infinite(_) | Unresolved(_) => false
      case Estimate(c, _)              => c.isFinite
    }

    /** The highest tier the count reaches (`Tiers`: finite, ω, ωⁿ, ε₀); none for `?`. */
    def tier: Option[Tier] = this match {
      case Finite(_) | Symbolic(_) => Some(Tier.Finite)
      case Infinite(card)          => Some(card.top)
      case Bounded(space)          => Some(space.top)
      case Unresolved(_)           => None
      case Estimate(c, _)          => c.tier
    }

    /** Whether the count is known to be at least `n`: the solver's count, or a bounded space's
      * floor (more than 127 values, `Bounded`, an infinite tier included only as that floor, since
      * a marked one may stand for a finite count); an estimate's guess is not.
      */
    def atLeast(n: BigInt): Boolean = this match {
      case Finite(value)                  => value >= n
      case Symbolic(_) | Infinite(_)      => true
      case Bounded(_)                     => n <= 128
      case Unresolved(_) | Estimate(_, _) => false
    }

  }

  object Count {

    /** Whether `a` is certainly larger than `b`: where it is not known, false. */
    def above(a: Count, b: Count): Boolean = (a, b) match {
      case (Count.Finite(x), Count.Finite(y))   => x > y
      case (Count.Symbolic(_), Count.Finite(_)) => true
      case (Count.Infinite(_), Count.Finite(_)) => true
      // Tier by tier from ε₀ down, each coefficient a literal, at one `ωⁿ` degree.
      case (Count.Infinite(x), Count.Infinite(y)) =>
        x.powerDegree == y.powerDegree && literals(x)
          .zip(literals(y))
          .exists((m, n) => Ordering.Implicits.seqOrdering[Seq, BigInt].gt(m, n))
      case _ => false
    }

    private def literals(card: Card): Option[Seq[BigInt]] = {
      val read = card.coordinates.reverse.collect { case Natural.Lit(v) => v }
      Option.when(read.sizeIs == card.coordinates.size)(read)
    }

    /** One unit of ω: countably many. */
    val Countable: Count = Infinite(Card.Omega)

    /** One unit of `ωⁿ`: a finite power of ω above one. */
    val Power: Count = Infinite(Card.Power)

    /** One unit of ε₀: an infinite base over an infinite exponent. */
    val Epsilon: Count = Infinite(Card.Epsilon)

    /** The exact count a solver's card stands for. */
    def of(card: Card): Count = card match {
      case Card.Exact(Natural.Lit(value)) => Finite(value)
      case Card.Exact(value)              => Symbolic(value)
      case infinite                       => Infinite(infinite)
    }

    /** `a·ε₀ + b·ωⁿ + c·ω + n`: zero terms drop out, a unit coefficient too, and a symbolic one
      * prints in parentheses before its tier.
      */
    def render(card: Card): String =
      Tier.infinite
        .map(i => term(i.of(card.coordinates), i.name))
        .:+(if (card.finite == Natural.Zero) "" else card.finite.render)
        .filter(_.nonEmpty)
        .mkString(" + ")

    private def term(coefficient: Natural, tier: String): String = coefficient match {
      case Natural.Lit(n) => Tiers.term(n, tier)
      case symbolic       => s"(${symbolic.render})·$tier"
    }

    /** The count a constructor admits: the product of its positions' value spaces. Exact spaces
      * multiply exactly with the shape model's count of the remaining positions; the positions only
      * the estimate read multiply as the size algebra multiplies spaces — `2 × ω = ω`, a tier
      * beside a higher tier answers the higher. A position that stayed unresolved leaves the
      * product unresolved: a number behind an unreadable name is not a count.
      */
    def product(exact: List[Card], estimated: List[Size], implementations: Count): Count =
      implementations match {
        case Unresolved(reasons)  => Unresolved(reasons)
        case Estimate(c, reasons) => Estimate(product(exact, estimated, c), reasons)
        // A bound the shape model gave (an estimate's size): the factors multiply it as they
        // multiply an estimated position, where each exact one has a size.
        case Bounded(bound) =>
          Traversals
            .sequence(exact.map(card => sized(card, estimated).toRight(card)))
            .fold(
              card =>
                Unresolved(List(s"constructor space has no estimate form: ${of(card).render}")),
              sizes => bounded((sizes ++ estimated).foldLeft(bound)(_ * _))
            )
        case solved =>
          Natural
            .attempt {
              val card = exact.foldLeft(cardOf(solved))(_ * _)
              if (estimated.isEmpty) of(card)
              else
                sized(card, estimated).fold(
                  Unresolved(List(s"constructor space has no estimate form: ${of(card).render}"))
                )(space => bounded(estimated.foldLeft(space)(_ * _)))
            }
            .fold(reason => Unresolved(List(reason)), identity)
      }

    // An exact space as the size algebra multiplies it by the estimated ones. Estimate: beside an
    // infinite one, a coefficient past the literal width is read as one, a lower bound.
    private def sized(card: Card, estimated: List[Size]): Option[Size] =
      card.literalTiers.orElse(
        if (estimated.exists(_.hasInfinite))
          Estimates.fallback(
            s"${Estimates.Lower}, a coefficient too wide for the size algebra read as one"
          )(card.floor)
        else None
      )

    // The solver answers with an exact count, ω or a reason, never with an estimate's bound.
    private def cardOf(count: Count): Card = count match {
      case Finite(value)                               => Card.exact(value)
      case Symbolic(value)                             => Card.Exact(value)
      case Infinite(card)                              => card
      case Bounded(_) | Unresolved(_) | Estimate(_, _) =>
        throw new IllegalArgumentException(s"a solver count has no exact card: $count")
    }

    /** A count the capacity algebra read: exact where every coefficient is, a bound otherwise, and
      * an estimate where the space is only an upper bound (`Size.bounds`).
      */
    def estimated(space: Size): Count =
      if (space.upperBound) ceiling(space) else Card.ofSize(space).fold(bounded(space))(of)

    private def bounded(space: Size): Count =
      if (space.upperBound) ceiling(space)
      else if (space.hasInfinite) Bounded(space)
      else
        cardinality.capacity.SizeOptics.exactValue
          .getOption(space.finite)
          .fold[Count](Bounded(space))(Finite(_))

    // A space the algebra read only as an upper bound: that estimate, its reasons logged, where
    // estimates are on; `?` with them otherwise, and always where it bounds nothing.
    private def ceiling(space: Size): Count =
      space.bounds
        .foldLeft(Option.unless(space.unbounded)(Bounded(space): Count))((count, why) =>
          count.flatMap(Estimates.fallback(why)(_))
        )
        .getOrElse(Unresolved(space.bounds))

  }

  import Count.*

  /** The solver budget a search exhausted. */
  private[inhabitation] enum Budget(val message: String) {
    case Depth extends Budget("solver depth budget exhausted")
    case TraversalDepth extends Budget("solver traversal depth budget exhausted")
    case States(max: Int) extends Budget(s"Inhabitation state budget exceeded ($max)")
  }

  private[inhabitation] class Limit(budget: Budget) extends RuntimeException(budget.message)

  private[inhabitation] class Unsupported(message: String) extends RuntimeException(message)

  def count(
      bindings: List[Binding],
      result: Shape,
      maxStates: Int = 1024,
      inspect: String => Unit = _ => (),
      maxDepth: Int = Int.MaxValue,
      values: Shape => Option[Shape] = _ => None
  ): Count = {
    // Arguments before the method (v1.md §2): an output top in an argument is one value, so the
    // count is the result's choices.
    val placed = bindings.map(b => b.copy(shape = TopTypes.argument(b.shape)))
    def run = solved(placed, result, maxStates, inspect, maxDepth, values)
    inspect("solver preparation")
    limited(run) {
      Estimates.fallback(
        s"${Estimates.Lower}, a number the symbolic form cannot hold rounded down"
      )(limited(Natural.rounding(run).leading)(None))
    }
  }

  // The count `run` answers, or why it stops: past the arithmetic's budget, `past` where there is
  // one.
  private def limited(run: => Count)(past: => Option[Count]): Count =
    try run
    catch {
      case error: Limit            => Unresolved(List(error.getMessage))
      case error: Unsupported      => Unresolved(List(error.getMessage))
      case error: Natural.Exceeded => past.getOrElse(Unresolved(List(error.getMessage)))
    }

  private def solved(
      bindings: List[Binding],
      result: Shape,
      maxStates: Int,
      inspect: String => Unit,
      maxDepth: Int,
      values: Shape => Option[Shape]
  ): Count =
    RepeatedArguments.prepare(bindings, TopTypes.polarized(result, true)) match {
      case Left(count)                                                  => count
      case Right(RepeatedArguments.Prepared.Direct(normalized, target)) =>
        new GoalSolver(maxStates, inspect, maxDepth, values).run(normalized, target)
      case Right(RepeatedArguments.Prepared.Eliminate(rest, sequences, target)) =>
        SequenceElimination.count(
          rest,
          sequences,
          target,
          count(_, _, maxStates, inspect, maxDepth, values)
        )
    }

}
