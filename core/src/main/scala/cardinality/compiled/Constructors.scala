package cardinality.compiled

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.{Binding, Count, Shape}
import cardinality.analysis.inhabitation.{Card, ClosedSpaces as Spaces, Natural}
import cardinality.analysis.resolution.{StuckProjections, TopTypes}
import cardinality.capacity.Definition.Unbound
import cardinality.capacity.{BaseTypes, NothingSize, Size}
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Symbols.{Symbol, TypeMemberSymbol}
import tastyquery.Trees.{ClassDef, DefDef, ValDef}
import tastyquery.Types.{AppliedType, ByNameType, Type, TypeRef}

/** A class's row: the count of its primary constructor, the product of its positions' value spaces
  * (slice S3; v1.md §2, "constructor = a method").
  *
  *   - A position whose shape holds no type parameter is a value space, never a choice of supplied
  *     values: its factor is that space, exact where it is finite, the size algebra's tier where it
  *     is not.
  *   - The stored-size estimate reads the same position, and the method side's reading stands only
  *     where the two agree (the same count, or the same capacity width; infinite against infinite):
  *     the two algebras differ on a function from an empty type, and such a position is refused.
  *     Where the estimate has a reason not to size a ground position (an unresolved name), no
  *     number stands for it and the row is `?` with that reason; where its only reason is a type
  *     parameter, the method side's reading stands alone. A root-import throwable, open on the
  *     stored side and an ω value on the method side (register D26 (3)), is no reason: the row
  *     takes the method side's reading (`reasons`).
  *   - A recursive position, which the method side refuses, takes the estimate's size where its
  *     type is estimable (`estimable`), the stored side's size of it (`fromEstimate`).
  *   - A type parameter is an atom, or a rigid constructor (`F[_]`, `F[_[_]]`, `Shapes.binder`);
  *     its slot is left to the shape model, which counts the values the caller supplies
  *     (`Pair[A](x: A, y: A)` has four), and for a class in a class those the instance around it
  *     holds, on which it is built (`Receivers`). A position mixing type parameters with ground
  *     values is read field by field (`split`, ruling 2026-12-08): a product by its fields, a
  *     closed field as its value space, an open one (a function or an application included) left to
  *     the shape model, and a sequence of such elements as a list of any length (`sequence`); a sum
  *     is estimated as an upper bound, and any other form is refused.
  *   - A singleton or evidence beside values, with no type parameter, is a value space: beside a
  *     top the method side's, a singleton its one value; else the estimate's size.
  *   - A secondary constructor's row is a method from its parameters to the primary's arguments
  *     (`secondary`).
  *
  * A bounded type parameter's bounds are proofs, as a method's are (`Bounds`). Not read yet, where
  * a position names it: a type parameter declared variant, or a constructor with a bound; a
  * position the method side refuses for another reason than recursion, or whose type is not
  * estimable; one the estimate does not read; evidence beside a top. An anonymous contextual
  * parameter is a position like any other once `Readings` has found search selects it
  * (`Readings#searched`).
  */
final private[compiled] class Constructors(shapes: Shapes, stored: Stored, receivers: Receivers)(
    using Context
) {
  import Constructors.Position
  import Constructors.Position.Shaped
  import Unread.Uncovered

  private val bounds = new Bounds(shapes)

  /** The count of a class's constructor, built on an instance of each class `around` it (outermost
    * first): a position over a type parameter may take a value that instance holds, or a parameter
    * `captured` of the methods around a class written in a body, whose type parameters
    * `methodBinders` binds. A secondary constructor's is `secondary`'s.
    */
  def count(
      constructor: DefDef,
      around: List[ClassDef],
      methodBinders: List[(Symbol, Either[Unread, Shape])],
      captured: List[Binding]
  ): Either[Unread, Count] = {
    val made = built(constructor, methodBinders, around).map((tree, env, held) =>
      (tree, env, if (Shapes.parameters(tree.rhs.constr).isEmpty) held else held ++ captured)
    )
    if (!Readings.primary(constructor.symbol)) secondary(constructor, made)
    else {
      val owner = constructor.symbol.owner.asClass
      val variables = Shapes.typeParameters(constructor) ++ owner.typeParams
      for {
        (tree, env, held) <- made
        placed <- Traversals.sequence(
          Shapes.parameters(constructor).map(position(_, tree, env, variables.toSet))
        )
        // The proofs of the bounds of the parameters the positions or the instances around mention.
        proofs <- bounds.proofs(held.map(_.shape) ++ placed.collect { case Shaped(_, s) => s }, env)
      } yield Constructors.product(
        owner.displayFullName,
        placed,
        held,
        proofs,
        shapes.values(env.site)
      )
    }
  }

  // A secondary constructor's row, a method from its parameters to the primary constructor's
  // arguments: its self-invocation calls another constructor of the class, and every chain of them
  // ends in the primary one, so an implementation chooses those arguments, never a value of the
  // class (Rule B: the primary builds every field). A by-name argument is its value, a repeated one
  // its sequence. The instance it builds does not exist yet; what a body after the self-invocation
  // declares is another row (`<init#k>`).
  private def secondary(
      constructor: DefDef,
      made: Either[Unread, (ClassDef, Shapes.Env, List[Binding])]
  ): Either[Unread, Count] = {
    val self = constructor.symbol.displayFullName
    for {
      (tree, env, held) <- made
      inputs <- shapes.inputs(Shapes.parameters(constructor), env)
      chosen <- shapes.inputs(Shapes.parameters(tree.rhs.constr), env)
      own = held ++ Shapes.parameters(constructor).lazyZip(inputs).map { (p, shape) =>
        Binding(s"$self.${p.name}", shape, Some(p.name.toString))
      }
      // Under the proofs of the bounds of the parameters the row mentions.
      count <- bounds.count(own, Shape.Product(chosen), env)
    } yield count
  }

  // The class's tree, the environment a constructor's positions are read in (the type parameters
  // of the methods around a class written in a body bound by `binders`), and what the instances
  // `around` it hold. The primary constructor's copies of the class's type parameters are bound as
  // the class's are, for a secondary constructor's row.
  private def built(
      constructor: DefDef,
      binders: List[(Symbol, Either[Unread, Shape])],
      around: List[ClassDef]
  ): Either[Unread, (ClassDef, Shapes.Env, List[Binding])] = {
    val owner = constructor.symbol.owner.asClass
    val copies = Shapes.typeParameters(constructor)
    val variables = copies ++ owner.typeParams
    for {
      tree <- Shapes.tree(owner)
      // The class's type parameters and the constructor's copies of them: each an atom, or a
      // rigid constructor (`Shapes.binder`).
      atoms = owner.typeParams.map(Shapes.binder(owner, _, copies))
      outer <- receivers.atoms(around)
      // A bounded abstract type member of a receiver around it is not read: what the instance
      // around fixes it to is not read beside its bounds.
      _ <- outer
        .map(_._1)
        .collectFirst {
          case member: TypeMemberSymbol if Shapes.bounded(member) =>
            Unread.Uncovered(s"a bounded abstract type member around a constructor: ${member.name}")
        }
        .toLeft(())
      env = Shapes.Env.of(
        outer ++ binders ++ variables.zip(atoms ++ atoms) ++
          Shapes.typeParameters(tree.rhs.constr).zip(atoms),
        constructor.symbol
      )
      // Where the primary constructor has no parameters the row has one value, whatever the
      // instances around hold; else a secondary one may choose the primary's arguments from them.
      held <-
        if (Shapes.parameters(tree.rhs.constr).isEmpty) Right(Nil)
        else receivers.bindings(around, constructor.symbol, env, Set.empty)
    } yield (tree, env, held)
  }

  private def position(
      parameter: ValDef,
      tree: ClassDef,
      env: Shapes.Env,
      variables: Set[Symbol]
  ): Either[Unread, Position] = new Place(parameter, tree, env, variables).read

  // One position of the constructor: its parameter, on the class `tree`, read in `env`.
  final private class Place(
      parameter: ValDef,
      tree: ClassDef,
      env: Shapes.Env,
      variables: Set[Symbol]
  ) {
    private val name = parameter.name.toString
    private val tpe = parameter.tpt.toType
    // A ground position is one whose written type names no type parameter of the class.
    private val ground = !World.mentions(tpe, variables)

    def read: Either[Unread, Position] =
      // A position is an input: a top type in it is one value.
      // A recursive position takes the stored estimate below, not the method side's fallback.
      Estimates.exact(position) match {
        case Left(Unread.Refused(reason)) if recursive(reason) =>
          estimated.map(Constructors.fromEstimate(reason, _, ground)) match {
            // The estimate has no size over a type parameter: the method side's fallback, one
            // level of the recursion, stands where there is one.
            case refused @ Right(Position.Unresolved(List(`reason`))) =>
              position.flatMap(valued).orElse(refused)
            case read => read
          }
        // A recursive position the method side refuses for a parameter a class does not show:
        // under rule B the parameter is unobserved, so each class holds the fields this
        // constructor observes (`final class A(h: Boolean, b: => B)` beside `final class B(x: Int,
        // a: => A)`: `b` is one value, the row 2). Hiding fields only merges values, so the
        // position holds no more than the whole classes' estimate: an empty class stays empty,
        // under a wrapper too (`B(x: Nothing, a: => A)`: `b: => B` is 0, `b: => Option[B]` 1).
        case Left(Constructors.Hidden(reason)) if hidden =>
          observed.map(Constructors.fromEstimate(reason, _, ground))
        // Any other refusal takes the method side's fallbacks, which the exact read suspended
        // for the recursive position alone (docs/plans/estimates.md).
        case Left(_) =>
          position match {
            case Left(Unread.Refused(reason)) =>
              Left(Uncovered(s"a constructor position the method side refuses: $reason"))
            case shaped => shaped.flatMap(valued)
          }
        case shaped => shaped.flatMap(valued)
      }

    // A constructor is a method: its parameter is an argument (`TopTypes.argument`).
    private def position = shapes.of(tpe, env).map(TopTypes.argument)

    private def recursive(reason: String) =
      reason.startsWith(Shapes.Recursive) && Constructors.estimable(tpe)

    private def hidden = Constructors.estimable(tpe) && stored.recursive(tree, tpe)

    private def estimate(observer: Option[Symbol] = None) =
      stored.position(tree, tpe, observer).left.map(Uncovered(_))

    // The method side reports a position's first refusal only: the estimate stands for a
    // recursive position where no part beside the cycle is refused too (`p: (B, Outer#In)`, `B`
    // in the cycle, keeps `Outer#In`'s refusal whichever part comes first).
    private def beside(part: Type): Option[Unread] =
      Estimates.exact(shapes.of(part, env)) match {
        case Right(_)                                                            => None
        case Left(Unread.Refused(reason)) if reason.startsWith(Shapes.Recursive) => parts(part)
        case Left(Constructors.Hidden(_)) if stored.recursive(tree, part)        => parts(part)
        case Left(refusal)                                                       => Some(refusal)
      }

    private def parts(part: Type): Option[Unread] = part.dealias match {
      case by: ByNameType       => beside(by.resultType)
      case applied: AppliedType =>
        applied.args.iterator.collect { case t: Type => t }.flatMap(beside).nextOption()
      case _ => None
    }

    private def estimated =
      beside(tpe).toLeft(()).flatMap(_ => estimate())

    // The fields this constructor observes, no more than the whole classes' estimate.
    private def observed =
      estimated.flatMap(whole =>
        estimate(Some(parameter.symbol.owner)).map(own =>
          own.copy(size = own.size.map(s => whole.size.fold(s)(s.min)))
        )
      )

    private def valued(shape: Shape) =
      for {
        // An open position over a type parameter is the shape model's alone: the estimate,
        // which reads it only where it is ground or closed, is not asked.
        sized <-
          if (ground || Spaces.closed(shape)) estimate() else Right(Stored.Row(None, Nil))
        read <- Constructors.read(name, shape, sized, ground)
      } yield read

  }

}

private[compiled] object Constructors {

  // One position: left to the shape model, a value space (exact, or a tier), or why the row has
  // no number.
  private enum Position {
    case Shaped(name: String, shape: Shape)
    case Exact(space: Card)
    case Estimated(size: Size)
    case Unresolved(reasons: List[String])
    // A mixed position read field by field (`split`).
    case Parts(parts: List[Position])
  }

  import Position.*

  private def read(
      name: String,
      shape: Shape,
      estimate: Stored.Row,
      ground: Boolean
  ): Either[Unread, Position] = {
    val unbound = reasons(estimate)
    val declined = unbound.flatMap(rendered)
    // The estimate's size is compared only where it gave no reason: with one (a type parameter),
    // the method side stands alone.
    val size = estimate.size.filter(_ => unbound.isEmpty)
    if (ground && declined.nonEmpty) Right(Unresolved(declined))
    else if (Spaces.closed(shape)) Right(closed(name, shape, size))
    else if (mixes(shape)) split(name, shape, optional = false)
    // A singleton or evidence beside values and no type parameter: a value space, which the
    // shape model would count the functions of. Beside a top, the method side reads it, a stable
    // path's singleton as its one value; else the stored estimate's size stands, unless the
    // method side's reading contradicts it (below).
    // A value space of the estimate's that the method side's reading of it (`pointed`) contradicts
    // is refused, and so is the estimate's empty space where the method side has none to compare:
    // the two algebras differ on a function from an empty type.
    else if (Spaces.valued(shape)) valued(name, shape, size)
    else Right(Shaped(name, shape))
  }

  // A position mixing type parameters with ground values, read field by field (ruling 2026-12-08):
  // a product is its fields, each read on its own (`p: (A, Boolean)` beside `y: A` is a choice of
  // two `A`s for `p._1`, 2 Booleans for `p._2`); a closed field is its value space; an open one,
  // a function or an application over a type parameter included, is left to the shape model, a
  // choice of what the supplied values build (`f: A => Boolean`: `f`, `!f`, the two constants).
  // Estimate: a sum is the product of its alternatives, each optional, an upper bound
  // (`|A + B| ≤ (1 + |A|)(1 + |B|)`). Any other form stays refused.
  private def split(name: String, shape: Shape, optional: Boolean): Either[Unread, Position] = {
    def leaf(read: Shape) = if (optional) Shape.Sum(List(read, Shape.Product(Nil))) else read
    def mixing = Unresolved(
      List(s"constructor position mixes type parameters with transparent ground values: $name")
    )
    shape match {
      // A product too: one with no field, optional, is one value or none.
      case _ if Spaces.closed(shape) => Right(closed(name, leaf(shape), None))
      case Shape.Product(fields)     =>
        Traversals
          .sequence(
            fields.zipWithIndex.map((field, i) => split(s"$name._${i + 1}", field, optional))
          )
          .map(Parts(_))
      case _ if !mixes(shape)                               => Right(Shaped(name, leaf(shape)))
      case _: (Shape.Function | Shape.Applied | Shape.Poly) => Right(Shaped(name, leaf(shape)))
      case Shape.Repeated(element)                          =>
        Right(
          sequence(element).fold(mixing)(space => Exact(if (optional) space + Card.one else space))
        )
      case Shape.Sum(List(alone))  => split(name, alone, optional)
      case Shape.Sum(alternatives) =>
        Estimates
          .fallback(s"an upper bound, a sum read as the product of its alternatives: $name")(())
          .fold(Right(mixing))(_ =>
            Traversals
              .sequence(
                alternatives.zipWithIndex
                  .map((alternative, i) => split(s"$name|${i + 1}", alternative, optional = true))
              )
              .map(Parts(_))
          )
      case _ => Right(mixing)
    }
  }

  // A sequence of mixed elements, each read field by field as a tuple is (ruling 2026-12-08): a
  // list of any length of them, ω, its own elements supplying each type parameter's values; only
  // the empty list where a closed field is empty. A closed field past ω (a list of functions of
  // Strings) is not read.
  private def sequence(element: Shape): Option[Card] = {
    def fields(shape: Shape): List[Shape] = shape match {
      case Shape.Product(parts) => parts.flatMap(fields)
      case other                => List(other)
    }
    val spaces = fields(element).filter(Spaces.closed).map(Spaces.counted)
    if (spaces.exists(_.exists(_.isZero))) Some(Card.one)
    else
      Option.when(
        spaces.forall(
          _.exists(space => space.power == Natural.Zero && space.epsilon == Natural.Zero)
        )
      )(
        Card.Omega
      )
  }

  // Whether a position holds both what the caller supplies (an atom) and a value space: ground
  // values anywhere (`Spaces.mixed`), or a closed part of more than one value a field or an
  // alternative stores directly, outside a function (`(A, Boolean)`, `Either[A, Boolean]`), where
  // the shape model would count the functions of that part, not its values.
  private def mixes(shape: Shape): Boolean = Spaces.mixed(shape) || stored(shape)

  private def stored(shape: Shape): Boolean = shape match {
    case Shape.Product(parts) => beside(parts)
    case Shape.Sum(parts)     => beside(parts)
    case Shape.Repeated(part) => stored(part)
    case _                    => false
  }

  private def beside(parts: List[Shape]): Boolean =
    parts.exists(stored) || parts.exists(supplied) && parts.exists(part =>
      Spaces.closed(part) && part != Shape.Product(Nil)
    )

  // A part holding what the caller supplies: a type parameter, or a constructor applied.
  private def supplied(part: Shape): Boolean = Shape.exists(part) {
    case _: (Shape.Atom | Shape.Applied | Shape.Constructor) => true
    case _                                                   => false
  }

  // A closed position's value space, against the estimate's `size` where it gave one. A
  // constructor position takes the method side's reading (owner ruling 2026-12-21); the estimate
  // is compared with that reading under the stored side's conventions for the constructs the two
  // sides read differently on purpose (`Spaces.stored`: a top, a function from an empty domain),
  // so only a disagreement those do not explain refuses the row.
  private def closed(name: String, shape: Shape, size: Option[Size]): Position =
    Spaces.counted(shape) match {
      case Left(reason)                                       => Unresolved(List(reason))
      case Right(space) if size.exists(!comparable(shape, _)) =>
        Unresolved(size.toList.map(Spaces.disagreement(name, space, _)))
      // An infinite space takes the estimate's tier, unless the two sides read it differently.
      case Right(space) if !space.isFinite =>
        Estimated(size.filterNot(_ => Spaces.divergent(shape)).getOrElse(Spaces.estimate(shape)))
      case Right(space) => Exact(space)
    }

  private def valued(name: String, shape: Shape, size: Option[Size]): Either[Unread, Position] = {
    def unvalued = Unread.Uncovered(s"a constructor position over a singleton or evidence: $name")
    val read = Spaces.pointed(shape)
    val pointed = read.map(closed(name, _, size))
    if (TopTypes.holds(shape) || read.exists(Spaces.divergent)) pointed.toRight(unvalued)
    else
      pointed
        .collect { case refused: Unresolved => refused }
        .orElse(size.filter(pointed.nonEmpty || _ != NothingSize).map(Estimated(_)))
        .toRight(unvalued)
  }

  // A recursive position, which the method side refuses, is the estimate's (a least fixed point
  // the stored side solves): its reasons other than an unresolved name make the row `?` where one
  // names a declaration it could not read or the position is ground; with no reason at all, and a
  // size that says a value exists (not an absurd function's 0, an intersection's bound), its size
  // is the position's; otherwise the method side's refusal stands.
  private def fromEstimate(reason: String, estimate: Stored.Row, ground: Boolean): Position = {
    // A throwable (`reasons`) keeps the estimate's size from standing: the method side refuses
    // the position, and its own reason stands.
    val declined = estimate.unbound.filterNot(_.isInstanceOf[Unbound.Unknown]).flatMap(rendered)
    val refused = ground || estimate.unbound.exists(_.isInstanceOf[Unbound.Refusal])
    if (refused && declined.nonEmpty) Unresolved(declined)
    else
      estimate.size
        .filter(_ => estimate.unbound.isEmpty && !estimate.undecided)
        .fold(Unresolved(List(reason)))(Estimated(_))
  }

  // The method side's refusal of a class value for a constructor parameter it does not show.
  private object Hidden {

    def unapply(refusal: Unread): Option[String] = refusal match {
      case Unread.Refused(reason) if reason.startsWith(Sums.Hides) => Some(reason)
      case Unread.Uncovered(reason)
          if reason.startsWith(s"a capability record ${Shapes.NoField}") =>
        Some(reason)
      case _ => None
    }

  }

  // Whether a position the method side refuses is handed to the estimate: only class
  // references, applied types and by-name types, none of them a top type, `Null` or `Nothing`,
  // through aliases (no union, intersection, singleton, refinement or other form).
  private def estimable(tpe: Type)(using Context): Boolean = tpe.dealias match {
    case by: ByNameType       => estimable(by.resultType)
    case applied: AppliedType =>
      estimable(applied.tycon) && applied.args.forall {
        case arg: Type => estimable(arg)
        case _         => false
      }
    case ref: TypeRef => ref.optSymbol.forall(symbol => !Unestimable(symbol.displayFullName))
    case _            => false
  }

  private val Unestimable = Algebra.Tops ++ Set("scala.Null", "scala.Nothing")

  // The estimate's reasons a constructor row weighs. A root-import throwable, the only open class
  // the estimate names (`Algebra`), is open on the stored side (register D44) and an ω transparent
  // value on the method side (register D26 (3)): the two sides differ on it on purpose, and a
  // constructor row takes the method side's reading (owner ruling 2026-12-21), so it is no reason
  // here and the estimate's tier is compared as for any other position.
  private def reasons(estimate: Stored.Row): List[Unbound] =
    estimate.unbound.filterNot {
      case Unbound.Open(name) => BaseTypes.throwables.contains(name)
      case _                  => false
    }

  // The estimate's reason as a method row words it: an unknown name under its own category, the
  // row's `unresolved:` prefix already naming the group. An open class, always a throwable, is no
  // reason of a constructor row (`reasons`); in a recursive position it still keeps the estimate's
  // size out (`fromEstimate`).
  private def rendered(reason: Unbound): Option[String] = reason match {
    case Unbound.Unknown(name) => Some(s"unresolved type: $name")
    case Unbound.Syntax(what)  => Some(what)
    case Unbound.Refusal(what) => Some(what)
    // A type parameter or an abstract member is what the instance chooses, no reason of a row.
    case _: (Unbound.Parameter | Unbound.HigherKinded | Unbound.Member | Unbound.Unreduced |
          Unbound.Open) =>
      None
  }

  // Whether the estimate agrees with the method side's reading, as it is or under the stored
  // conventions (an estimate may already read a slot's own top as an input's one value).
  private def comparable(shape: Shape, size: Size): Boolean =
    List(shape, Spaces.stored(shape)).exists(read =>
      Spaces.counted(read).exists(agrees(_, read, size))
    )

  // Whether the estimate agrees with the value space (`ClosedSpaces.agrees`): infinite against
  // infinite.
  private def agrees(space: Card, shape: Shape, size: Size): Boolean = space match {
    case Card.Exact(value) => Spaces.agrees(value, shape, size)
    case _                 => size.hasInfinite
  }

  // The product of the positions' value spaces with the shape model's count of the slots left to
  // it; any position without a number, or stuck projections no single instantiation reduces
  // (`StuckProjections`, under the bounds' proofs), leave the row `?`.
  private def product(
      self: String,
      placed: List[Position],
      held: List[Binding],
      proofs: List[Binding],
      values: Shape => Option[Shape]
  ): Count = {
    def flat(position: Position): List[Position] = position match {
      case Parts(parts) => parts.flatMap(flat)
      case other        => List(other)
    }
    val positions = placed.flatMap(flat)
    val shaped = positions.collect { case Shaped(name, shape) => name -> shape }
    val stuck = StuckProjections.refusal(held.map(_.shape) ++ shaped.map(_._2), proofs.map(_.shape))
    positions.collect { case Unresolved(reasons) => reasons }.flatten ++ stuck match {
      case Nil =>
        Count.product(
          positions.collect { case Exact(space) => space },
          positions.collect { case Estimated(size) => size },
          Readings.count(
            held ++ proofs ++ shaped.map((name, shape) =>
              Binding(s"$self.$name", shape, Some(name))
            ),
            Shape.Product(shaped.map(_._2)),
            values
          )
        )
      case reasons => Count.Unresolved(reasons.distinct)
    }
  }

}
