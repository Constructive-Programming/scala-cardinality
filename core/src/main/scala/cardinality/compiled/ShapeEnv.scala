package cardinality.compiled

import cardinality.analysis.inhabitation.Inhabitation.Shape
import tastyquery.Contexts.Context
import tastyquery.Symbols.*
import tastyquery.Types.*

/** What a type is read in: the shapes its type parameters stand for, the definition measured (what
  * it may see decides an opaque type), the classes being read (a cycle is refused), and whether the
  * type is compared with another as a type (`nominal`), where a type of the module is not its
  * shape. A type parameter `unread` is the reason of a type that names it, and of nothing else: an
  * unused parameter's kind tells nothing. A value `preceding` is built before the measured
  * definition's receiver, which it therefore never is. A class's type parameter `written` with an
  * argument is that type as the site naming the class wrote it, read there: a match type over the
  * parameter is the match on the argument. A written type lambda's parameter `applied` to an
  * argument is that argument, read where it was applied (`Shapes.bound`). `held` keeps every
  * instance's abstract type members where two instances hold one declaration (`binders` keeps one).
  * `fixed` holds the abstract type members a refinement of the class being read sets to a type
  * (`Ops[F] { type T = G[F] }`), for that class's members alone. `omitted` holds the members the
  * record read next leaves out, which another part of an intersection holds. In a `tied` one a
  * class is read as an equation, each class it names a variable (`RecursiveData`).
  */
final private[compiled] case class ShapeEnv(
    binders: Map[Symbol, Shape],
    site: Symbol,
    visiting: Set[ClassSymbol] = Set.empty,
    nominal: Boolean = false,
    unread: Map[Symbol, Unread] = Map.empty,
    preceding: Boolean = false,
    written: Map[Symbol, (Type, ShapeEnv)] = Map.empty,
    applied: List[(TypeParamRef, (Type, ShapeEnv))] = Nil,
    held: Set[Shape] = Set.empty,
    // The array elements whose runtime class the definition holds: an array of one is a value of
    // its environment.
    tagged: Set[Shape] = Set.empty,
    fixed: Map[Symbol, (Type, ShapeEnv)] = Map.empty,
    omitted: Set[Symbol] = Set.empty,
    tied: Boolean = false
) {

  /** A member of the value being read that a refinement sets (`this.T` in its class), as the type
    * it is set to and where that was written.
    */
  object Set {

    def unapply(tpe: Type)(using Context): Option[(Type, ShapeEnv)] = tpe match {
      case ref: TypeRef if fixed.nonEmpty && ref.prefix.isInstanceOf[ThisType] =>
        ref.optSymbol
          .flatMap(fixed.get)
          .map((alias, at) => (alias, at.copy(visiting = visiting)))
      case _ => None
    }

  }

  /** The argument a written type lambda's parameter is applied to, with where it was applied. */
  def argument(ref: TypeParamRef): Option[(Type, ShapeEnv)] =
    applied.collectFirst {
      case (own, at) if (own.binder eq ref.binder) && own.paramNum == ref.paramNum => at
    }

  /** Whether a type parameter is one of the environment's, read or not. */
  def binds(parameter: Symbol): Boolean =
    binders.contains(parameter) || unread.contains(parameter)

  /** The environment with the binders of `outer`, a site that wrote a type read here, beside its
    * own; none where one symbol is bound differently at the two sites.
    */
  def under(outer: ShapeEnv): Option[ShapeEnv] =
    Option.when(clash(outer).isEmpty)(beside(outer, outer, this))

  /** The environment with the binders of `outer`, the site that wrote a match type's scrutinee,
    * taking the place of its own where the two bind a symbol apart that the match's cases do not
    * name (a class named again in its own argument, at another one).
    */
  def apart(outer: ShapeEnv, matched: MatchType)(using Context): Option[ShapeEnv] = {
    val apart = clash(outer)
    val named = matched.cases.exists { c =>
      (c.pattern :: c.result :: Nil).exists(World.mentions(_, apart))
    }
    Option.unless(named)(beside(outer, this, outer))
  }

  // The symbols the two sites bind apart.
  private def clash(outer: ShapeEnv): Set[Symbol] = outer.binders.collect {
    case (symbol, meaning) if binders.get(symbol).exists(_ != meaning) => symbol
  }.toSet

  // This environment with the binders of `outer`'s site too, `last`'s where the two differ.
  private def beside(outer: ShapeEnv, first: ShapeEnv, last: ShapeEnv) = copy(
    binders = first.binders ++ last.binders,
    unread = first.unread ++ last.unread,
    applied = outer.applied ++ applied,
    held = outer.held ++ held
  )

  /** The environment of `outer`, a site that wrote a type lambda, where each of the lambda's
    * parameters is the argument `applied` here: a reading of its body at the site that wrote it.
    */
  def within(outer: ShapeEnv, lambda: TypeLambda, arguments: List[Type]): ShapeEnv =
    copy(
      binders = outer.binders,
      unread = outer.unread,
      written = outer.written,
      held = outer.held,
      applied = lambda.paramRefs.zip(arguments.map(_ -> this)) ++ outer.applied
    )

  /** What a type parameter of the environment stands for, or why it is not read. */
  def binding(parameter: Symbol): Either[Unread, Shape] =
    Unread.settled(unread.get(parameter).toLeft(binders(parameter)))

}

private[compiled] object ShapeEnv {

  /** An environment of type parameters each read or not (`Shapes.binder`). */
  def of(read: Iterable[(Symbol, Either[Unread, Shape])], site: Symbol): ShapeEnv =
    ShapeEnv(
      read.collect { case (symbol, Right(shape)) => symbol -> shape }.toMap,
      site,
      unread = read.collect { case (symbol, Left(why)) => symbol -> why }.toMap,
      // Each instance's type members, where two instances hold one declaration (`holding`).
      held = read.collect { case (_: TypeMemberSymbol, Right(shape)) => shape }.toSet
    )

}
