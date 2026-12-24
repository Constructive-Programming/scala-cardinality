package cardinality.compiled

import cardinality.analysis.inhabitation.Inhabitation.Shape
import cardinality.analysis.inhabitation.{Card, Natural}
import cardinality.types.Traversals
import tastyquery.Constants.Constant
import tastyquery.Contexts.{defn, Context}
import tastyquery.Modifiers.Variance
import tastyquery.Symbols.*
import tastyquery.Trees.*
import tastyquery.Types.*

/** The values a case clause is reached with: what its pattern matches, less what the clauses before
  * it took, as Scala 3's exhaustivity check reads patterns. A pattern is read where it is a
  * wildcard, a binder, a literal, an object, a type test, a case class's own extractor (a tuple's
  * and `::`'s among them) or an alternative of these; a type is split into its values where it is a
  * `Boolean`, an object, a case class nothing extends (its fields) or a sealed family or enum (its
  * cases). Anything else is not read (`None`): an extractor of the program's, a guard, a value
  * compared by equality.
  */
private[compiled] enum Space {

  /** Every value of a type. */
  case Whole(tpe: Type)

  /** One value: a literal or an object. */
  case Value(key: Constant | TermSymbol)

  /** Every value of a scalar type but some literals. */
  case Fewer(tpe: Type, removed: Set[Constant])

  /** A case class's values whose fields are in these spaces. */
  case Fields(tpe: Type, cls: ClassSymbol, fields: List[Space])

  /** Values in any of these spaces, which share none. */
  case Union(parts: List[Space])

}

final private[compiled] class Spaces(world: World)(using Context) {
  import Space.*

  private val Empty = Union(Nil)

  /** The values of `expected` a pattern matches, where it is read. */
  def of(pattern: PatternTree, expected: Type, rigid: Symbol => Boolean): Option[Space] =
    pattern match {
      case _: WildcardPattern  => Some(Whole(expected))
      case Bind(_, body, _)    => of(body, expected, rigid)
      case TypeTest(body, tpt) =>
        val at = Spaces.plain(tpt.toType)
        if (expected.isSubType(at)) of(body, expected, rigid)
        // Below `expected` as it is, or once the type equations it adds hold.
        else if (at.isSubType(expected) || met(at, expected, rigid).exact) of(body, at, rigid)
        // A test on a value of an abstract type, at a scalar: an `A` that is an `Int` is read as the
        // `A` it is, which is all a body may use it as beyond the literals it may write anyway.
        else
          Option.when(Spaces.bare(body) && Spaces.scalar(at))(Whole(expected))
      case ExprPattern(Literal(constant)) => Some(Value(constant))
      case ExprPattern(ref)               =>
        World.named(ref).flatMap(Spaces.singular).map(Value(_))
      case Unapply(fun, Nil, patterns) =>
        extracted(fun).flatMap { (tpe, cls) =>
          val types = fieldTypes(tpe, cls)
          Option
            .when(types.sizeIs == patterns.size)(
              patterns.zip(types).map((p, t) => of(p, Spaces.typed(p).getOrElse(t), rigid))
            )
            .flatMap(fields => Traversals.sequence(fields.map(_.toRight(()))).toOption)
            .map(Fields(tpe, cls, _))
        }
      case Alternative(trees) =>
        Traversals
          .sequence(trees.map(of(_, expected, rigid).toRight(())))
          .toOption
          .flatMap(
            _.foldLeft(Option(Empty: Space))((sofar, next) =>
              sofar.flatMap(s => minus(next, s).map(rest => union(List(s, rest))))
            )
          )
      case _ => None
    }

  /** The type equations a pattern adds where it matches values of `expected`, for the type
    * parameters `rigid` holds: an invariant argument of `expected`'s class that is one of them
    * equals the pattern's at that class (`PLens[Int, Int]` on `POp[A, A]`: `A` is `Int`). The
    * second part says whether the pattern adds an equation or a bound not read: a variant
    * argument's bound, or an argument that is no rigid parameter and differs.
    */
  def equations(pattern: PatternTree, expected: Type, rigid: Symbol => Boolean): Refinements =
    Spaces.unbound(pattern) match {
      case TypeTest(body, tpt) =>
        val at = Spaces.plain(tpt.toType)
        met(at, expected, rigid) ++ equations(body, at, rigid)
      case Unapply(fun, _, patterns) =>
        extracted(fun).fold(Refinements.None) { (tpe, cls) =>
          met(tpe, expected, rigid) ++ patterns
            .zip(fieldTypes(tpe, cls))
            .map(equations(_, _, rigid))
            .foldLeft(Refinements.None)(_ ++ _)
        }
      case Alternative(trees) =>
        trees.map(equations(_, expected, rigid)).foldLeft(Refinements.None)(_ ++ _)
      // An object's type, as an enum's value case's.
      case ExprPattern(ref) =>
        World
          .named(ref)
          .flatMap(Spaces.singular)
          .fold(Refinements.None)(t =>
            met(
              t.staticRef.widenTermRef match {
                case tpe: Type => tpe
                case _         => expected
              },
              expected,
              rigid
            )
          )
      case _ => Refinements.None
    }

  // What a pattern of type `at` says of `expected`'s arguments at `expected`'s class.
  private def met(at: Type, expected: Type, rigid: Symbol => Boolean): Refinements =
    if (at.isSubType(expected)) Refinements.None
    else
      (World.classNamed(expected), expected.dealias) match {
        case (Some(cls), applied: AppliedType) =>
          val arguments = applied.args
          at.baseType(cls) match {
            case Some(base: AppliedType) if base.args.sizeIs == arguments.size =>
              val own = base.args
              cls.typeParams
                .zip(arguments.zip(own))
                .map {
                  case (_, (e: Type, p: Type)) if e.isSameType(p) => Refinements.None
                  // A type the pattern binds (`List[?]`'s) is one it does not name: no relation.
                  case (_, (_, p: Type)) if Readings.rigid(p).exists(!rigid(_)) => Refinements.None
                  case (parameter, (e: Type, p: Type))                          =>
                    Readings
                      .rigid(e)
                      .filter(rigid)
                      .fold(Refinements.Unread)(binder =>
                        // The pattern's type is below `expected`: an invariant argument is equal, a
                        // covariant one below the parameter, a contravariant one above it.
                        parameter.variance match {
                          case Variance.Invariant => Refinements.None.copy(equal = Map(binder -> p))
                          case Variance.Covariant =>
                            Refinements.None.copy(lowered = Map(binder -> p))
                          case _ => Refinements.None.copy(raised = Map(binder -> p))
                        }
                      )
                  // A wildcard argument is some type the pattern does not name: no relation.
                  case _ => Refinements.None
                }
                .foldLeft(Refinements.None)(_ ++ _)
            case _ => Refinements.Unread
          }
        // A test on a value of an abstract type adds no equation (its value is of both types), nor
        // one at a class without arguments.
        case _ => Refinements.None
      }

  // The class a case class's own extractor is of, at the extractor's type arguments.
  private def extracted(fun: TermTree): Option[(Type, ClassSymbol)] = {
    val (extractor, arguments) = fun match {
      case TypeApply(inner, types) => (inner, types.map(_.toType))
      case other                   => (other, Nil)
    }
    for {
      unapply <- World.named(extractor).filter(m => m.name.toString == "unapply" && m.isSynthetic)
      c <- unapply.owner match {
        case module: ClassSymbol => module.companionClass.filter(_.isCaseClass)
        case _                   => None
      }
    } yield c.staticRef.appliedTo(arguments) -> c
  }

  // A case class's fields' types, as a value of `tpe` holds them.
  private def fieldTypes(tpe: Type, cls: ClassSymbol): List[Type] =
    fields(cls).map(_.typeAsSeenFrom(tpe)).collect { case t: Type => Spaces.plain(t) }

  // A case class's fields. A `var`'s setter is a parameter accessor too.
  private def fields(cls: ClassSymbol): List[TermSymbol] =
    cls.declarations.collect {
      case field: TermSymbol if field.isParamAccessor && !field.name.toString.endsWith("_=") =>
        field
    }

  /** Whether a space's values are read by their fields where the definition `site` is: rule B reads
    * a case class of the program whose constructor the site may not call, or with a field it may
    * not select, by what its public builders make, which its fields' types do not bound
    * (`Sums.accessRefusal`). The standard library's (`::`) keep the standard model's reading.
    */
  def fieldwise(space: Space, site: Symbol): Boolean = space match {
    case Fields(_, cls, parts) => built(cls, site) && parts.forall(fieldwise(_, site))
    case Union(parts)          => parts.forall(fieldwise(_, site))
    case _                     => true
  }

  // Whether the site may call a case class's constructor and observe each of its fields (rule B).
  private def built(cls: ClassSymbol, site: Symbol): Boolean =
    !world.shaped(cls) ||
      Shapes.tree(cls).exists(below => World.callable(below.rhs.constr.symbol, site)) &&
      fields(cls).forall(World.observable(_, site))

  /** The values a clause is reached with: its own pattern's, less the earlier clauses'. */
  def reached(own: Space, earlier: List[Space]): Option[Space] =
    earlier.foldLeft(Option(own))((sofar, taken) => sofar.flatMap(minus(_, taken)))

  /** Whether a space holds every value of a type. */
  def whole(space: Space, tpe: Type): Boolean = covers(space, Whole(tpe))

  /** The shape a space's values are, each type read by `read`: a literal or an object is one value,
    * a case class the product of its fields.
    */
  def shape[E](space: Space, read: Type => Either[E, Shape], unread: E): Either[E, Shape] =
    space match {
      case Whole(tpe)           => read(tpe)
      case Value(_)             => Right(Shape.Product(Nil))
      case Fields(_, _, fields) =>
        Traversals.sequence(fields.map(shape(_, read, unread))).map(Shape.Product(_))
      case Union(List(one)) => shape(one, read, unread)
      case Union(parts) => Traversals.sequence(parts.map(shape(_, read, unread))).map(Shape.Sum(_))
      case Fewer(tpe, removed) =>
        read(tpe).flatMap {
          case Shape.Ground(name, Card.Exact(Natural.Lit(size))) =>
            Right(Shape.Ground(name, Card.exact(size - removed.size)))
          case Shape.Ground(name, Card.Omega) => Right(Shape.Ground(name, Card.Omega))
          case _                              => Left(unread)
        }
    }

  // The values of a type, one space each, where the type splits into them.
  private def split(tpe: Type): Option[List[Space]] =
    if (tpe.isSameType(defn.BooleanType)) Some(List(Value(Constant(true)), Value(Constant(false))))
    else
      tpe.dealias match {
        case ref: TermRef =>
          ref.optSymbol.flatMap(Spaces.singular).map(t => List(Value(t)))
        case _ =>
          World.classNamed(tpe).flatMap { cls =>
            if (closedCase(cls))
              Some(List(Fields(tpe, cls, fieldTypes(tpe, cls).map(Whole(_)))))
            else if (cls.sealedChildren.nonEmpty && cls.isAbstractClass) cases(tpe, cls)
            else None
          }
      }

  // A case class nothing extends: its values are its fields'.
  private def closedCase(cls: ClassSymbol): Boolean =
    cls.isCaseClass && !cls.isAbstractClass && !world.extended(cls)

  // A sealed family's or enum's cases at the family's arguments. Where a subtype is under two of the
  // family's levels, each case is less what those before it hold, so that they share no value.
  private def cases(tpe: Type, cls: ClassSymbol): Option[List[Space]] = {
    val arguments = tpe.dealias match {
      case applied: AppliedType =>
        Traversals
          .sequence(applied.args.map {
            case t: Type => Right(t)
            case _       => Left(())
          })
          .toOption
      case _ => Some(Nil)
    }
    arguments.flatMap { args =>
      Traversals
        .sequence(Sums.ownCases(world, cls).map {
          case value: TermSymbol if value.isModuleVal || value.isEnumCase =>
            Right(List(Value(value)))
          case child: ClassSymbol =>
            Sums
              .carried(child, cls, args)
              .map(own => if (own.isEmpty) child.staticRef else child.staticRef.appliedTo(own))
              // A level that is not sealed is its cases here, and an open class by itself. A
              // concrete one's own values have no type apart from those of the classes below it.
              .flatMap(part =>
                if (!Sums.isOpenLevel(world, child)) Some(List(Whole(part)))
                else if (child.isAbstractClass) cases(part, child)
                else None
              )
              .toRight(())
          case _ => Left(())
        })
        .toOption
        .map(_.flatten)
        .flatMap { parts =>
          val reached = Sums.leaves(world, cls)
          if (reached.distinct == reached) Some(parts)
          else
            parts.foldLeft(Option(List.empty[Space]))((sofar, part) =>
              sofar.flatMap(kept => minus(part, Union(kept)).map(rest => kept :+ rest))
            )
        }
    }
  }

  // The type a space's values have, where it is one.
  private def typeOf(space: Space): Option[Type] = space match {
    case Whole(tpe)           => Some(tpe)
    case Fewer(tpe, _)        => Some(tpe)
    case Fields(tpe, _, _)    => Some(tpe)
    case Value(c: Constant)   => Some(ConstantType(c))
    case Value(t: TermSymbol) => Some(t.staticRef)
    case Union(_)             => None
  }

  private def union(parts: List[Space]): Space =
    parts.flatMap {
      case Union(inner) => inner
      case other        => List(other)
    } match {
      case List(one) => one
      case many      => Union(many)
    }

  private def empty(space: Space): Boolean = space match {
    case Union(parts)         => parts.forall(empty)
    case Fields(_, _, fields) => fields.exists(empty)
    case _                    => false
  }

  // Whether every value of `small` is one of `big`'s; false where that is not known.
  private def covers(big: Space, small: Space): Boolean = (big, small) match {
    case _ if empty(small)     => true
    case (_, Union(parts))     => parts.forall(covers(big, _))
    case (Whole(tpe), other)   => typeOf(other).exists(_.isSubType(tpe)) || splitCovers(big, other)
    case (Union(parts), other) => parts.exists(covers(_, other)) || splitCovers(big, other)
    case (Value(a), Value(b))  => a == b
    case (Fewer(tpe, removed), Value(c: Constant)) =>
      !removed(c) && ConstantType(c).isSubType(tpe)
    case (Fewer(tpe, removed), Fewer(other, gone)) => other.isSubType(tpe) && removed.subsetOf(gone)
    case (Fields(_, a, mine), Fields(_, b, theirs)) =>
      a == b && mine.zip(theirs).forall(covers(_, _))
    case (big, Whole(tpe)) => split(tpe).exists(parts => covers(big, Union(parts)))
    case _                 => false
  }

  // A whole type covers a space whose type splits into parts each of which it covers.
  private def splitCovers(big: Space, small: Space): Boolean = small match {
    case Whole(tpe) => split(tpe).exists(parts => parts.forall(covers(big, _)))
    case _          => false
  }

  // Whether no value is in both; false where that is not known.
  private def disjoint(a: Space, b: Space): Boolean = (a, b) match {
    case _ if empty(a) || empty(b)                  => true
    case (Union(parts), other)                      => parts.forall(disjoint(_, other))
    case (other, Union(parts))                      => parts.forall(disjoint(other, _))
    case (Value(x), Value(y))                       => x != y
    case (Value(c: Constant), Fewer(_, removed))    => removed(c)
    case (Fewer(_, removed), Value(c: Constant))    => removed(c)
    case (Fields(_, x, mine), Fields(_, y, theirs)) =>
      if (x == y) mine.zip(theirs).exists(disjoint(_, _)) else apart(x, y)
    case (Fields(_, x, _), Value(t: TermSymbol)) => t.moduleClass.forall(apart(x, _))
    case (Value(t: TermSymbol), Fields(_, x, _)) => t.moduleClass.forall(apart(x, _))
    case (Fields(_, _, _), Value(_: Constant))   => true
    case (Value(_: Constant), Fields(_, _, _))   => true
    case (Whole(tpe), other)                     =>
      split(tpe).fold(separate(tpe, other))(parts => disjoint(Union(parts), other))
    case (other, Whole(tpe)) =>
      split(tpe).fold(separate(tpe, other))(parts => disjoint(other, Union(parts)))
    case _ => false
  }

  // A trait or abstract class that is not sealed.
  private def open(tpe: Type): Boolean =
    World.classNamed(tpe).exists(c => c.isAbstractClass && c.sealedChildren.isEmpty && !c.isEnum)

  // Whether a type that does not split and a space are of two classes of the program that share no
  // instance.
  private def separate(tpe: Type, other: Space): Boolean = {
    val named = other match {
      case Value(t: TermSymbol) => t.moduleClass
      case _                    => typeOf(other).flatMap(World.classNamed)
    }
    World.classNamed(tpe).zip(named).exists { (x, y) =>
      world.readByDeclaration(x) && world.readByDeclaration(y) && apart(x, y)
    }
  }

  // Two classes share no instance: neither extends the other and one is a class nothing else
  // extends (the closed world).
  private def apart(x: ClassSymbol, y: ClassSymbol): Boolean =
    x != y && !x.isSubClass(y) && !y.isSubClass(x) &&
      (!x.isTrait && !world.extended(x) || !y.isTrait && !world.extended(y))

  /** The values of `a` that are not `b`'s, as spaces that share none; where it is read. */
  def minus(a: Space, b: Space): Option[Space] =
    if (covers(b, a)) Some(Empty)
    else if (disjoint(a, b)) Some(a)
    else
      (a, b) match {
        case (Union(parts), _) => each(parts)(minus(_, b)).map(union)
        case (_, Union(parts)) =>
          parts.foldLeft(Option(a))((sofar, part) => sofar.flatMap(minus(_, part)))
        case (Whole(tpe), _) => split(tpe).fold(unsplit(a, tpe, b))(p => minus(Union(p), b))
        case (Fewer(tpe, removed), Value(c: Constant)) => Some(Fewer(tpe, removed + c))
        case Spaces.Alike(tpe, x, mine, theirs)        =>
          // The values that differ first at field `i`: equal (both) before it, not `b`'s at it.
          Traversals
            .sequence(mine.indices.toList.map { i =>
              each(mine.take(i).zip(theirs))(intersect)
                .zip(minus(mine(i), theirs(i)))
                .map((before, at) => Fields(tpe, x, before ++ (at :: mine.drop(i + 1))))
                .toRight(())
            })
            .toOption
            .map(pieces => union(pieces.filterNot(empty)))
        case (_, Whole(tpe)) => split(tpe).flatMap(parts => minus(a, Union(parts)))
        case _               => None
      }

  // A whole type that does not split, less `b`: a scalar less literals, or an open abstract type,
  // which is any tuple of its members (v1.md §2): what one subtype's values leave holds every tuple
  // still, which an implementation of its own builds.
  private def unsplit(a: Space, tpe: Type, b: Space): Option[Space] = b match {
    case Value(c: Constant) if Spaces.scalar(tpe)             => Some(Fewer(tpe, Set(c)))
    case _ if open(tpe) && typeOf(b).exists(_.isSubType(tpe)) => Some(a)
    case _                                                    => None
  }

  // Each read, where every one is.
  private def each[A](items: List[A])(read: A => Option[Space]): Option[List[Space]] =
    Traversals.sequence(items.map(read(_).toRight(()))).toOption

  /** The values in both, where it is read. */
  def intersect(a: Space, b: Space): Option[Space] =
    if (covers(a, b)) Some(b)
    else if (covers(b, a)) Some(a)
    else if (disjoint(a, b)) Some(Empty)
    else
      (a, b) match {
        case (Union(parts), _) => each(parts)(intersect(_, b)).map(union)
        case (_, Union(_))     => intersect(b, a)
        case (Whole(tpe), _)   => split(tpe).flatMap(parts => intersect(Union(parts), b))
        case (_, Whole(_))     => intersect(b, a)
        case Spaces.Alike(tpe, x, mine, theirs) =>
          each(mine.zip(theirs))(intersect).map(Fields(tpe, x, _))
        case (Fewer(tpe, removed), Fewer(_, gone)) => Some(Fewer(tpe, removed ++ gone))
        case _                                     => None
      }

}

private[compiled] object Spaces {

  /** A type without the annotations a pattern writes on it (`@unchecked`). */
  def plain(tpe: Type)(using Context): Type = tpe match {
    case annotated: AnnotatedType => plain(annotated.typ)
    case applied: AppliedType     =>
      applied.tycon.appliedTo(applied.args.map {
        case t: Type => plain(t)
        case other   => other
      })
    case other => other
  }

  /** A pattern without the names it gives its value. */
  def unbound(pattern: PatternTree): PatternTree = pattern match {
    case Bind(_, body, _) => unbound(body)
    case other            => other
  }

  /** Two spaces of one case class: its type, the class and each one's fields. */
  object Alike {

    def unapply(pair: (Space, Space)): Option[(Type, ClassSymbol, List[Space], List[Space])] =
      pair match {
        case (Space.Fields(tpe, x, mine), Space.Fields(_, y, theirs)) if x == y =>
          Some((tpe, x, mine, theirs))
        case _ => None
      }

  }

  /** The object or enum value case a stable name is: itself, or the object a `val` of its singleton
    * type holds (`scala.Nil`, which is `immutable.Nil`).
    */
  def singular(term: TermSymbol)(using Context): Option[TermSymbol] =
    if (term.isModuleVal || term.isEnumCase) Some(term)
    else if (term.isStableMember)
      term.declaredType match {
        case ref: TermRef => ref.optSymbol.filter(t => t.isModuleVal || t.isEnumCase)
        case _            => None
      }
    else None

  /** The type the compiler gave a pattern that names or skips a value: a binder's, a wildcard's. */
  def typed(pattern: PatternTree)(using Context): Option[Type] = pattern match {
    case Bind(_, _, symbol)   => Some(symbol.declaredType).collect { case t: Type => plain(t) }
    case WildcardPattern(tpe) => Some(plain(tpe))
    case _                    => None
  }

  // A pattern that binds or matches anything: a wildcard, or a name for one.
  private def bare(pattern: PatternTree): Boolean = pattern match {
    case _: WildcardPattern => true
    case Bind(_, body, _)   => bare(body)
    case _                  => false
  }

  // A transparent scalar: its values are literals (`Int`, `String`, …).
  private def scalar(tpe: Type)(using Context): Boolean =
    World
      .classNamed(tpe)
      .exists(c =>
        Set(
          "scala.Byte",
          "scala.Short",
          "scala.Char",
          "scala.Int",
          "scala.Long",
          "scala.Float",
          "scala.Double",
          "java.lang.String"
        )(c.displayFullName)
      )

}

/** What patterns say of the type parameters a body holds rigid: each one a pattern equates with a
  * type, and whether one adds an equation or a bound that is not read (`Spaces.equations`).
  */
final private[compiled] case class Refinements(
    equal: Map[Symbol, Type],
    unread: Boolean,
    // The parameters a pattern bounds below (`A >: Boolean`) and above, by a type each.
    lowered: Map[Symbol, Type] = Map.empty,
    raised: Map[Symbol, Type] = Map.empty
) {

  /** Whether the pattern adds equations and they are all read, with no bound beside them. */
  def exact: Boolean = equal.nonEmpty && !unread && lowered.isEmpty && raised.isEmpty

  def ++(other: Refinements)(using Context): Refinements = {
    // A parameter given two types that differ, by one relation, is not read.
    def clash(mine: Map[Symbol, Type], theirs: Map[Symbol, Type]) =
      mine.exists((s, t) => theirs.get(s).exists(!_.isSameType(t)))
    Refinements(
      equal ++ other.equal,
      unread || other.unread || clash(equal, other.equal) || clash(lowered, other.lowered) ||
        clash(raised, other.raised),
      lowered ++ other.lowered,
      raised ++ other.raised
    )
  }

}

private[compiled] object Refinements {
  val None: Refinements = Refinements(Map.empty, unread = false)
  val Unread: Refinements = Refinements(Map.empty, unread = true)
}
