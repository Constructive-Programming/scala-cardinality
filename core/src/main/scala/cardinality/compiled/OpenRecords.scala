package cardinality.compiled

import cardinality.capacity.Definition.Unbound
import cardinality.capacity.{EffectiveOmega, UnitSize}
import cardinality.types.Traversals
import tastyquery.Contexts.Context
import tastyquery.Names.TermName
import tastyquery.Symbols.*
import tastyquery.Types.*

/** An open class or trait as a stored value (v1.md §2, closed world): a value is observed through
  * its members, and the members a subclass supplies are the only ones that vary across values. So
  * it holds any tuple of them, as the method side reads a capability record (`Receivers.record`):
  * an abstract member, a public field of its constructor, or a concrete one a supplied template
  * overrides, each worth its result raised to the product of its parameters. A concrete member
  * nothing overrides is final code computed from the others, and adds nothing.
  *
  * Not read yet, each a reason of the row under `TastyFrontEnd.Uncovered`, as the stored side's own
  * gaps are: a parent the reading does not take, a self type, state a constructor holds that is no
  * public field of the class itself (a plain parameter, or one of a parent), an abstract type
  * member no refinement fixes (each value picks its own: `∃X`), a hidden member something shows
  * (`HiddenMembers`), an inline or polymorphic member, overriders the classes read do not settle,
  * and parts of an intersection that declare a member apart. The model counts each of them; the
  * reading does not take it yet.
  *
  * The open templates of an intersection (`World.meet`) are read the same way at once (owner ruling
  * 2026-12-21, register D44): a new body may implement them all, so a value is any tuple of the
  * members of all of them, a member they share counted once (`merged`). What keeps one from being
  * read keeps the intersection from being read, for the same reason.
  */
final private[compiled] class OpenRecords(world: World)(using Context) {
  import OpenRecords.*

  /** What a value of the parts holds, one class or the open templates of an intersection: the
    * product of their varying members, each once (`merged`), each read by `read` where it is
    * written (its owner) with the abstract type members a refinement fixes (`fixed`, by name)
    * bound, a method as its result raised to its parameters. What the reading does not take yet is
    * a reason.
    */
  def held(parts: List[Part], fixed: Map[String, Held] = Map.empty)(
      read: (Type, Symbol, Map[Symbol, Held]) => Either[String, Held]
  ): Either[String, Held] = {
    val bound: Map[Symbol, Held] = parts
      .flatMap((_, c) => World.members(c))
      .collect {
        case t: TypeMemberSymbol if fixed.contains(t.name.toString) => t -> fixed(t.name.toString)
      }
      .toMap
    merged(parts, fixed.keySet).flatMap(monomorphic(parts, _)) match {
      case Left(why) =>
        Right(Held(EffectiveOmega, List(Unbound.Refusal(s"${TastyFrontEnd.Uncovered}: $why"))))
      case Right(varied) =>
        Traversals
          .sequence(varied.flatMap(_._1).map(m => space(m, read(_, m.symbol.owner, bound))))
          .map(Algebra.product)
    }
  }

  // The varying members, where none takes type parameters of its own: what one is worth as a stored
  // value is not read yet.
  private def monomorphic(parts: List[Part], varied: List[Split]) =
    varied
      .zip(parts)
      .collectFirst(Function.unlift {
        case ((own, _), (_, c)) =>
          own
            .find(_.inside.binders.nonEmpty)
            .map(m => s"open class with a polymorphic member: ${c.name}.${m.name}")
      })
      .toLeft(varied)

  /** For each open template of an intersection, the varying members it shares with another: those
    * no earlier part holds, and those one does, which the method side takes out of the part's
    * record (`Relations.intersection`), since the product of the records would count them twice. A
    * `Left` is what keeps a part or the merge from being read (`merged`), never the model's
    * refusal.
    */
  def shared(parts: List[Part]): Either[String, List[Split]] =
    merged(parts, Set.empty).map { read =>
      val names = read.flatMap(_._2).map(_.name).toSet
      read.map((own, again) => (own.filter(m => names(m.name)), again))
    }

  // The varying members of each part: those no earlier part holds, and those the value holds
  // elsewhere, in an earlier part or as code (`meet`). Any two parts are compared.
  private def merged(parts: List[Part], fixed: Set[String]): Either[String, List[Split]] =
    Traversals.sequence(parts.map(members(_, fixed, parts.map(_._2)))).flatMap { views =>
      val pairs = views.zipWithIndex.combinations(2).toList.flatMap { pair =>
        val List((left, i), (right, j)) = pair: @unchecked
        val named = right.seen.groupBy(_.name)
        for {
          a <- left.seen
          b <- named.getOrElse(a.name, Nil)
        } yield meet(Seen(left, a), Seen(right, b)).map(_.map {
          case Side.Left  => i -> a
          case Side.Right => j -> b
        })
      }
      Traversals.sequence(pairs).map { met =>
        val elsewhere = met.flatten.toSet
        views.zipWithIndex.map { (view, i) =>
          view.varying.partition(m => !elsewhere(i -> m.symbol))
        }
      }
    }

  private enum Side { case Left, Right }

  // The side of two members of one name that holds nothing of its own in a value of both, if any: a
  // member that varies on one side is held where the other side's is the value's. One that nothing
  // overrides on that other side is the same code in every value, so it varies nowhere. A `Left`
  // where a value of both would have to override code, or where the two are not told.
  private def meet(a: Seen, b: Seen): Either[String, Option[Side]] =
    one(a, b) match {
      case Some(as) if b.varies && as(Side.Left)                 => Right(Some(Side.Right))
      case Some(as) if a.varies && as(Side.Right)                => Right(Some(Side.Left))
      case Some(as) if as.isEmpty || List(a, b).exists(_.varies) =>
        Left(s"an intersection whose parts declare a member apart: ${a.m.name}")
      case _ => Right(None)
    }

  // The sides whose member two of one name are in a value of both, where they are one member: none
  // where that is not told. `None` where they are two overloads.
  private def one(a: Seen, b: Seen): Option[Set[Side]] =
    if (a.m == b.m || a.settles(b)) Some(Side.values.toSet)
    else
      a.signature.zip(b.signature).map((x, y) => x -> over(y, x)) match {
        case Some((x, y)) if !sameInputs(x, y) =>
          Option.when(a.m.signedName == b.m.signedName)(Set.empty)
        case Some((x, y)) if x.parameters.isEmpty == y.parameters.isEmpty =>
          Some(
            Set(Side.Left).filter(_ => a.standsFor(b) && x.result.isSubType(y.result)) ++
              Set(Side.Right).filter(_ => b.standsFor(a) && y.result.isSubType(x.result))
          )
        case _ => Some(Set.empty)
      }

  // A member of a part, as an intersection meets it with another part's.
  final private case class Seen(view: View, m: TermSymbol) {
    def varies: Boolean = view.varying.exists(_.symbol == m)

    def signature: Option[Signature] =
      OpenRecords.this.signature(view.part._2, m, view.part._1).toOption

    // Whether neither varies and one overrides the other: code, whatever they take.
    def settles(other: Seen): Boolean =
      !varies && !other.varies && (extending(other) || other.extending(this))

    // Whether a value with both members may have this one for the other: it overrides or implements
    // it, or some class of the program overrides each.
    def standsFor(other: Seen): Boolean =
      Receivers.abstractLike(other.m) || extending(other) || varies && other.varies

    private def extending(other: Seen): Boolean =
      m.owner.asClass.isSubClass(other.m.owner.asClass)

  }

  // Whether two members, the second over the type parameters of the first, take the same: type
  // parameters of the same bounds, and the same parameters.
  private def sameInputs(a: Signature, b: Signature): Boolean =
    bounds(a, a).size == bounds(b, a).size && a.inputs.sizeIs == b.inputs.size &&
      bounds(a, a).lazyZip(bounds(b, a)).forall { (x, y) =>
        x.low.isSameType(y.low) && x.high.isSameType(y.high)
      } && a.inputs.lazyZip(b.inputs).forall(_.isSameType(_))

  // The bounds a signature's type parameters declare, over those of `a` where it has as many.
  private def bounds(s: Signature, a: Signature): List[TypeBounds] =
    s.binders.toList.flatMap { q =>
      a.binders
        .filter(_.paramNames.sizeIs == q.paramNames.size)
        .fold(q.paramTypeBounds)(p => q.instantiateParamTypeBounds(p.paramRefs))
    }

  // A signature over the type parameters of another that has as many.
  private def over(b: Signature, a: Signature): Signature =
    a.binders
      .zip(b.binders)
      .filter((p, q) => p.paramNames.sizeIs == q.paramNames.size)
      .flatMap((p, q) => clauses(q.instantiate(p.paramRefs))(_ => None))
      .fold(b)(_.copy(binders = b.binders))

  // A member's space: a value's type, or a method's result raised to its parameters. A result of one
  // value is one whatever the parameters are.
  private def space(m: Member, at: Type => Either[String, Held]): Either[String, Held] =
    at(m.inside.result).flatMap { result =>
      if (m.inside.parameters.isEmpty || result == Held(UnitSize)) Right(result)
      else
        Traversals
          .sequence(m.inside.inputs.map(at))
          .map(parameters => Algebra.arrow(result, Algebra.product(parameters).domain))
    }

  /** The open class a chain of refinements names, its arguments, and the type members it sets to a
    * type (`Optic[…] { type X = Xo }`): a class of the module, or one of a dependency read by its
    * declaration outside a value row, as `Stored` reads a class reference.
    */
  def refined(
      refined: RefinedType,
      value: Boolean
  ): Option[(ClassSymbol, List[TypeOrWildcard], Map[String, Type])] =
    chain(refined, Map.empty) match {
      case (World.Named(ref, arguments), fixed) if fixed.nonEmpty =>
        ref.optSymbol.collect {
          case c: ClassSymbol if readable(c, arguments.size, value) => (c, arguments, fixed)
        }
      case _ => None
    }

  private def chain(tpe: Type, fixed: Map[String, Type]): (Type, Map[String, Type]) = tpe match {
    case r: TypeRefinement =>
      r.refinedBounds match {
        case TypeAlias(alias) => chain(r.parent, Map(r.refinedName.toString -> alias) ++ fixed)
        case _                => chain(r.parent, fixed)
      }
    case r: RefinedType => chain(r.parent, fixed)
    case other          => (other, fixed)
  }

  private def readable(c: ClassSymbol, arity: Int, value: Boolean): Boolean =
    c.isAbstractClass && !c.isEnum && !Shapes.isFamily(c) && c.typeParams.sizeIs == arity &&
      world.library(c).isEmpty && (world.ofModule(c) || world.readByDeclaration(c) && !value)

  // A part, its members that observe a value, and those of them that vary, read.
  final private case class View(part: Part, seen: List[TermSymbol], varying: List[Member])

  // The members of a class that observe a value, and those of them that vary, read. The laws of a
  // traversal or fold any of the `parts` has are laws of a value of all.
  private def members(
      part: Part,
      fixed: Set[String],
      parts: List[ClassSymbol]
  ): Either[String, View] = {
    val c = part._2
    val line = c :: World.ancestors(c)
    def refused(left: Boolean, what: => String) =
      Either.cond(!left, (), s"open class $what: ${c.displayFullName}")
    for {
      _ <- refused(
        line.exists(k => !world.ofModule(k) && !world.readByDeclaration(k)),
        "with a parent not read"
      )
      _ <- refused(!World.ownSelf(c), "with a self type")
      _ <- refused(
        line.tail.exists(_.tree.forall(t => Shapes.parameters(t.rhs.constr).nonEmpty)) ||
          c.tree.forall(t => Shapes.parameters(t.rhs.constr).exists(p => field(c, p.name).isEmpty)),
        "with constructor parameters"
      )
      _ <- World
        .members(c)
        .collectFirst {
          case t: TypeMemberSymbol if abstractType(c, t) && !fixed(t.name.toString) => t.name
        }
        .map(name => s"open class with an abstract type member: ${c.name}.$name")
        .toLeft(())
      seen = terms(c)
      free = seen.filterNot(m => parts.exists(world.traversed(_, m)))
      varying <- Traversals.sequence(free.map(varies(c, _)))
      read <- Traversals.sequence(varying.flatten.map { m =>
        signature(c, m, c.thisType).map(Member(m, _))
      })
    } yield View(part, seen, read)
  }

  // The public field a constructor parameter of a class is, if it is one.
  private def field(c: ClassSymbol, name: TermName): Option[TermSymbol] =
    c.getDecl(name).collect { case f: TermSymbol if f.isParamAccessor && f.isPublic => f }

  // A member a subclass supplies: an abstract one, a public field of the constructor it calls, or a
  // concrete one a supplied template overrides.
  private def varies(c: ClassSymbol, m: TermSymbol): Either[String, Option[TermSymbol]] =
    world.overriding(c, m) match {
      case _ if m.isAbstractMember || Receivers.deferred(m) => Right(Some(m))
      case _ if m.owner == c && m.isParamAccessor           => Right(Some(m))
      case ClosedProgram.Overriding.Supplied                => Right(Some(m))
      case ClosedProgram.Overriding.No                      => Right(None)
      case ClosedProgram.Overriding.Unknown                 =>
        Left(s"open class whose overriders are not read: ${c.displayFullName}.${m.name}")
    }

  // The term members of the class and its ancestors as the class sees them, each once, that
  // observe a value: no constructor, synthetic member, setter (a `var` is read as a `val`), `super`
  // accessor, object or member every value has.
  private def terms(c: ClassSymbol): List[TermSymbol] =
    World
      .members(c)
      .collect { case m: TermSymbol => Receivers.resolved(m, c) }
      .collect { case m: TermSymbol => m }
      .distinct
      .filter { m =>
        !m.isPrivate && !World.isConstructor(m) && !m.isModuleVal && !Receivers.accessor(m) &&
        Receivers.observes(m) && !unshown(c, m)
      }

  // Whether no code outside the class's line may select a member, and nothing it may shows it.
  private def unshown(c: ClassSymbol, m: TermSymbol): Boolean =
    world.hidden.quiet(c, m)(d => varies(c, d).exists(_.nonEmpty))

  // A type member no alias in the class's line fixes.
  private def abstractType(c: ClassSymbol, t: TypeMemberSymbol): Boolean =
    Receivers.resolved(t, c) match {
      case seen: TypeMemberSymbol =>
        seen.typeDef.isInstanceOf[TypeMemberDefinition.AbstractType]
      case _ => false
    }

  // A member's signature as `as`, the class's own type or one that names it, sees it.
  private def signature(c: ClassSymbol, m: TermSymbol, as: Type): Either[String, Signature] = {
    val name = s"${c.name}.${m.name}"
    if (!m.isPublic) Left(s"open class with a member hidden at a use site: $name")
    else if (m.isInline) Left(s"open class with an inline member: $name")
    else
      (m.typeAsSeenFrom(as) match {
        case value: Type    => Some(Signature(None, value))
        case poly: PolyType => clauses(poly.resultType)(_ => None).map(_.copy(binders = Some(poly)))
        case methodic       => clauses(methodic)(_ => None)
      }).toRight(s"open class with a member of two type parameter clauses: $name")
  }

}

private[compiled] object OpenRecords {

  /** An open template and the type that names it: the part of an intersection written, or `this`.
    */
  type Part = (Type, ClassSymbol)

  /** Varying members of a part: those no earlier part holds, and those one does. */
  type Split = (List[Member], List[Member])

  /** A member's parameters (none for a value) and its result, over type parameters of its own. */
  final case class Signature(
      parameters: Option[List[Type]],
      result: Type,
      binders: Option[PolyType] = None
  ) {
    def inputs: List[Type] = parameters.toList.flatten
  }

  /** A member that varies, as its class sees it. */
  final case class Member(symbol: TermSymbol, inside: Signature) {
    def name: String = symbol.name.toString
  }

  /** A method's parameters, all clauses in order after those `read`, and its result, a clause of
    * type parameters read as `applied` says; none where it does not.
    */
  def clauses(tpe: TypeOrMethodic, read: List[Type] = Nil)(
      applied: PolyType => Option[TypeOrMethodic]
  ): Option[Signature] = tpe match {
    case method: MethodType => clauses(method.resultType, read ++ method.paramTypes)(applied)
    case poly: PolyType     => applied(poly).flatMap(clauses(_, read)(applied))
    case result: Type       => Some(Signature(Some(read), result))
  }

}
