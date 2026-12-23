package cardinality.compiled

import cardinality.capacity.Definition.Unbound
import cardinality.capacity.EffectiveOmega
import cardinality.types.Traversals
import tastyquery.Contexts.Context
import tastyquery.Symbols.*
import tastyquery.Types.*

/** An open class or trait as a stored value (v1.md §2, closed world): a value is observed through
  * its members, and the members a subclass supplies are the only ones that vary across values. So
  * it holds any tuple of them, as the method side reads a capability record (`Receivers.record`):
  * an abstract member, or a concrete one a supplied template overrides, each worth its result
  * raised to the product of its parameters. A concrete member nothing overrides is final code
  * computed from the others, and adds nothing.
  *
  * Not read yet, each a reason of the row under `TastyFrontEnd.Uncovered`, as the stored side's own
  * gaps are: a parent the reading does not take, a self type, state a constructor holds (a trait's
  * or an abstract class's parameters), an abstract type member no refinement fixes (each value
  * picks its own: `∃X`), a member hidden at a use site, an inline or polymorphic member, overriders
  * the classes read do not settle, and parts of an intersection that declare a member apart. The
  * model counts each of them; the reading does not take it yet.
  *
  * The open templates of an intersection (`World.meet`) are read the same way at once (owner ruling
  * 2026-12-21, register D44): a new body may implement them all, so a value is any tuple of the
  * members of all of them, a member they share counted once (`merged`). What keeps one from being
  * read keeps the intersection from being read, for the same reason.
  */
private[compiled] object OpenRecords {

  /** An open template and the type that names it: the part of an intersection written, or `this`.
    */
  type Part = (Type, ClassSymbol)

  /** Varying members of a part: those no earlier part holds, and those one does. */
  type Split = (List[Member], List[Member])

  /** What a value of the parts holds, one class or the open templates of an intersection: the
    * product of their varying members, each once (`merged`), each read by `read` where it is
    * written (its owner) with the abstract type members a refinement fixes (`fixed`, by name)
    * bound, a method as its result raised to its parameters. What the reading does not take yet is
    * a reason.
    */
  def held(world: World, parts: List[Part], fixed: Map[String, Held] = Map.empty)(
      read: (Type, Symbol, Map[Symbol, Held]) => Either[String, Held]
  )(using Context): Either[String, Held] = {
    val bound: Map[Symbol, Held] = parts
      .flatMap((_, c) => c :: World.ancestors(c))
      .flatMap(_.declarations)
      .collect {
        case t: TypeMemberSymbol if fixed.contains(t.name.toString) => t -> fixed(t.name.toString)
      }
      .toMap
    merged(world, parts, fixed.keySet) match {
      case Left(why) =>
        Right(Held(EffectiveOmega, List(Unbound.Refusal(s"${TastyFrontEnd.Uncovered}: $why"))))
      case Right(varied) =>
        Traversals
          .sequence(varied.flatMap(_._1).map(m => space(m, read(_, m.symbol.owner, bound))))
          .map(Algebra.product)
    }
  }

  /** For each open template of an intersection, the varying members it shares with another: those
    * no earlier part holds, and those one does, which the method side takes out of the part's
    * record (`Relations.intersection`), since the product of the records would count them twice. A
    * `Left` is what keeps a part or the merge from being read (`merged`), never the model's
    * refusal.
    */
  def shared(world: World, parts: List[Part])(using
      Context
  ): Either[String, List[Split]] =
    merged(world, parts, Set.empty).map { read =>
      val names = read.flatMap(_._2).map(_.name).toSet
      read.map((own, again) => (own.filter(m => names(m.name)), again))
    }

  // The varying members of each part: those no earlier part holds, and those one does. A name that
  // is a member of several parts is one member where each has one of that name, varying, of one
  // signature as the part written sees it (a member a common parent declares, or two abstract ones
  // alike), and none where none varies and they see the same members; any other is a reason.
  private def merged(world: World, parts: List[Part], fixed: Set[String])(using
      Context
  ): Either[String, List[Split]] =
    Traversals.sequence(parts.map(members(world, _, fixed))).flatMap { read =>
      val names = read.flatMap(_._1.map(_.name.toString).distinct)
      def named(name: String) = read.map { (seen, varying) =>
        (seen.filter(_.name.toString == name), varying.filter(_.name == name))
      }
      val apart = names.diff(names.distinct).distinct.map { name =>
        val (seen, varying) = named(name).filter(_._1.nonEmpty).unzip
        Either.cond(
          varying.forall(_.isEmpty) && seen.map(_.toSet).distinct.sizeIs == 1 ||
            seen.forall(_.sizeIs == 1) && once(varying),
          (),
          s"an intersection whose parts declare a member apart: $name"
        )
      }
      Traversals.sequence(apart).map { _ =>
        val varied = read.map(_._2)
        varied.zipWithIndex.map { (own, i) =>
          val before = varied.take(i).flatten.map(_.name).toSet
          own.partition(m => !before(m.name))
        }
      }
    }

  // Whether each class has one of the members, all of one signature.
  private def once(varying: List[List[Member]])(using Context): Boolean =
    varying.forall(_.sizeIs == 1) &&
      varying.flatten.map(_.written).forall(same(varying.head.head.written, _))

  // Whether two members are one signature: their parameters and their results the same types.
  private def same(a: Signature, b: Signature)(using Context): Boolean =
    a.result.isSameType(b.result) && a.parameters.map(_.size) == b.parameters.map(_.size) &&
      a.parameters.toList.flatten.lazyZip(b.parameters.toList.flatten).forall(_.isSameType(_))

  // A member's space: a value's type, or a method's result raised to its parameters.
  private def space(m: Member, at: Type => Either[String, Held]): Either[String, Held] =
    for {
      result <- at(m.inside.result)
      parameters <- Traversals.sequence(m.inside.parameters.toList.flatten.map(at))
    } yield
      if (m.inside.parameters.isEmpty) result
      else Algebra.arrow(result, Algebra.product(parameters).domain)

  /** The open class a chain of refinements names, its arguments, and the type members it sets to a
    * type (`Optic[…] { type X = Xo }`): a class of the module, or one of a dependency read by its
    * declaration outside a value row, as `Stored` reads a class reference.
    */
  def refined(world: World, refined: RefinedType, value: Boolean)(using
      Context
  ): Option[(ClassSymbol, List[TypeOrWildcard], Map[String, Type])] =
    chain(refined, Map.empty) match {
      case (World.Named(ref, arguments), fixed) if fixed.nonEmpty =>
        ref.optSymbol.collect {
          case c: ClassSymbol if readable(world, c, arguments.size, value) => (c, arguments, fixed)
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

  private def readable(world: World, c: ClassSymbol, arity: Int, value: Boolean): Boolean =
    c.isAbstractClass && !c.isEnum && !Shapes.isFamily(c) && c.typeParams.sizeIs == arity &&
      world.library(c).isEmpty && (world.ofModule(c) || world.readByDeclaration(c) && !value)

  /** A member's parameters (none for a value) and its result. */
  final case class Signature(parameters: Option[List[Type]], result: Type)

  /** A member that varies, as its class sees it and as the part written does. */
  final case class Member(symbol: TermSymbol, inside: Signature, written: Signature) {
    def name: String = symbol.name.toString
  }

  // The members of a class that observe a value, and those of them that vary, read.
  private def members(world: World, part: Part, fixed: Set[String])(using
      Context
  ): Either[String, (List[TermSymbol], List[Member])] = {
    val (as, c) = part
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
        line.exists(_.tree.forall(t => Shapes.parameters(t.rhs.constr).nonEmpty)),
        "with constructor parameters"
      )
      _ <- line
        .flatMap(_.declarations)
        .collectFirst {
          case t: TypeMemberSymbol if abstractType(c, t) && !fixed(t.name.toString) => t.name
        }
        .map(name => s"open class with an abstract type member: ${c.name}.$name")
        .toLeft(())
      seen = terms(line, c)
      varying <- Traversals.sequence(seen.map(varies(world, c, _)))
      read <- Traversals.sequence(varying.flatten.map { m =>
        for {
          inside <- signature(c, m, c.thisType)
          written <- signature(c, m, as)
        } yield Member(m, inside, written)
      })
    } yield (seen, read)
  }

  // A member a subclass supplies: an abstract one, or a concrete one a supplied template overrides.
  private def varies(world: World, c: ClassSymbol, m: TermSymbol)(using
      Context
  ): Either[String, Option[TermSymbol]] =
    world.overriding(c, m) match {
      case _ if m.isAbstractMember || Receivers.deferred(m) => Right(Some(m))
      case ClosedProgram.Overriding.Supplied                => Right(Some(m))
      case ClosedProgram.Overriding.No                      => Right(None)
      case ClosedProgram.Overriding.Unknown                 =>
        Left(s"open class whose overriders are not read: ${c.displayFullName}.${m.name}")
    }

  // The term members of the class and its ancestors as the class sees them, each once, that
  // observe a value: no constructor, synthetic member, setter (a `var` is read as a `val`), `super`
  // accessor, object or member every value has.
  private def terms(line: List[ClassSymbol], c: ClassSymbol)(using Context): List[TermSymbol] =
    line
      .flatMap(_.declarations)
      .collect { case m: TermSymbol => Receivers.resolved(m, c) }
      .collect { case m: TermSymbol => m }
      .distinct
      .filter { m =>
        !m.isPrivate && !m.isSynthetic && !World.isConstructor(m) && !m.isModuleVal &&
        !Receivers.accessor(m) && !m.name.toString.endsWith("_=") && !World.restates(m)
      }

  // A type member no alias in the class's line fixes.
  private def abstractType(c: ClassSymbol, t: TypeMemberSymbol)(using Context): Boolean =
    Receivers.resolved(t, c) match {
      case seen: TypeMemberSymbol =>
        seen.typeDef.isInstanceOf[TypeMemberDefinition.AbstractType]
      case _ => false
    }

  // A member's signature as `as`, the class's own type or one that names it, sees it.
  private def signature(c: ClassSymbol, m: TermSymbol, as: Type)(using
      Context
  ): Either[String, Signature] = {
    val name = s"${c.name}.${m.name}"
    def clauses(tpe: TypeOrMethodic, read: List[Type]): Either[String, Signature] = tpe match {
      case method: MethodType => clauses(method.resultType, read ++ method.paramTypes)
      case _: PolyType        => Left(s"open class with a polymorphic member: $name")
      case result: Type       => Right(Signature(Some(read), result))
    }
    if (!m.isPublic) Left(s"open class with a member hidden at a use site: $name")
    else if (m.isInline) Left(s"open class with an inline member: $name")
    else
      m.typeAsSeenFrom(as) match {
        case value: Type => Right(Signature(None, value))
        case methodic    => clauses(methodic, Nil)
      }
  }

}
