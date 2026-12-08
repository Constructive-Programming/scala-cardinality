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
  * Not read yet, each a reason of the row: a parent the reading does not take, a self type, state a
  * constructor holds (a trait's or an abstract class's parameters), an abstract type member (each
  * value picks its own: `∃X`), a member hidden at a use site, an inline or polymorphic member, and
  * overriders the classes read do not settle.
  */
private[compiled] object OpenRecords {

  /** What a value of the class holds: the product of its varying members, each read by `read` where
    * it is written (its owner), a method as its result raised to its parameters. What the reading
    * does not take yet is a reason.
    */
  def held(world: World, c: ClassSymbol)(read: (Type, Symbol) => Either[String, Held])(using
      Context
  ): Either[String, Held] =
    members(world, c) match {
      case Left(why)     => Right(Held(EffectiveOmega, List(Unbound.Refusal(why))))
      case Right(varied) =>
        Traversals
          .sequence(varied.map { m =>
            val at = read(_, m.symbol.owner)
            for {
              result <- at(m.result)
              parameters <- Traversals.sequence(m.parameters.toList.flatten.map(at))
            } yield
              if (m.parameters.isEmpty) result
              else Algebra.arrow(result, Algebra.product(parameters).domain)
          })
          .map(Algebra.product)
    }

  /** A member that varies, as the class sees it: its parameters (none for a value) and result. */
  final private case class Member(symbol: TermSymbol, parameters: Option[List[Type]], result: Type)

  private def members(world: World, c: ClassSymbol)(using Context): Either[String, List[Member]] = {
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
        .collectFirst { case t: TypeMemberSymbol if abstractType(c, t) => t.name }
        .map(name => s"open class with an abstract type member: ${c.name}.$name")
        .toLeft(())
      varying <- Traversals.sequence(terms(line, c).map { m =>
        world.overriding(c, m) match {
          case _ if m.isAbstractMember || Receivers.deferred(m) => Right(Some(m))
          case ClosedProgram.Overriding.Supplied                => Right(Some(m))
          case ClosedProgram.Overriding.No                      => Right(None)
          case ClosedProgram.Overriding.Unknown                 =>
            Left(s"open class whose overriders are not read: ${c.displayFullName}.${m.name}")
        }
      })
      read <- Traversals.sequence(varying.flatten.map(signature(c, _)))
    } yield read
  }

  // The term members of the class and its ancestors as the class sees them, each once, that
  // observe a value: no constructor, synthetic member, setter (a `var` is read as a `val`), `super`
  // accessor, object or member every value has.
  private def terms(line: List[ClassSymbol], c: ClassSymbol)(using Context): List[TermSymbol] =
    line
      .flatMap(_.declarations)
      .collect { case m: TermSymbol => m.overridingSymbol(c).getOrElse(m) }
      .distinct
      .filter { m =>
        !m.isPrivate && !m.isSynthetic && !World.isConstructor(m) && !m.isModuleVal &&
        !Receivers.accessor(m) && !m.name.toString.endsWith("_=") && !World.restates(m)
      }

  // A type member no alias in the class's line fixes.
  private def abstractType(c: ClassSymbol, t: TypeMemberSymbol)(using Context): Boolean =
    t.overridingSymbol(c).getOrElse(t) match {
      case seen: TypeMemberSymbol =>
        seen.typeDef.isInstanceOf[TypeMemberDefinition.AbstractType]
      case _ => false
    }

  private def signature(c: ClassSymbol, m: TermSymbol)(using Context): Either[String, Member] = {
    val name = s"${c.name}.${m.name}"
    def clauses(tpe: TypeOrMethodic, read: List[Type]): Either[String, Member] = tpe match {
      case method: MethodType => clauses(method.resultType, read ++ method.paramTypes)
      case _: PolyType        => Left(s"open class with a polymorphic member: $name")
      case result: Type       => Right(Member(m, Some(read), result))
    }
    if (!m.isPublic) Left(s"open class with a member hidden at a use site: $name")
    else if (m.isInline) Left(s"open class with an inline member: $name")
    else
      m.typeAsSeenFrom(c.thisType) match {
        case value: Type => Right(Member(m, None, value))
        case methodic    => clauses(methodic, Nil)
      }
  }

}
