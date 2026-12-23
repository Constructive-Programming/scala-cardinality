package cardinality.compiled

import cardinality.types.Traversals
import tastyquery.Contexts.Context
import tastyquery.Modifiers.Visibility
import tastyquery.Symbols.*
import tastyquery.Trees.*
import tastyquery.Types.*

/** The instance a member of a class with a self type narrower than the class runs on (v1.md §2):
  * `trait C[F[_]] { self: S[F] => }` is mixed only into an `S[F]`, so its members read what one
  * supplies.
  *
  *   - Where `S[F]` is itself a `C[F]`, the instance is an `S[F]`, and is read as `S`'s receiver.
  *   - Where the two are unrelated and share no member, it is a value of both: what each supplies.
  *   - A sealed family or an enum is the sum of its cases, each of which is an `S` already.
  *
  * Read where `S` is one class outside every instance, given the class's own type parameters, whose
  * abstract type members are none and whose constructor's parameters the class may read.
  */
private[compiled] object SelfTypes {

  /** The templates an instance is read by, and the parameter of the class each type parameter of
    * another of them stands for.
    */
  final case class Instance(templates: List[ClassDef], bound: List[(Symbol, Symbol)])

  /** The instance the members of `tree` run on; none where its self type is not read. */
  def instance(tree: ClassDef)(using Context): Option[Instance] = {
    val c = tree.symbol
    if (Receivers.split(c) || World.ownSelf(c)) Some(Instance(List(tree), Nil))
    // A class or a parent the classpath does not hold is not read.
    else scala.util.Try(narrower(tree)).toOption.flatten
  }

  private def narrower(tree: ClassDef)(using Context): Option[Instance] = {
    val c = tree.symbol
    for {
      self <- c.givenSelfType
      (s, arguments) <- named(self)
      template <- s.tree
      own <- Traversals.defined(arguments.map(parameter(c, _)))
      within = scala.util.Try(self.isSubType(c.appliedRefInsideThis)).getOrElse(false)
      if readable(tree, s, template) && (if (within) !typed(c) else apart(c, s))
    } yield Instance(
      if (within) List(template) else List(tree, template),
      s.typeParams.zip(own) ++ Shapes.typeParameters(template.rhs.constr).zip(own)
    )
  }

  private def named(self: Type)(using Context): Option[(ClassSymbol, List[TypeOrWildcard])] =
    PathTypes.follow(self) match {
      case World.Named(ref, arguments) =>
        ref.optSymbol.collect { case s: ClassSymbol => s -> arguments }
      case _ => None
    }

  // The type parameter of `c` an argument is.
  private def parameter(c: ClassSymbol, argument: TypeOrWildcard)(using Context): Option[Symbol] =
    (argument match {
      case ref: TypeRef              => Some(ref)
      case PathTypes.Eta(underlying) => Some(underlying)
      case _                         => None
    }).flatMap(ref => c.typeParams.find(p => ref.optSymbol.contains(p)))

  // Whether the state of an `s` is what the class's members see of it.
  private def readable(tree: ClassDef, s: ClassSymbol, template: ClassDef)(using Context) = {
    val c = tree.symbol
    val fields = members(s).filter(_.isParamAccessor)
    World.inObjects(s) && (World.ownSelf(s) || Receivers.split(s)) && !typed(s) &&
    Shapes.parameters(tree.rhs.constr).isEmpty &&
    Shapes.parameters(template.rhs.constr).forall(p => fields.exists(_.name == p.name)) &&
    members(s).filter(m => m.isParamAccessor || !hidden(m)).forall(seen(_, c))
  }

  // Whether a class that has a member as its self type's reads it.
  private def seen(member: TermSymbol, c: ClassSymbol)(using Context): Boolean =
    World.callable(member, c) || (member.visibility match {
      case Visibility.Protected | Visibility.ProtectedThis => true
      case _                                               => false
    })

  // A member no class but its own reads.
  private def hidden(member: TermSymbol): Boolean = member.visibility match {
    case Visibility.Private | Visibility.PrivateThis => true
    case _                                           => false
  }

  // Whether a class may be both: neither is closed to the other, and no member is one of each.
  private def apart(c: ClassSymbol, s: ClassSymbol)(using Context): Boolean = {
    def names(k: ClassSymbol) = declared(k).collect {
      case m: TermSymbol if !World.isConstructor(m) => m.name.toString
      case m: TypeMemberSymbol                      => m.name.toString
    }.toSet
    (c.isTrait || s.isTrait) && !Receivers.split(s) && !Shapes.isFinal(s) &&
    names(c).intersect(names(s)).isEmpty
  }

  private def declared(k: ClassSymbol)(using Context): List[Symbol] =
    (k :: World.ancestors(k)).flatMap(_.declarations)

  private def members(k: ClassSymbol)(using Context): List[TermSymbol] =
    declared(k).collect { case m: TermSymbol => m }

  // Whether a class has an abstract type member, which is each instance's own.
  private def typed(k: ClassSymbol)(using Context): Boolean =
    (k :: World.ancestors(k)).exists(a => Shapes.abstractType(a.declarations))

}
