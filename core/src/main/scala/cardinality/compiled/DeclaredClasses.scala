package cardinality.compiled

import cardinality.analysis.inhabitation.Inhabitation.Shape
import cardinality.types.Traversals
import tastyquery.Contexts.{defn, Context}
import tastyquery.Modifiers.OpenLevel
import tastyquery.Names.TermName
import tastyquery.Symbols.*
import tastyquery.Trees.*

/** The classes the method side reads by their declaration (v1.md §2): those of the module, and of a
  * dependency with TASTy (`World.readByDeclaration`). An enum or a sealed family is the sum of its
  * cases (`Sums`), an enum's class case what it is in that sum, a trait or class of type members
  * alone one value, a plain case class the product of its fields, and any other a capability record
  * (`record`). `Shapes` reads the types their fields and members have.
  */
final private[compiled] class DeclaredClasses(
    world: World,
    shapes: Shapes,
    relations: Relations,
    expansions: Expansions,
    receivers: => Receivers
)(using Context) {
  import Shapes.Env
  import Unread.{Refused, Uncovered}
  import shapes.of

  private val sums = new Sums(world, this)
  private lazy val factories = new Factories(world)

  private val recursion =
    new RecursiveData(
      shapes.key,
      (c, arguments, env) => Shapes.tree(c).flatMap(byKind(_, arguments, env))
    )

  private lazy val observers = new Observers(of, factories.observed(_, _), world.overriding(_, _))

  /** What a class holds with its type parameters bound to `arguments`, read in `env`; `own` where
    * it is named as the instance around the site has it (`PathTypes.own`).
    */
  def declared(
      c: ClassSymbol,
      arguments: List[Shape],
      env: Env,
      own: Boolean = false
  ): Either[Unread, Shape] =
    Shapes.tree(c).flatMap { tree =>
      if (!World.inObjects(c) && !nestedReadable(tree, env, own))
        Left(Uncovered(s"a class nested in a class or a body: ${c.displayFullName}"))
      else if (env.tied) recursion.variable(c, arguments, env)
      else if (expansions.visiting(c, env)) expansions.recursive(c)
      else if (c.typeParams.sizeIs != arguments.size)
        Left(Uncovered(s"a type constructor: ${c.displayFullName}"))
      else
        recursion
          .space(c, arguments, env)
          .fold(expansions.once(c, arguments, env)(byKind(tree, arguments, _)))(Right(_))
    }

  private def byKind(tree: ClassDef, arguments: List[Shape], inside: Env) =
    if (World.isEnumClass(tree.symbol) || Shapes.isFamily(tree.symbol))
      sums.of(tree, arguments, inside)
    else if (tree.symbol.isEnum) sums.enumCase(tree, arguments, inside)
    else if (typesOnly(tree)) Right(Shape.Product(Nil))
    else if (plainCase(tree)) fields(tree, arguments, inside).map(Shape.Product(_))
    else record(tree, arguments, inside)

  // A member of a class nested in a class or a body may read what is around it. A class whose
  // members are types alone reads nothing of it, nor does a plain case class (its members are its
  // public fields) where no field's type names a symbol of a class around it or that class's
  // `this` (a type parameter, a type member, inherited or not, a path through the instance): such
  // a type means another thing on each instance around, which the class's prefix names. Named on
  // the instance around the site (`own`), such a type is what it is there, and what any member
  // reads of that instance the site holds already; a class inside a body may read a local value
  // the site does not see, so its members must still be its fields.
  private def nestedReadable(tree: ClassDef, env: Env, own: Boolean): Boolean = {
    val c = tree.symbol
    val held = own && World.owners(c.owner).forall(!_.isTerm)
    val plain = held || typesOnly(tree) || (plainCase(tree) && (own || namesNothingAround(tree)))
    plain && !classesAround(c).exists(unbuildable(_, env)) ||
    // Estimate: the class by itself (docs/plans/estimates.md).
    !cardinality.analysis.Estimates.refuses(
      s"a guess, a class nested in a class or a body read by itself: ${c.displayFullName}"
    )
  }

  private def namesNothingAround(tree: ClassDef): Boolean = {
    val classes = classesAround(tree.symbol)
    def around(symbol: Symbol) = {
      val chain = World.owners(symbol)
      !chain.contains(tree.symbol) && chain.exists(classes.contains)
    }
    Shapes
      .parameters(tree.rhs.constr)
      .forall(p => World.mentioned(p.tpt.toType, around).isEmpty)
  }

  private def classesAround(c: ClassSymbol): List[ClassSymbol] =
    World.owners(c.owner).collect { case k: ClassSymbol if !k.isModuleClass => k }

  // An instance of a nested class needs one of each class around it: one never built (D26),
  // written `final abstract`, or final with nothing the site may call to build it (rule B) leaves
  // it.
  private def unbuildable(k: ClassSymbol, env: Env): Boolean =
    finalAbstract(k) || world.unbuilt(k, Some(env.site)) || unconstructible(k, env)

  private def unconstructible(k: ClassSymbol, env: Env): Boolean =
    !k.isTrait && !k.isAbstractClass && !world.extended(k) && Shapes
      .tree(k)
      .forall(t =>
        !World.callable(t.rhs.constr.symbol, env.site) && factories.builders(t, env.site).isEmpty
      )

  // A capability record: a class or trait with members, named by a type (v1.md §2). A trait,
  // abstract class or class something extends is any implementation of the members a subclass
  // supplies: its value is the tuple of its fields, each a public one, and of what those members
  // supply, own or inherited (a concrete one something overrides varies across instances), read as
  // a receiver reads them (`Receivers.record`). A concrete class nothing extends is final,
  // and rule B reads it: where the site may call its primary constructor, its value is the tuple
  // of its fields, each one the site observes as itself (`exposed`), from which every member
  // computes; where it may not, it is one of what the site may call to build one (`Factories`). A
  // template whose construction always throws, or a class written `final abstract`, has no value
  // at all: the empty sum (register D26: no value is built). A member that may be the measured
  // definition on another receiver is refused (`Relations.clash`). Left for later steps, each
  // named: a sealed class, a self type narrower than the class, a field
  // the site does not observe as itself, a restricted constructor of a class something may extend,
  // a case class something extends, and what `Receivers.record` and `Factories` leave.
  def record(template: ClassDef, bound: List[Shape], env: Env): Either[Unread, Shape] = {
    val c = template.symbol
    // A template whose construction always throws, its own or an ancestor's of the module, or a
    // class written `final abstract`, has no value: the empty sum.
    if (finalAbstract(c) || world.unbuilt(c, Some(env.site))) Right(Shape.Sum(Nil))
    else
      for {
        _ <- recordRefusal(c, env)
        site <- Shapes.siteMember(env.site, c.displayFullName)
        // What a member of the value returns may be built after it, the receiver among them: only
        // the value itself is `preceding`.
        read = bind(template, bound, env).copy(preceding = false)
        shape <- recordAt(template, site, read)
      } yield shape
  }

  private def recordRefusal(c: ClassSymbol, env: Env): Either[Unread, Unit] = {
    val refused = Shapes.unread(c.displayFullName)
    for {
      _ <- refused(
        // A family is read here only where its instances are all anonymous (`Sums`).
        c.openLevel == OpenLevel.Sealed && !world.closedClass(c) && !Shapes.isFamily(c),
        "of a sealed class"
      )
      _ <- refused(!World.ownSelf(c), "with a self type")
      _ <- clashRefusal(c, env)
      // A concrete case class open to extension (closed world: a supplied subclass): not read
      // yet.
      _ <- refused(
        c.isCaseClass && !c.isAbstractClass && !world.closedClass(c),
        "of a case class something extends"
      )
      // A subclass that is never built has no instance (D26), so what it overrides does not vary
      // across the instances of the class, trait or abstract class: not read yet.
      _ <- refused(
        !world.closedClass(c) && world.unbuiltBelow(c),
        "of a class something extends that is never built"
      )
    } yield ()
  }

  private def clashRefusal(c: ClassSymbol, env: Env): Either[Unread, Unit] = {
    val member = s"${c.displayFullName}.${env.site.name}"
    Either.cond(
      !relations.clash(c, env) || !Fallbacks.clash(member),
      (),
      Refused(
        s"capability record member may be the measured declaration on its receiver: $member"
      )
    )
  }

  // The record read from the measured member `site`.
  private def recordAt(template: ClassDef, site: TermSymbol, read: Env): Either[Unread, Shape] = {
    val (c, name) = (template.symbol, template.symbol.displayFullName)
    val refused = Shapes.unread(name)
    val public = World.callable(template.rhs.constr.symbol, site)
    for {
      _ <- refused(!world.closedClass(c) && !public, "with a restricted constructor")
      _ <- refused(public && hidden(template, site, read), Shapes.NoField)
      // A final class no constructor callable from the site builds is one of what the site may
      // call to build one, over the fields it observes (rule B).
      shape <-
        if (world.closedClass(c) && !public)
          factories.record(template, site, read, shapes)(receivers.record(template, site, read))
        else receivers.record(template, site, read)
    } yield shape
  }

  // Whether a constructor parameter is no public field, nor one the site observes as itself, nor one nothing there reads of a closed space, where no estimate reads the
  // public part alone (`Fallbacks`).
  private def hidden(template: ClassDef, site: TermSymbol, read: Env): Boolean = {
    val c = template.symbol
    val fieldNames = shown(template, site)
    val quiet = unread(template, site, read)
    !Shapes.parameters(template.rhs.constr).forall { p =>
      fieldNames(p.name) || observers.exposed(template, p.symbol, site, read) ||
      quiet.contains(p.name.toString)
    } && Fallbacks.noField(c.displayFullName)
  }

  /** Whether a class is a value class whose field something at the site reads: it is its field
    * (v1.md §2, register D54).
    */
  def wrapper(c: ClassSymbol, site: Symbol): Boolean =
    c.isSubClass(defn.AnyValClass) && c.tree.exists(factories.observed(_, site).nonEmpty)

  // The constructor parameters of a class that are fields the site may read.
  private def shown(template: ClassDef, site: TermSymbol): Set[TermName] =
    template.rhs.body.collect {
      case v: ValDef
          if v.symbol.isParamAccessor && (v.symbol.isPublic || World.observable(v.symbol, site)) =>
        v.name
    }.toSet

  /** The constructor parameters of a class that nothing at the site reads (`Factories.observed`),
    * by name, each whose space is closed: values that differ only there are not told apart, so each
    * is one value, whichever constructor builds the class, and one of an empty type is none, which
    * leaves the class no value (owner ruling 2026-12-21). A case class's first clause is none of
    * them: its public `_1`, `_2`, … and its extractor read it wherever the class is. Nor is one
    * passed to a parent's constructor, whose members may show it. Nor is any where the site is in
    * the class or its companion: TASTy pickles a `private` member read on `this` alone as an
    * explicit `private[this]` one, and a new body there may still select it on another value
    * (`World.selectable`).
    */
  def unread(template: ClassDef, site: Symbol, read: Env): Map[String, Shape] = {
    val c = template.symbol
    val around = World.owners(site).toSet
    if (around(c) || c.companionClass.exists(around)) Map.empty
    else {
      val seen = (cased(template) ++ factories.observed(template, site)).map(_.symbol).toSet
      Shapes
        .parameters(template.rhs.constr)
        .filter(p => !seen(p.symbol) && !factories.passed(template)(p))
        .flatMap(p =>
          of(p.tpt.toType, read).toOption.flatMap(_.space).map { space =>
            p.name.toString -> (if (space.isZero) Shape.Sum(Nil) else Shape.Product(Nil))
          }
        )
        .toMap
    }
  }

  // A case class's first clause.
  private def cased(template: ClassDef): List[ValDef] =
    if (template.symbol.isCaseClass)
      template.rhs.constr.paramLists.flatMap(_.left.toOption).headOption.toList.flatten
    else Nil

  /** What a class's constructor parameters hold, each one nothing at the site reads as one value.
    */
  def fields(tree: ClassDef, arguments: List[Shape], env: Env): Either[Unread, List[Shape]] = {
    val inside = bind(tree, arguments, env)
    val quiet = unread(tree, env.site, inside)
    Traversals.sequence(Shapes.parameters(tree.rhs.constr).map { p =>
      // A parameter nothing at the site reads is one value, or none (`unread`).
      quiet.get(p.name.toString).fold(of(p.tpt.toType, inside))(Right(_))
    })
  }

  /** What says that an argument a class is named with is another one, or a type (`Equalities`).
    */
  def equality(tree: ClassDef, arguments: List[Shape], env: Env)(
      same: Sums.Same
  ): Option[List[Shape]] = shapes.equalities.of(same._1, same._2, bind(tree, arguments, env))

  private def plainCase(tree: ClassDef): Boolean =
    tree.symbol.isCaseClass && !tree.symbol.isAbstractClass && bare(tree) &&
      tree.rhs.constr.paramLists.count(_.isLeft) == 1 &&
      tree.rhs.body.forall(plainMember)

  private def plainMember(member: Tree): Boolean = member match {
    case v: ValDef    => v.symbol.isParamAccessor && v.symbol.isPublic
    case d: DefDef    => d.symbol.isSynthetic || World.isConstructor(d.symbol)
    case _: TypeParam => true
    case _            => false
  }

  // A trait or plain class whose only members are types: no observation tells two of its values
  // apart, and it has a value where each abstract member can be given a type (one bound at most).
  private def typesOnly(tree: ClassDef): Boolean = {
    val c = tree.symbol
    c.openLevel != OpenLevel.Sealed && !c.isCaseClass && bare(tree) &&
    Shapes.parameters(tree.rhs.constr).isEmpty && World.ownSelf(c) && !finalAbstract(c) &&
    tree.rhs.body.forall(typeMember)
  }

  private def typeMember(member: Tree): Boolean = member match {
    case declared: TypeMember => givable(declared.symbol)
    case _: TypeParam         => true
    case _                    => false
  }

  // A class written `final abstract`.
  private def finalAbstract(c: ClassSymbol): Boolean = Shapes.isFinal(c) && c.isAbstractClass

  // A type member that can be given a type: an alias, or an abstract one with one bound at most.
  private def givable(member: TypeMemberSymbol): Boolean = member.typeDef match {
    case TypeMemberDefinition.AbstractType(bounds) =>
      bounds.low.isSameType(defn.NothingType) || bounds.high.isSameType(defn.AnyType)
    case _: TypeMemberDefinition.TypeAlias => true
    case _                                 => false
  }

  // `env` with a class's type parameters, and its constructor's copies of them, bound to
  // `arguments`.
  private def bind(tree: ClassDef, arguments: List[Shape], env: Env): Env = {
    val copies = Shapes.typeParameters(tree.rhs.constr)
    val bound = (copies.zip(arguments) ++ tree.symbol.typeParams.zip(arguments)).toMap
    env.copy(
      binders = env.binders ++ bound,
      written = env.written ++ Shapes.copied(copies, tree.symbol, env.written),
      unread = env.unread ++ Shapes.copied(copies, tree.symbol, env.unread)
    )
  }

  // A class written without a parent whose constructor is public.
  private def bare(tree: ClassDef): Boolean =
    Shapes.parentless(tree) && tree.rhs.constr.symbol.isPublic

}
