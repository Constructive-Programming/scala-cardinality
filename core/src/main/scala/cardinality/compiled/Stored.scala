package cardinality.compiled

import cardinality.analysis.{Estimates, StdlibModel}
import cardinality.capacity.*
import cardinality.capacity.Definition.{Kind, Unbound}
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Symbols.*
import tastyquery.Trees.{
  ClassDef,
  OpaqueTypeAliasDefinitionTree,
  PolyTypeDefinitionTree,
  Tree,
  TypeAliasDefinitionTree,
  TypeBoundsTree,
  TypeDefinitionTree,
  TypeMember,
  ValDef
}
import tastyquery.Types.*

/** What a definition stores, the size of its row (slice S2; v1.md §2,
  * docs/site/arithmetic/counting-data.md): a size and, where it is no number, the reasons (a type
  * parameter, an open class); neither for an abstraction, which has no value of its own.
  *
  *   - An object is one value; a concrete class is the product of what its constructor's parameters
  *     store, whatever it extends; an enum is the sum of its cases and a sealed family of its
  *     subtypes; an alias is what its right-hand side stores; a top-level value is one value where
  *     its declared type is known to have one.
  *   - A base type is its table's size; tuples multiply, unions add, an intersection is the classes
  *     whose instances are of every part or the tuple of its open templates' members, a function is
  *     codomain ^ domain; the standard collections follow `standard`; a literal or singleton type
  *     is one value, a refinement the type it refines.
  *   - A type is read where it is written: a class's fields at the class, the body of an alias of
  *     an object or a package at the alias, an alias's arguments where they are. So an opaque type
  *     is its representation inside its scope and one value outside it (rule F), wherever the
  *     reading started (docs/site/arithmetic/counting-data.md). (The method side follows aliases
  *     first and decides at the use site: `Shapes`.)
  *   - A reference to a concrete class, an enum or a sealed family of the module, or of a
  *     dependency with TASTy outside the standard library and the JDK, is what it stores with its
  *     arguments bound; one to an open class or trait any tuple of the members a subclass supplies
  *     (`OpenRecords`); one to an unbound type parameter, an abstract type member, a class named
  *     without its arguments, an enum case's class or `AnyVal` is a reason.
  *   - A definition that reaches itself is a system of equations, one per class of the module it
  *     names, solved as a least fixed point (`Systems`, `Fixpoint`).
  *
  * What it does not read yet is a `Left`, naming what it met. The main ones: a sealed family with a
  * subtype it does not read whole (`family`), a recursion through a function's domain, one a lazy
  * field leaves incomplete, one whose widening is not settled, a class a system reads with ever new
  * type arguments or through a type argument, a restricted constructor (rule B), an enum case whose
  * clause does not pass its own parameters on, a class the algebra does not model or of a
  * dependency without TASTy, an opaque type of a class named inside it, an alias of a class beside
  * an opaque type's scope that names an opaque type, a wildcard argument, a refinement of no
  * written type, a function type refined by its `apply`, any other form of type, and a value of a
  * class of a dependency or of an enum with parameters and a value case.
  */
final private[compiled] class Stored(world: World)(using Context) {
  import Equations.{variable, Instance, Solving}
  import Stored.{Env, Row}

  private val systems = new Systems(this)
  private val records = new OpenRecords(world)
  import systems.solved

  /** The row of a definition. A size it shows that is only an upper bound of its count
    * (`Size.bounds`) is an estimate, its reasons logged, where estimates are on, and `?` with them
    * where they are off.
    */
  def row(kind: Kind, tree: Tree): Either[String, Row] = read(kind, tree).map(ceiling)

  private def ceiling(row: Row): Row =
    row.size.filter(_.upperBound && row.unbound.isEmpty).fold(row) { size =>
      size.bounds
        .foldLeft(Option(row))((kept, why) => kept.flatMap(Estimates.fallback(why)(_)))
        .getOrElse(Row(None, size.bounds.map(Unbound.Refusal(_))))
    }

  private def read(kind: Kind, tree: Tree): Either[String, Row] = (kind, tree) match {
    case (Kind.Object, _) => Right(Row(Some(UnitSize), Nil))
    // A constructor alias names a function on types, and an open trait or abstract class has no
    // value of its own: a dash, no size and no reason.
    case (Kind.Constructor, _)                           => Right(Row(None, Nil))
    case (_, c: ClassDef) if World.isEnumClass(c.symbol) => own(c)(enumeration(c, _))
    case (_, c: ClassDef) if Shapes.isFamily(c.symbol)   =>
      strayed(c.symbol).map(Right(_)).getOrElse(own(c)(familyOnce(c, _)))
    case (_, c: ClassDef) if c.symbol.isAbstractClass => Right(Row(None, Nil))
    case (_, c: ClassDef)                             => own(c)(constructed(c, _))
    case (_, t: TypeMember)                           => alias(t)
    case (_, v: ValDef)                               => topLevel(v)
    case _                                            => Left("a definition")
  }

  // A definition read for its own row: each of its type parameters is a reason the row has no one
  // size, and a reference to itself is solved as a system (`solved`), whose value it is.
  private def rowEnv(tree: ClassDef): Env = {
    val c = tree.symbol
    Env(c.typeParams.map(p => (p: Symbol) -> Held.parameter(p)).toMap, c, Set(c))
  }

  private def own(tree: ClassDef)(reading: Env => Either[String, Held]): Either[String, Row] = {
    val env = rowEnv(tree)
    solved(env, Some(Instance(tree.symbol, tree.symbol.typeParams.map(env.binders))))(reading)
      .map(held => Held.scoped(held.row, tree.symbol, tree.symbol.typeParams))
  }

  // What a class's constructor stores: the product of its parameters, the evidence of a context
  // bound among them, each read at the class. The constructor names its own copies of the class's
  // type parameters. A class never built stores nothing (register D26, decision D5).
  private def constructed(tree: ClassDef, env: Env): Either[String, Held] =
    if (never(tree.symbol)) Right(Held(NothingSize))
    else if (!built(tree)) each.tupled(fields(tree, env)).map(Algebra.product)
    else if (world.extended(tree.symbol))
      Left(s"a restricted constructor: ${tree.symbol.displayFullName}")
    else restricted(tree, env)

  // Whether no instance of a class is ever built: its construction always throws, in its own
  // template or one of the module it extends, or that of a class around it, one instance of which
  // each instance needs (an object around it is not read: register D26).
  private def never(c: ClassSymbol): Boolean =
    (c :: World.owners(c.owner).collect { case k: ClassSymbol if !k.isModuleClass => k })
      .exists(world.unbuilt(_))

  // Whether a class holds what its public builders build (rule B): its constructor is restricted
  // and it has no type parameter. A class with type parameters keeps its fields' product (its
  // factories' instantiations are not read).
  def built(tree: ClassDef): Boolean =
    !tree.rhs.constr.symbol.isPublic && tree.symbol.typeParams.isEmpty

  // Rule B, for a class nothing supplied extends (a subclass's constructor builds it too): it
  // holds what its public secondary constructors and factories build (`Factories.builders`), each
  // at most min(its parameters, the fields a public member or field shows or code outside the
  // class may read; none: one value), the class the largest of these. "Public" is what a site
  // outside every template may call: a row has no measuring site.
  private def restricted(tree: ClassDef, env: Env): Either[String, Held] = {
    val name = tree.symbol.displayFullName
    val site = defn.RootPackage
    // Each parameter read where it is written: a factory's at the factory.
    def stored(parameters: List[ValDef]) =
      Traversals
        .sequence(parameters.map(p => of(p.tpt.toType, env.copy(site = p.symbol.owner))))
        .map(Algebra.product)
    val builders = factories.builders(tree, site)
    for {
      _ <- Either.cond(
        builders.nonEmpty || !Estimates.refuses(Factories.unbuilt(name)),
        (),
        s"a restricted constructor: $name"
      )
      _ <- Either.cond(
        !factories.hiding(tree),
        (),
        s"a restricted constructor passing a parameter to a parent: $name"
      )
      fields <- stored(factories.telling(tree, site, outside = true))
      bounds <- Traversals.sequence(builders.map {
        case Some(parameters) => stored(parameters).map(held => Some(held.map(_.min(fields.size))))
        case None             => Right(None)
      })
      largest <-
        if (bounds.isEmpty || bounds.exists(_.exists(_.size == fields.size))) Right(fields)
        else if (bounds.contains(None)) Factories.unbounded(name, fields)
        else Right(bounds.flatten.maxBy(_.size)(using Size.order.toOrdering))
    } yield largest.joined(fields :: bounds.flatten)
  }

  private lazy val factories = new Factories(world)

  // A class's constructor's parameters, and where they are read; read for an observer (rule B),
  // only those it observes (`Factories.observed`).
  def fields(tree: ClassDef, env: Env): (List[Type], Env) = {
    val parameters =
      env.observer.fold(Shapes.parameters(tree.rhs.constr))(factories.observed(tree, _))
    (parameters.map(_.tpt.toType), atClass(tree, env))
  }

  // Where a class's constructor is written: at the class, with the constructor's own copies of the
  // class's type parameters bound, and written, as the class's are.
  private def atClass(tree: ClassDef, env: Env): Env = {
    val copies = Shapes.typeParameters(tree.rhs.constr)
    env.copy(
      binders = env.binders ++ Shapes.copied(copies, tree.symbol, env.binders),
      written = env.written ++ Shapes.copied(copies, tree.symbol, env.written),
      site = tree.symbol
    )
  }

  /** What one position of a class's constructor stores, as the method side's value space of it is
    * compared with (slice S3): the position's written type is read as an input, so a top type in it
    * is one value. A class of the module the type names is read as it stores.
    */
  def position(tree: ClassDef, tpe: Type, observer: Option[Symbol] = None): Either[String, Row] =
    solved(positionEnv(tree).copy(observer = observer))(of(tpe, _)).map(_.row)

  /** Whether a position of a class's constructor reaches the class again, through every field. */
  def recursive(tree: ClassDef, tpe: Type): Boolean = {
    val env = positionEnv(tree).copy(system = Some(Solving()))
    of(tpe, env).toOption
      .exists(root => systems.discover(env, root).exists(_.keySet.exists(_.cls == tree.symbol)))
  }

  private def positionEnv(tree: ClassDef): Env = atClass(tree, rowEnv(tree)).copy(input = true)

  // An enum is the sum of its cases: a value case is one value, a class case what it stores, each
  // where its clause passes the enum's parameters on (`passed`: `case Y extends E[Int]` is a member
  // of one instantiation only). The enum's own constructor arguments are shared state, not
  // extra values.
  // A case whose construction always throws, the enum's own or that of a template building it, is
  // never built and adds nothing (register D26), as `Sums` reads it.
  private def enumeration(tree: ClassDef, env: Env): Either[String, Held] = {
    lazy val noValue = (tree :: Sums.singletons(tree.symbol)).exists(t => world.unbuilt(t.symbol))
    cases(tree, env)
      .flatMap(found =>
        Traversals.sequence(found.map {
          case None => Right(Held(if (noValue) NothingSize else UnitSize))
          case Some((below, _)) if world.unbuilt(below.symbol) => Right(Held(NothingSize))
          case Some((below, inside))                           => constructed(below, inside)
        })
      )
      .map(Algebra.sum)
  }

  // An enum's cases: none for a value case, a class case's tree with its parameters bound to what
  // its clause passes on.
  def cases(tree: ClassDef, env: Env): Either[String, List[Option[(ClassDef, Env)]]] = {
    val enumClass = tree.symbol
    val carried = passed(enumClass, env, "an enum case")
    enumClass.sealedChildren match {
      // An enum has a case: none means the classpath lacks the annotation that lists them.
      case Nil   => Left(s"an enum whose cases are not listed: ${enumClass.displayFullName}")
      case cases =>
        Traversals
          .sequence(cases.map {
            case single: TermSymbol => carried(single).map(_.map(_ => None))
            case cls: ClassSymbol   =>
              for {
                below <- World.tree(cls)
                bound <- carried(cls)
              } yield bound.map(held => Some(below -> under(enumClass, cls, held, env)))
          })
          .map(_.flatten)
    }
  }

  // The arguments a case of `parent` binds its own parameters to (`Sums.proved`), none where it is
  // no member at the family's (`Sums.admits`).
  private def passed(parent: ClassSymbol, env: Env, what: String)(
      child: ClassSymbol | TermSymbol
  ): Either[String, Option[List[Held]]] =
    Sums
      .admits(child, parent)(standing(_, env))
      .flatMap(isMember =>
        Sums
          // A parameter the clause hides (`C[A, M] extends P[A]`) is the value's own choice, which no
          // instantiation of the row gives: open, as a path's member is.
          .proved(child, parent)(
            parent.typeParams.map(env.binders),
            p => Some(Held(EffectiveOmega, List(Unbound.Member(s"${child.name}.${p.name}", true))))
          )
          .map(Option.when(isMember)(_))
      )
      .toRight(s"$what that does not pass its own parameters on: ${child.displayFullName}")

  // The type a class's parameter was named with, outside a system (whose variables know what an
  // argument holds, not its type).
  private def standing(parameter: Symbol, env: Env): Option[Type] =
    env.written.get(parameter).filter(_ => env.system.isEmpty).map {
      case (ref: TypeRef, at) => ref.optSymbol.flatMap(standing(_, at)).getOrElse(ref)
      case (tpe, _)           => tpe
    }

  // Where the fields of a class under `parent` are read, its parameters holding `bound`.
  private def under(parent: ClassSymbol, cls: ClassSymbol, bound: List[Held], env: Env): Env =
    env.copy(
      binders = cls.typeParams.zip(bound).toMap,
      written = Sums
        .proved(cls, parent)(parent.typeParams.map(env.written.get), _ => Some(None))
        .toList
        .flatMap(cls.typeParams.zip(_).collect { case (p, Some(w)) => p -> w })
        .toMap
    )

  // A sealed family is the sum of its subtypes: an object is one value, a concrete class what it
  // stores, a sealed level below its own sum, each where its clause passes the family's parameters
  // on. A subtype whose construction always throws is never built and adds nothing (register
  // D26), and so is every subtype of a family whose own does. Every other form is a `Left` below.
  // (`Sums` reads the same families for the method side, with its own refusals.)
  private def family(tree: ClassDef, env: Env): Either[String, Held] =
    members(tree.symbol, env)
      .fold(eachCase(tree)(subtype(tree.symbol, env)).map(Algebra.sum))(Right(_))

  // A family no named class extends, estimated as the method side estimates it (`Sums.members`).
  private def members(parent: ClassSymbol, env: Env): Option[Held] =
    if (!World.inObjects(parent) || world.unbuilt(parent)) None
    else
      Sums.members(world, parent)(
        tuple(List(parent.thisType -> parent), env).toOption
          .filterNot(_.reasons.exists(_.isInstanceOf[Unbound.Refusal])),
        Held(UnitSize)
      )

  // A family's cases without the family itself, which an anonymous instance lists; a concrete
  // level's own values stay.
  private def listed(parent: ClassSymbol): List[ClassSymbol | TermSymbol] =
    Sums.ownCases(world, parent).filterNot(_ == parent && parent.isAbstractClass)

  private def eachCase[A](tree: ClassDef)(
      read: (ClassSymbol | TermSymbol) => Either[String, A]
  ): Either[String, List[A]] = {
    val parent = tree.symbol
    val name = parent.displayFullName
    val children = listed(parent)
    // A family a class declares is one per instance of that class. An anonymous instance lists
    // the family itself; none listed for a family something extends means the classpath lacks the
    // annotation that lists them.
    // Estimate: the named cases alone, a lower bound, as the method side reads it (`Sums`).
    val anonymous = parent.sealedChildren.contains(parent)
    val unread = anonymous && Estimates
      .refuses(s"a lower bound, the named cases of a sealed family: ${parent.name}")
    val unlisted = !anonymous && children.isEmpty && world.extended(parent)
    if (!World.inObjects(parent)) Left(s"a family nested in a class or a body: $name")
    else if (unread) Left(s"a family with an anonymous instance: $name")
    else if (unlisted)
      Left(s"a family whose subtypes are not listed: $name")
    else if (world.unbuilt(parent)) Right(Nil)
    else Traversals.each(children)(read)
  }

  private def subtype(parent: ClassSymbol, env: Env)(
      child: ClassSymbol | TermSymbol
  ): Either[String, Held] = child match {
    case value: TermSymbol if value.isGivenOrUsing =>
      Left(s"a family with a given instance: ${parent.displayFullName}")
    case value: TermSymbol if value.isEnumCase =>
      Left(s"an enum case under a sealed family: ${value.displayFullName}")
    // Estimate: the named cases alone, as `eachCase` and the method side read them.
    case _ if !World.inObjects(child) =>
      Estimates
        .fallback(s"a lower bound, the named cases of a sealed family: ${parent.name}")(
          Held(NothingSize)
        )
        .toRight(s"a family with an inner or local subtype: ${parent.displayFullName}")
    case value: TermSymbol => objectCase(parent, env, value)
    // A concrete level's own values, beside those of the classes below it (`Sums.isLevel`).
    case cls: ClassSymbol if cls == parent => World.tree(cls).flatMap(constructed(_, env))
    case cls: ClassSymbol                  => classCase(parent, env, cls)
  }

  // An object is one value where it is ever built and is a member at the arguments of `parent`.
  private def objectCase(parent: ClassSymbol, env: Env, value: TermSymbol): Either[String, Held] =
    for {
      unbuilt <- value.moduleClass.fold(Right(false))(c => World.tree(c).map(_ => world.unbuilt(c)))
      member <- passed(parent, env, "a subtype")(value)
    } yield Held(if (unbuilt || member.isEmpty) NothingSize else UnitSize)

  private def classCase(parent: ClassSymbol, env: Env, cls: ClassSymbol): Either[String, Held] =
    builtCase(parent, env, cls)(Held(NothingSize)) { (below, bound, inside) =>
      // A system's variable for a level that is not sealed is the open class it is elsewhere.
      if (Sums.isOpenLevel(world, cls)) family(below, inside)
      else
        env.system.fold(
          if (Shapes.isFamily(cls)) family(below, inside)
          else if (cls.isAbstractClass) tuple(List(cls.thisType -> cls), inside)
          else constructed(below, inside)
        )(variable(cls, bound))
    }

  // What `read` says of a class under `parent`, from its tree, its arguments and where its fields
  // are read; `none` where it is never built, or is no member at the arguments of `parent`.
  private def builtCase[A](parent: ClassSymbol, env: Env, cls: ClassSymbol)(none: A)(
      read: (ClassDef, List[Held], Env) => Either[String, A]
  ): Either[String, A] =
    for {
      below <- World.tree(cls)
      member <- passed(parent, env, "a subtype")(cls)
      bound = member.getOrElse(Nil)
      inside = under(parent, cls, bound, env).copy(visiting = env.visiting + cls)
      held <-
        if (member.isEmpty || world.unbuilt(cls)) Right(none)
        else subtypeRefusal(cls, env).toLeft(()).flatMap(_ => read(below, bound, inside))
    } yield held

  // Why a built subtype is not read: reached again outside a system, or `Sums.unreadSubtype`.
  private def subtypeRefusal(cls: ClassSymbol, env: Env): Option[String] =
    if (env.system.isEmpty && env.visiting(cls)) Some(Stored.Reaches(cls))
    else Sums.unreadSubtype(world, cls)

  // The row of a family that an enum's value case extends directly has no size and its
  // refusal, whatever the other cases hold. (A reference to such a family, and a family
  // that has one under a sealed level, is a `Left` of `family`.)
  private def strayed(parent: ClassSymbol): Option[Row] =
    Sums.ownCases(world, parent).collectFirst {
      case stray: TermSymbol if stray.isEnumCase =>
        val why =
          s"sealed family not summed: ${parent.name} (an enum case extends it: ${stray.name})"
        Row(None, List(Unbound.Refusal(why)))
    }

  // A family read from its top. A subtype under two of its levels is one case: the family is then
  // the sum of its distinct cases, read through its levels, which are no sums of their own there.
  private def familyOnce(tree: ClassDef, env: Env): Either[String, Held] = {
    val reached = Sums.leaves(world, tree.symbol)
    if (reached.distinct == reached) family(tree, env)
    else
      Sums
        .apart(reached)
        .map(twice => s"a subtype reached twice: ${twice.displayFullName}")
        .toLeft(())
        .flatMap(_ => leaves(tree, env))
        .map(found => Algebra.sum(found.distinctBy(_._1).map(_._2)))
  }

  // Each case a family counts (`Sums.leaves`), with what it stores.
  private def leaves(tree: ClassDef, env: Env): Either[String, List[(Symbol, Held)]] =
    eachCase(tree) {
      case level: ClassSymbol if level != tree.symbol && Sums.isLevel(world, level) =>
        builtCase(tree.symbol, env, level)(List.empty[(Symbol, Held)])((below, _, inside) =>
          leaves(below, inside)
        )
      case leaf => subtype(tree.symbol, env)(leaf).map(held => List(leaf -> held))
    }.map(_.flatten)

  // An alias row is what its right-hand side stores, read where the alias is written: an opaque
  // one shows its representation. The parameters of `type F[X] = …` are the row's reasons.
  private def alias(tree: TypeMember): Either[String, Row] =
    body(tree.rhs).flatMap((binders, aliased) =>
      solved(Env(Map.empty, tree.symbol))(of(aliased, _))
        .map(held => Held.scoped(Held.named(held, tree.symbol, binders).row, tree.symbol, binders))
    )

  // The type an alias's definition names, and the parameters it is written under.
  private def body(definition: TypeDefinitionTree): Either[String, (List[Symbol], Type)] =
    definition match {
      case PolyTypeDefinitionTree(binders, inner) =>
        body(inner).map((more, aliased) => (binders.map(_.symbol) ++ more, aliased))
      case TypeAliasDefinitionTree(alias)          => Right(Nil -> alias.toType)
      case OpaqueTypeAliasDefinitionTree(_, alias) => Right(Nil -> alias.toType)
      case tree: TypeBoundsTree if PathTypes.exported(tree.toTypeBounds) =>
        Right(Nil -> tree.toTypeBounds.high)
      case _ => Left("an abstract type member")
    }

  // A top-level value holds one value where its declared type has one (register D30): the size is
  // 1, and the row is undecided where the type has reasons, is empty, has a size that does not say
  // a value exists, or names a class of the module whose construction always throws (`undecided`, at
  // every class the reading meets). The initializer is never read.
  private def topLevel(tree: ValDef): Either[String, Row] =
    solved(Env(Map.empty, tree.symbol, isValue = true))(of(tree.tpt.toType, _)).map { held =>
      val reasons =
        if (held.reasons.nonEmpty) held.reasons
        else if (held.size.isZero || held.undecided)
          List(Unbound.Refusal(s"value not decided: ${tree.tpt.toType.showBasic}"))
        else Nil
      Row(Some(UnitSize), reasons.distinct)
    }

  // ---- types --------------------------------------------------------------------------------

  // What a type stores, read in `env`. An alias is followed where it is named (`named`), not
  // before: its body is read at the alias.
  def of(tpe: Type, env: Env): Either[String, Held] = tpe match {
    case by: ByNameType           => of(by.resultType, env)
    case annotated: AnnotatedType => of(annotated.typ, env)
    case repeated: RepeatedType   => of(repeated.elemType, env).map(_.map(Algebra.linear))
    case _: NothingType           => Right(Held(NothingSize))
    // A literal type has one value, as a static object that is built has. Any other singleton is
    // read as one too, which does not say that its path denotes a value.
    case _: ConstantType                                  => Right(Held(UnitSize))
    case path: TermRef if world.oneObject(path, env.site) => Right(Held(UnitSize))
    case _: (TermRef | ThisType)                          => Right(Held(UnitSize, undecided = true))
    // An intersection is its narrowest part, the sum of the classes of the closed world whose
    // instances are of every part, or, where every part is an open template, any tuple of the
    // members of all of them (`World.meet`).
    case or: OrType   => union(Relations.widest(Relations.alternatives(or)), env)
    case and: AndType =>
      Relations.narrowed(Relations.narrowest(Relations.conjuncts(and)))(of(_, env)) { several =>
        // An object is one value that is built (`World.meet`), as a family's object case is.
        Relations
          .met(world, several)(of(_, env), Held(UnitSize), identity)(record(several, _, env))
          .map(Algebra.sum)
      }
    case refined: RefinedType        => refinement(refined, env)
    case world.Effects()             => Right(Held(UnitSize))
    case World.Named(ref, arguments) => named(ref, arguments, env)
    // A type lambda applied is its body at the arguments, as the compiler reduces it.
    case applied: AppliedType if applied.tycon.isInstanceOf[TypeLambda] => of(applied.dealias, env)
    case matched: MatchType                                             => matchType(matched, env)
    // An eta-expanded constructor (`[F[_]] =>> Applicative[F]`) is the constructor it expands.
    case PathTypes.Eta(constructor) => of(constructor, env)
    case other                      => Left(s"a type: ${other.showBasic}")
  }

  // A union adds its alternatives, none below another. A case two sealed families share is one: they
  // are then the sum of their distinct cases. Where the two may name it at other type arguments, or
  // two standard-library types share values (`None`, an empty list), the sum is an upper bound.
  private def union(parts: List[Type], env: Env): Either[String, Held] =
    each(parts, env).map(_.reduce(_.zip(_)(_ + _))).flatMap { sum =>
      val families = parts.map(Stored.family(world, _))
      val shared = families.flatten
        .flatMap((c, arguments) => Sums.instances(world, c, arguments))
        .groupMap(_._1)(_._2)
        .values
        .filter(_.sizeIs > 1)
      lazy val shown = parts.map(_.showBasic).mkString(" | ")
      if (Stored.overlap(world, parts) || !shared.forall(Stored.agree))
        Estimates
          .fallback(
            s"an upper bound, the values a union's alternatives share counted in each: $shown"
          )(
            sum
          )
          .toRight(s"a union whose alternatives share values: $shown")
      else if (shared.isEmpty) Right(sum)
      else
        Traversals
          .each(parts.zip(families)) {
            case (_, Some((c, types))) =>
              for {
                sizes <- each(types, env)
                tree <- World.tree(c)
                found <- leaves(tree, inside(c, sizes, naming(c, types, env)))
              } yield found
            case (part, None) => of(part, env).map(held => List(part -> held))
          }
          .map(found => sum.map(_ => Algebra.sum(found.flatten.distinctBy(_._1).map(_._2)).size))
    }

  // A match type is what the compiler reduces it to, where the method side trusts the reduction
  // (`PathTypes.trusted`); one stuck on a type parameter that stands for what the
  // instance chooses is what the instance chooses, as the parameter is.
  private def matchType(matched: MatchType, env: Env): Either[String, Held] =
    (PathTypes.trusted(matched), matched.reduced, matched.scrutinee.dealias) match {
      case (Some(reduced), _, _)   => of(reduced, env)
      case (_, None, ref: TypeRef) =>
        ref.optSymbol match {
          // A class's parameter is the argument the class was named with, outside a system (whose
          // classes are keyed by their arguments' sizes alone), read with both sites' binders and
          // classes being read; one symbol bound at both, otherwise, is refused.
          case Some(binder) if env.system.isEmpty && env.written.contains(binder) =>
            val (argument, outer) = env.written(binder)
            if (outer.binders.exists((s, held) => env.binders.get(s).exists(_ != held)))
              Left(s"a match type over a parameter bound again: ${matched.showBasic}")
            else
              matchType(
                MatchType(matched.bound, argument, matched.cases),
                env.copy(binders = outer.binders ++ env.binders, written = outer.written)
              )
          // Its size is a function of the parameter's, not the parameter's: a variable of its own,
          // which the alias naming it spells (`Held.unreduced`).
          case Some(binder) if env.binders.contains(binder) =>
            val held = env.binders(binder)
            Either.cond(
              held.reasons.nonEmpty && held.reasons.forall(_.isInstanceOf[Unbound.Parameter]),
              Held.stuck(held, matched),
              s"a type: ${matched.showBasic}"
            )
          case Some(free: (ClassTypeParamSymbol | LocalTypeParamSymbol)) =>
            Right(Held.stuck(Held.parameter(free), matched))
          case _ => Left(s"a type: ${matched.showBasic}")
        }
      case _ => Left(s"a type: ${matched.showBasic}")
    }

  // A refinement is no more than the type it refines. One written without a type refines `Object`
  // in the tree, as one written `Object { … }` does: the two are not told apart, and the first has
  // no size. A function type refined by its `apply` is a dependent or polymorphic one, whose
  // result the parent does not hold. An open class's abstract type members the refinement sets
  // to a type (`Optic[…] { type X = Xo }`) are that type in its members (`OpenRecords.refined`), whose every
  // tuple a subclass implements.
  private def refinement(refined: RefinedType, env: Env): Either[String, Held] = refined match {
    case _ if refined.parent.isSameType(defn.ObjectType) =>
      Left("a refinement of no written type")
    case method: TermRefinement if method.refinedName.toString == "apply" =>
      Left(s"a function type refined by its apply: ${refined.showBasic}")
    // Read once, outside a system, with those members bound.
    case _ =>
      records
        .refined(refined, env.isValue)
        .filter((c, _, _) => env.system.isEmpty && !env.visiting(c))
        .fold(of(refined.parent, env).map(_.copy(undecided = true))) { (c, arguments, fixed) =>
          for {
            bound <- Traversals.sequence(fixed.toList.map((n, t) => of(t, env).map(n -> _)))
            sizes <- World.proper(arguments).flatMap(each(_, env))
            held <- expand(c, sizes, env, bound.toMap)
          } yield held
        }
  }

  // The open templates an intersection meets in (`World.meet`): any tuple of the members of all of
  // them (`OpenRecords`), each read where it is written, every part's type parameters bound to the
  // arguments it is named with. A part read again inside the reading of one is refused.
  private def record(parts: List[Type], classes: List[ClassSymbol], env: Env) =
    for {
      _ <- classes
        .find(env.visiting)
        .map(c => s"an intersection that reaches its own open template: ${c.displayFullName}")
        .toLeft(())
      _ <- classes
        .find(c => env.isValue && !world.ofModule(c))
        .map(c => s"a value of a class of a dependency: ${c.displayFullName}")
        .toLeft(())
      types <- Traversals.sequence(parts.zip(classes).map { (part, c) =>
        part.dealias match {
          case World.Named(_, arguments) if arguments.sizeIs == c.typeParams.size =>
            World.proper(arguments).map(c.typeParams.zip(_))
          case other => Left(s"a type: ${other.showBasic}")
        }
      })
      sizes <- each(types.flatten.map(_._2), env)
      inside = env.copy(
        binders = types.flatten.map(_._1).zip(sizes).toMap,
        visiting = env.visiting ++ classes,
        input = false,
        written = types.flatten.map((p, t) => p -> (t, env)).toMap
      )
      held <- tuple(parts.zip(classes), inside)
    } yield held

  // Each member read where it is written, with the type members a refinement fixes bound.
  private def tuple(
      parts: List[OpenRecords.Part],
      inside: Env,
      fixed: Map[String, Held] = Map.empty
  ) =
    records.held(parts, fixed)((tpe, owner, members) =>
      of(tpe, inside.copy(binders = inside.binders ++ members, site = owner))
    )

  def each(types: List[Type], env: Env): Either[String, List[Held]] =
    Traversals.each(types)(of(_, env))

  private def named(
      ref: TypeRef,
      arguments: List[TypeOrWildcard],
      env: Env
  ): Either[String, Held] =
    ref.optSymbol match {
      // A type parameter, bare or applied (`F[A]`): what it is bound to, whatever its arguments.
      case Some(binder) if env.binders.contains(binder) =>
        constructorApplied(env.binders(binder), arguments, env)
      // A type parameter nothing bound, wherever it is declared.
      case Some(free: (ClassTypeParamSymbol | LocalTypeParamSymbol)) =>
        constructorApplied(Held.parameter(free), arguments, env)
      // A generic class named without its arguments is a type constructor.
      case Some(c: ClassSymbol) if c.typeParams.sizeIs != arguments.size =>
        Right(Held(EffectiveOmega, List(Unbound.Syntax(s"type constructor: ${c.name}"))))
      case Some(c: ClassSymbol) => classNamed(c, arguments, env)
      // The empty tuple is a base type, though the library spells it as an alias of a singleton.
      case Some(member: TypeMemberSymbol) if Stored.EmptyTuple.matches(member.displayFullName) =>
        BaseTypes.get("EmptyTuple").map(Held(_)).toRight(s"a type: ${ref.showBasic}")
      case Some(member: TypeMemberSymbol) => memberNamed(ref, member, arguments, env)
      // A member a refinement declares (`R#X` for `R = { type X = Unit }`) has no symbol: the type
      // its bounds pin, if any (`PathTypes.pinned`).
      case None =>
        PathTypes.pinned(ref).fold(Left(s"a type: ${ref.showBasic}"))(applied(_, arguments, env))
      case _ => Left(s"a type: ${ref.showBasic}")
    }

  private def applied(constructor: Type, arguments: List[TypeOrWildcard], env: Env) =
    World.proper(arguments).flatMap(types => of(constructor.appliedTo(types), env))

  private def classNamed(
      c: ClassSymbol,
      arguments: List[TypeOrWildcard],
      env: Env
  ): Either[String, Held] =
    World.proper(arguments).flatMap(types => each(types, env).map(types -> _)).flatMap {
      (types, sizes) =>
        world.library(c) match {
          case Some(name)                         => Algebra.standard(name, sizes, env.input)
          case None if world.readByDeclaration(c) =>
            declared(c, sizes, naming(c, types, env))
          case None => Left(s"a class of a dependency: ${c.displayFullName}")
        }
    }

  // `env` with the types a class is named with.
  private def naming(c: ClassSymbol, types: List[Type], env: Env): Env =
    env.copy(written = c.typeParams.zip(types.map(_ -> env)).toMap)

  // Where a class's declaration is read, its type parameters bound to `arguments`.
  private def inside(c: ClassSymbol, arguments: List[Held], env: Env): Env =
    env.copy(
      binders = c.typeParams.zip(arguments).toMap,
      visiting = env.visiting + c,
      input = false
    )

  private def memberNamed(
      ref: TypeRef,
      member: TypeMemberSymbol,
      arguments: List[TypeOrWildcard],
      env: Env
  ): Either[String, Held] =
    (member.typeDef, ref.optAliasedType, ref.bounds) match {
      // A named tuple, `NamedTuple[names, values]`, stores its values' tuple, as the method
      // side reads it (`StdlibModel`).
      case (_: TypeMemberDefinition.OpaqueTypeAlias, _, _)
          if member.displayFullName == "scala.NamedTuple$.NamedTuple" && arguments.sizeIs == 2 =>
        World.proper(arguments).flatMap(types => of(types.last, env))
      case (_: TypeMemberDefinition.OpaqueTypeAlias, _, _) =>
        opaque(member, env)(written(member, arguments, env))
      case (_, Some(body), _) => aliasNamed(member, body, arguments, env)
      // An export's alias is a member bounded by one type on both sides: that type.
      case (_, _, bounds) if PathTypes.exported(bounds) => applied(bounds.high, arguments, env)
      case _ if PathTypes.undefined(ref).nonEmpty       =>
        PathTypes
          .undefined(ref)
          .filter(StdlibModel.Foreign)
          .fold(Right(Held(UnitSize)))(name =>
            World
              .proper(arguments)
              .flatMap(each(_, env))
              .flatMap(Algebra.standard(name, _, env.input))
          )
      // An abstract member nothing fixed is what each instance chooses: the instance of a
      // class around the site (`this.M`), else one a path names, which is open.
      case _ =>
        Right(ref.prefix match {
          case self: ThisType if !self.cls.isModuleClass => Held.member(member, arguments.isEmpty)
          case _ => Held(EffectiveOmega, List(Unbound.Member(ref.showBasic, through = true)))
        })
    }

  private def aliasNamed(
      member: TypeMemberSymbol,
      body: Type,
      arguments: List[TypeOrWildcard],
      env: Env
  ): Either[String, Held] =
    // A match type alias is applied to its arguments, where the compiler reduces it.
    if (Stored.matches(body))
      applied(body, arguments, env).flatMap(held =>
        World.proper(arguments).flatMap(each(_, env)).map(Held.unreduced(member, held, _))
      )
    // An alias of the module in an object or a package is read where it is written, its
    // arguments where they are.
    else if (world.ofModule(member) && World.inObjects(member)) written(member, arguments, env)
    // An alias a class declares is read as its prefix sees it, at the use site, which mixes what
    // the alias names with what the prefix does (`OpaqueScopes.apart`).
    else if (world.ofModule(member) && OpaqueScopes.apart(member, env.site, body))
      Left(s"an alias of a class beside an opaque type's scope: ${member.displayFullName}")
    else applied(body, arguments, env)

  // A higher-kinded parameter applied (`F[A]`): its arguments' reasons too, and the variable
  // `|F[A]|` (`Held.applied`).
  private def constructorApplied(
      held: Held,
      arguments: List[TypeOrWildcard],
      env: Env
  ): Either[String, Held] =
    if (arguments.isEmpty || !held.reasons.exists(_.isInstanceOf[Unbound.HigherKinded]))
      Right(held)
    else
      Right(
        World
          .proper(arguments)
          .flatMap(types => each(types, env).map(Held.applied(held, types, _)))
          .getOrElse(held)
      )

  // An alias of the module, opaque or not, read where it is written (its body at the alias, rule
  // F decided there), with its parameters bound to the arguments as they read where they are
  // written.
  private def written(
      member: TypeMemberSymbol,
      arguments: List[TypeOrWildcard],
      env: Env
  ): Either[String, Held] =
    for {
      definition <- member.tree.toRight(s"an alias without TASTy: ${member.displayFullName}")
      read <- body(definition.rhs)
      (parameters, aliased) = read
      _ <- Either.cond(
        parameters.sizeIs >= arguments.size,
        (),
        s"an alias applied to another number of arguments: ${member.displayFullName}"
      )
      sizes <- World.proper(arguments).flatMap(each(_, env))
      // A curried alias given its first parameters only is a type constructor, as a generic
      // class named without its arguments is.
      held <-
        if (parameters.sizeIs > arguments.size)
          Right(Held(EffectiveOmega, List(Unbound.Syntax(s"type constructor: ${member.name}"))))
        else of(aliased, env.copy(binders = parameters.zip(sizes).toMap, site = member))
    } yield held

  // Rule F: an opaque alias is one value where its representation is hidden, and its
  // representation (`inside`) where the type naming it is written inside its scope. No site is
  // inside the standard library's or a dependency's scope (a named tuple, which the standard
  // model reads, is read before: `memberNamed`). One a class declares, named inside that class,
  // is seen through an instance, which is not read.
  private def opaque(alias: TypeMemberSymbol, env: Env)(
      inside: => Either[String, Held]
  ): Either[String, Held] =
    if (!World.owners(env.site).contains(alias.owner)) Right(Held(UnitSize))
    else
      alias.owner match {
        case owner: ClassSymbol if owner.isModuleClass => inside
        case _ => Left(s"an opaque type of a class: ${alias.displayFullName}")
      }

  // A class of the module: what it stores with its type parameters bound to `arguments`.
  private def declared(c: ClassSymbol, arguments: List[Held], env: Env): Either[String, Held] =
    if (env.system.isEmpty && env.visiting(c)) Left(Stored.Reaches(c))
    else if (env.isValue && !world.ofModule(c))
      Left(s"a value of a class of a dependency: ${c.displayFullName}")
    else concrete(c, arguments, env)

  private def concrete(c: ClassSymbol, arguments: List[Held], env: Env): Either[String, Held] =
    for {
      held <- env.system.fold(expand(c, arguments, env))(system =>
        if (inPlace(c, arguments, env)) expand(c, arguments, env)
        else variable(c, arguments)(system)
      )
      thrown <- if (env.isValue) undecided(c) else Right(false)
    } yield held.copy(undecided = held.undecided || thrown)

  // Inside a system a concrete class named over arguments that read its values is read in place
  // at them (no variable: its key would hold sizes the fixed point changes), where no field is
  // by-name or a function, nor any type argument holds one (which the ν completion reads of a
  // variable alone); one reached again so is refused (`Equations.variable`).
  private def inPlace(c: ClassSymbol, arguments: List[Held], env: Env): Boolean =
    arguments.exists(_.refs.nonEmpty) && !env.visiting(c) && World.strict(c) &&
      !c.typeParams.flatMap(env.written.get).exists((tpe, _) => World.deferred(tpe))

  // While a value row reads a class of the module, what it stores is no evidence that an instance
  // is ever built (register D30: a throw builds nothing): one whose construction, an ancestor's of
  // the module or, for an enum, a class case's always throws leaves the row undecided. An enum with
  // parameters and a value case is not read: its clause's arguments are not read here.
  private def undecided(c: ClassSymbol): Either[String, Boolean] = {
    val cases = if (c.isEnum) c.sealedChildren else Nil
    if (cases.exists(_.isTerm) && c.tree.exists(t => Shapes.parameters(t.rhs.constr).nonEmpty))
      Left(s"a value of an enum with parameters and a value case: ${c.displayFullName}")
    else Right((c :: cases.collect { case cls: ClassSymbol => cls }).exists(world.unbuilt(_)))
  }

  // What a class of the module stores with its type parameters bound to `arguments`, as it is
  // declared, whatever position named it.
  def expand(
      c: ClassSymbol,
      arguments: List[Held],
      env: Env,
      fixed: Map[String, Held] = Map.empty
  ): Either[String, Held] =
    World.tree(c).flatMap { tree =>
      val at = inside(c, arguments, env)
      if (World.isEnumClass(c)) enumeration(tree, at)
      else if (Shapes.isFamily(c)) familyOnce(tree, at)
      else if (c.isAbstractClass) tuple(List(c.thisType -> c), at, fixed)
      else constructed(tree, at)
    }

}

private[compiled] object Stored {

  /** A definition's row: its size, if it has one, and the reasons it is not a number. */
  final case class Row(
      size: Option[Size],
      unbound: List[Unbound],
      undecided: Boolean = false,
      formula: Option[Formula] = None
  )

  // What a type is read in: what the type parameters in scope store, where the type is written
  // (rule F), the classes being read (one reached again makes the reading a system), whether a
  // top-level value is being read, or a constructor position as an input, the site whose observed
  // fields a class holds (rule B, `observer`), and inside a system the values its classes hold so
  // far.
  final case class Env(
      binders: Map[Symbol, Held],
      site: Symbol,
      visiting: Set[ClassSymbol] = Set.empty,
      isValue: Boolean = false,
      input: Boolean = false,
      observer: Option[Symbol] = None,
      system: Option[Equations.Solving] = None,
      written: Map[Symbol, (Type, Env)] = Map.empty
  )

  // A reading that reaches a class it is inside of, which `Systems` reads again as a system: no
  // other refusal may start with these words.
  object Reaches {
    private val words = "a definition that reaches itself: "
    def apply(c: ClassSymbol): String = words + c.displayFullName
    def unapply(why: String): Boolean = why.startsWith(words)
  }

  // A sealed family read by its declaration, and the types it is named with.
  private def family(world: World, tpe: Type)(using Context): Option[(ClassSymbol, List[Type])] =
    tpe match {
      case World.Named(ref, arguments) =>
        for {
          c <- ref.optSymbol.collect { case c: ClassSymbol => c }
          if Shapes.isFamily(c) && !World.isEnumClass(c) && world.readByDeclaration(c)
          types <- World.proper(arguments).toOption
        } yield c -> types
      case _ => None
    }

  // Whether every family that reaches a case names it at the same types.
  private def agree(named: List[Option[List[Type]]])(using Context): Boolean =
    named.forall(types =>
      types.zip(named.head).exists((a, b) => a.lazyZip(b).forall(_.isSameType(_)))
    )

  // Whether two alternatives are standard-library traits or abstract classes, one above the other's
  // class: at other type arguments they may still share values.
  private def overlap(world: World, parts: List[Type])(using Context): Boolean =
    parts
      .flatMap(World.classNamed(_))
      .filter(c => c.isAbstractClass && world.library(c).nonEmpty)
      .combinations(2)
      .exists(pair => pair.head.isSubClass(pair.last) || pair.last.isSubClass(pair.head))

  // Whether an alias's body, under its parameters, is a match type.
  private def matches(body: Type): Boolean = body match {
    case lambda: TypeLambda => matches(lambda.resultType)
    case _: MatchType       => true
    case _                  => false
  }

  private val EmptyTuple = """scala\.Tuple\$package\$?\.EmptyTuple""".r

}
