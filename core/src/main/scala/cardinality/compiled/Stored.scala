package cardinality.compiled

import cardinality.analysis.Estimates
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
  *     names, solved as a least fixed point (`solved`, `Fixpoint`).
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
  import Equations.{given, *}
  import Stored.{Env, Row}

  /** The row of a definition. A size it shows that is only an upper bound of its count
    * (`Size.bounds`) is an estimate, its reasons logged, where estimates are on, and `?` with them
    * where they are off; one that bounds nothing (`Size.NoBound`) is `?` either way.
    */
  def row(kind: Kind, tree: Tree): Either[String, Row] = read(kind, tree).map(ceiling)

  private def ceiling(row: Row): Row =
    row.size.filter(_.upperBound && row.unbound.isEmpty).fold(row) { size =>
      size.bounds
        .foldLeft(Option.unless(size.unbounded)(row))((kept, why) =>
          kept.flatMap(Estimates.fallback(why)(_))
        )
        .getOrElse(Row(None, size.bounds.map(Unbound.Refusal(_))))
    }

  private def read(kind: Kind, tree: Tree): Either[String, Row] = (kind, tree) match {
    case (Kind.Object, _) => Right(Row(Some(UnitSize), Nil))
    // A constructor alias names a function on types, and an open trait or abstract class has no
    // value of its own: a dash, no size and no reason.
    case (Kind.Constructor, _)                         => Right(Row(None, Nil))
    case (_, c: ClassDef) if c.symbol.isEnum           => own(c)(enumeration(c, _))
    case (_, c: ClassDef) if Shapes.isFamily(c.symbol) =>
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
  private def built(tree: ClassDef): Boolean =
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
      _ <- Either.cond(builders.nonEmpty, (), s"a restricted constructor: $name")
      _ <- Either.cond(
        !factories.toParent(tree),
        (),
        s"a restricted constructor passing a parameter to a parent: $name"
      )
      fields <- stored(factories.observed(tree, site, outside = true))
      bounds <- Traversals.sequence(builders.map {
        case Some(parameters) => stored(parameters).map(held => Some(held.map(_.min(fields.size))))
        case None             => Right(None)
      })
      largest <-
        if (bounds.exists(_.exists(_.size == fields.size))) Right(fields)
        else if (bounds.contains(None)) Factories.unbounded(name, fields)
        else Right(bounds.flatten.maxBy(_.size)(using Size.order.toOrdering))
    } yield largest.joined(fields :: bounds.flatten)
  }

  private lazy val factories = new Factories(world)

  // A class's constructor's parameters, and where they are read; read for an observer (rule B),
  // only those it observes (`Factories.observed`).
  private def fields(tree: ClassDef, env: Env): (List[Type], Env) = {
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
    * is one value, and with the method side's saturation, so a collection is not lifted to its
    * element's tier. An alias is transparent to that; a class of the module the type names is read
    * as it stores.
    */
  def position(tree: ClassDef, tpe: Type, observer: Option[Symbol] = None): Either[String, Row] =
    solved(positionEnv(tree).copy(observer = observer))(of(tpe, _)).map(_.row)

  /** Whether a position of a class's constructor reaches the class again, through every field. */
  def recursive(tree: ClassDef, tpe: Type): Boolean = {
    val env = positionEnv(tree)
    of(tpe, env.copy(system = Some(Values()))).toOption
      .exists(root => discover(env, root).exists(_.keySet.exists(_.cls == tree.symbol)))
  }

  private def positionEnv(tree: ClassDef): Env = atClass(tree, rowEnv(tree)).copy(input = true)

  // An enum is the sum of its cases: a value case is one value, a class case what it stores, each
  // where its clause passes the enum's parameters on (`Sums.carried`: `case Y extends E[Int]` is a
  // member of one instantiation only). The enum's own constructor arguments are shared state, not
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
  private def cases(tree: ClassDef, env: Env): Either[String, List[Option[(ClassDef, Env)]]] = {
    val enumClass = tree.symbol
    val carried = passed(enumClass, env, "an enum case")
    enumClass.sealedChildren match {
      // An enum has a case: none means the classpath lacks the annotation that lists them.
      case Nil   => Left(s"an enum whose cases are not listed: ${enumClass.displayFullName}")
      case cases =>
        Traversals.sequence(cases.map {
          case single: TermSymbol => carried(single).map(_ => None)
          case cls: ClassSymbol   =>
            for {
              below <- World.tree(cls)
              bound <- carried(cls)
            } yield Some(below -> env.copy(binders = cls.typeParams.zip(bound).toMap))
        })
    }
  }

  // The arguments a case of `parent` binds its own parameters to (`Sums.carried`).
  private def passed(parent: ClassSymbol, env: Env, what: String)(
      child: ClassSymbol | TermSymbol
  ): Either[String, List[Held]] =
    Sums
      // A parameter the clause hides (`C[A, M] extends P[A]`) is the value's own choice, which no
      // instantiation of the row gives: open, as a path's member is.
      .carried(
        child,
        parent,
        parent.typeParams.map(env.binders),
        Some(p => Held(EffectiveOmega, List(Unbound.Member(s"${child.name}.${p.name}", true))))
      )
      .toRight(s"$what that does not pass its own parameters on: ${child.displayFullName}")

  // A sealed family is the sum of its subtypes: an object is one value, a concrete class what it
  // stores, a sealed level below its own sum, each where its clause passes the family's parameters
  // on. A subtype whose construction always throws is never built and adds nothing (register
  // D26), and so is every subtype of a family whose own does. Every other form is a `Left` below.
  // (`Sums` reads the same families for the method side, with its own refusals.)
  private def family(tree: ClassDef, env: Env): Either[String, Held] =
    eachCase(tree)(subtype(tree.symbol, env)).map(Algebra.sum)

  private def eachCase[A](tree: ClassDef)(
      read: (ClassSymbol | TermSymbol) => Either[String, A]
  ): Either[String, List[A]] = {
    val parent = tree.symbol
    val name = parent.displayFullName
    val children = Sums.ownCases(world, parent).filterNot(_ == parent)
    // A family a class declares is one per instance of that class. An anonymous instance lists
    // the family itself; none listed for a family something extends means the classpath lacks the
    // annotation that lists them.
    // Estimate: the named cases alone, a lower bound, as the method side reads it (`Sums`).
    val anonymous = parent.sealedChildren.contains(parent)
    val unread = anonymous && cardinality.analysis.Estimates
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
    case _ if !World.inObjects(child) =>
      Left(s"a family with an inner or local subtype: ${parent.displayFullName}")
    case value: TermSymbol =>
      for {
        unbuilt <- value.moduleClass.fold(Right(false))(c =>
          World.tree(c).map(_ => world.unbuilt(c))
        )
        _ <- passed(parent, env, "a subtype")(value)
      } yield Held(if (unbuilt) NothingSize else UnitSize)
    case cls: ClassSymbol => classCase(parent, env, cls)
  }

  private def classCase(parent: ClassSymbol, env: Env, cls: ClassSymbol): Either[String, Held] =
    builtCase(parent, env, cls)(Held(NothingSize)) { (below, bound, inside) =>
      // A system's variable for a level that is not sealed is the open class it is elsewhere.
      if (Sums.isOpenLevel(world, cls)) family(below, inside)
      else
        env.system.fold(
          if (Shapes.isFamily(cls)) family(below, inside)
          else if (cls.isAbstractClass) tuple(List(cls), inside)
          else constructed(below, inside)
        )(variable(cls, bound))
    }

  // What `read` says of a class under `parent`, from its tree, its arguments and where its fields
  // are read; `none` where it is never built.
  private def builtCase[A](parent: ClassSymbol, env: Env, cls: ClassSymbol)(none: A)(
      read: (ClassDef, List[Held], Env) => Either[String, A]
  ): Either[String, A] =
    for {
      below <- World.tree(cls)
      bound <- passed(parent, env, "a subtype")(cls)
      inside = env.copy(
        binders = cls.typeParams.zip(bound).toMap,
        visiting = env.visiting + cls,
        written = Sums
          .carried(cls, parent, parent.typeParams.map(env.written.get))
          .toList
          .flatMap(cls.typeParams.zip(_).collect { case (p, Some(w)) => p -> w })
          .toMap
      )
      held <-
        if (world.unbuilt(cls)) Right(none)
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
      case level: ClassSymbol if Sums.isLevel(world, level) =>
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
  private def of(tpe: Type, env: Env): Either[String, Held] = tpe match {
    case by: ByNameType           => of(by.resultType, env)
    case annotated: AnnotatedType => of(annotated.typ, env)
    case repeated: RepeatedType   => of(repeated.elemType, env).map(_.map(Algebra.linear))
    case _: NothingType           => Right(Held(NothingSize))
    // A literal type has one value. A singleton is read as one too, which does not say that its
    // path denotes a value.
    case _: ConstantType         => Right(Held(UnitSize))
    case _: (TermRef | ThisType) => Right(Held(UnitSize, undecided = true))
    // A union adds its sides, once where both are one type. An intersection is its narrowest part,
    // the sum of the classes of the closed world whose instances are of every part, or, where every
    // part is an open template, any tuple of the members of all of them (`World.meet`).
    case or: OrType =>
      if (or.first.isSameType(or.second)) of(or.first, env)
      else both(or.first, or.second, env)(_ + _)
    case and: AndType =>
      Relations.narrowed(Relations.narrowest(Relations.conjuncts(and)))(of(_, env)) { several =>
        // An object is one value that is built (`World.meet`), as a family's object case is.
        Relations
          .met(world, several)(of(_, env), Held(UnitSize), identity)(record(several, _, env))
          .map(Algebra.sum)
      }
    case refined: RefinedType        => refinement(refined, env)
    case World.Named(ref, arguments) => named(ref, arguments, env)
    // A type lambda applied is its body at the arguments, as the compiler reduces it.
    case applied: AppliedType if applied.tycon.isInstanceOf[TypeLambda] => of(applied.dealias, env)
    case matched: MatchType                                             => matchType(matched, env)
    // An eta-expanded constructor (`[F[_]] =>> Applicative[F]`) is the constructor it expands.
    case PathTypes.Eta(constructor) => of(constructor, env)
    case other                      => Left(s"a type: ${other.showBasic}")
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
      OpenRecords
        .refined(world, refined, env.isValue)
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
      held <- tuple(classes, inside)
    } yield held

  // Each member read where it is written, with the type members a refinement fixes bound.
  private def tuple(classes: List[ClassSymbol], inside: Env, fixed: Map[String, Held] = Map.empty) =
    OpenRecords.held(world, classes, fixed)((tpe, owner, members) =>
      of(tpe, inside.copy(binders = inside.binders ++ members, site = owner))
    )

  private def both(left: Type, right: Type, env: Env)(f: (Size, Size) => Size) =
    for {
      l <- of(left, env)
      r <- of(right, env)
    } yield l.zip(r)(f)

  private def each(types: List[Type], env: Env): Either[String, List[Held]] =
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
            declared(c, sizes, env.copy(written = c.typeParams.zip(types.map(_ -> env)).toMap))
          case None => Left(s"a class of a dependency: ${c.displayFullName}")
        }
    }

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
    else unread(c).fold(concrete(c, arguments, env))(Right(_))

  // A class of the module whose values are not read: an enum case's class.
  private def unread(c: ClassSymbol): Option[Held] =
    Option.when(c.isEnum && c.isCaseClass)(
      Held(EffectiveOmega, List(Unbound.Refusal(s"enum case type not read: ${c.displayFullName}")))
    )

  private def concrete(c: ClassSymbol, arguments: List[Held], env: Env): Either[String, Held] =
    for {
      held <- env.system.fold(expand(c, arguments, env))(values =>
        if (inPlace(c, arguments, env)) expand(c, arguments, env)
        else variable(c, arguments)(values)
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
  private def expand(
      c: ClassSymbol,
      arguments: List[Held],
      env: Env,
      fixed: Map[String, Held] = Map.empty
  ): Either[String, Held] =
    World.tree(c).flatMap { tree =>
      val inside = env.copy(
        binders = c.typeParams.zip(arguments).toMap,
        visiting = env.visiting + c,
        input = false
      )
      if (c.isEnum) enumeration(tree, inside)
      else if (Shapes.isFamily(c)) familyOnce(tree, inside)
      else if (c.isAbstractClass) tuple(List(c), inside, fixed)
      else constructed(tree, inside)
    }

  // ---- recursion ----------------------------------------------------------------------------

  // A reading that reaches a class it is inside of is read again as a system of equations, one per
  // class of the module it names (`Equations.variable`), and solved as a least fixed point
  // (`Fixpoint`; docs/site/arithmetic/counting-data.md §8): least, widened to its tier where a cycle keeps
  // growing, and completed coinductively through the fields a constructor does not demand. A cycle
  // through a function's domain has no count, nor has one a lazy field leaves incomplete, one whose
  // widened value its own equation does not reach again (an intersection's bound, a factor of 0,
  // an instantiation it does not settle), or a class read with ever new
  // type arguments. The row's reasons are those of every class read; a definition's own row
  // (`self`) is its value in the system.
  private def solved(env: Env, self: Option[Instance] = None)(
      reading: Env => Either[String, Held]
  ): Either[String, Held] =
    reading(env) match {
      case Left(Stored.Reaches()) => system(env, self, reading)
      case read                   => read
    }

  private def system(
      env: Env,
      self: Option[Instance],
      reading: Env => Either[String, Held]
  ): Either[String, Held] = {
    def at(values: Values) = env.copy(system = Some(values))
    for {
      root <- reading(at(Values()))
      found <- discover(env, root)
      keys = ordered(found.keys)
      reaches = Fixpoint.reaches(found.view.mapValues(_.refs).toMap)
      _ <- keys
        .collectFirst {
          case k if found(k).domains.exists(to => to == k || reaches(to)(k)) =>
            s"recursion through a function's domain: ${k.cls.displayFullName}"
        }
        .toLeft(())
      nu <- lazily(found, env.observer)
      eqs = keys.map(k =>
        k -> ((values: Values) => settled(equation(env)(values)(k), NothingSize)(_.size))
      )
      values = Fixpoint.solve(eqs, Values(), nu, reaches)
      _ <- keys
        .collectFirst {
          case k if values.blocked.contains(k) => values.blocked(k).about(k.cls.displayFullName)
        }
        .toLeft(())
      // Every equation read again over the solved values: what it reads and its reasons.
      all <- Traversals.sequence(keys.map(k => equation(env)(values)(k).map(k -> _)))
      _ <- all
        .collectFirst {
          case (k, held) if values.value(k).larger(held.size) =>
            s"a recursion whose widening is not settled: ${k.cls.displayFullName}"
        }
        .toLeft(())
      read <- reading(at(values))
    } yield read
      .copy(size = self.filter(found.contains).fold(read.size)(values.value))
      .joined(all.map(_._2))
  }

  private type Found = Either[String, Map[Instance, Held]]

  // A class's equation, read as the system's reading (`like`) is: for a value row (`isValue`) or a
  // definition's, for an observer or not.
  private def equation(like: Env)(values: Values)(k: Instance): Either[String, Held] =
    expand(
      k.cls,
      k.arguments,
      Env(Map.empty, k.cls, isValue = like.isValue, observer = like.observer, system = Some(values))
    )

  // The classes a system reads from what `root` reads.
  private def discover(like: Env, root: Held): Found =
    ordered(root.refs)
      .foldLeft(Right(Map.empty): Found)((acc, k) => acc.flatMap(discovered(like)(k, _)))

  // The classes a system reads from `k` on, each with its equation read over empty values. A class
  // read with ever new type arguments (`N[A](n: Option[N[(A, A)]])`) would not end: one read with
  // more argument lists than `Equations.Instantiations` is refused, whatever order meets them.
  private def discovered(like: Env)(k: Instance, found: Map[Instance, Held]): Found =
    if (found.contains(k)) Right(found)
    else if (found.keys.count(_.cls == k.cls) >= Equations.Instantiations)
      Left(s"a class a system reads with ever new type arguments: ${k.cls.displayFullName}")
    else
      equation(like)(Values())(k).flatMap { held =>
        ordered(held.refs).foldLeft(Right(found.updated(k, held)): Found) { (acc, next) =>
          acc.flatMap(discovered(like)(next, _))
        }
      }

  // What the ν completion reads of a system (`Fixpoint.Lazy`): each concrete class's and enum's
  // constructors and a family's subtypes.
  private def lazily(
      found: Map[Instance, Held],
      observer: Option[Symbol]
  ): Either[String, Fixpoint.Lazy[Instance, Values]] =
    Traversals.sequence(found.keys.toList.map(k => constructors(k, observer).map(k -> _))).map {
      owned =>
        val arms = owned.collect { case (k, Some(arms)) => k -> arms }.toMap
        Fixpoint.Lazy(
          arms = arms.map((k, fields) => k -> fields.map(arm(found.keySet))),
          parents = found.collect { case (k, held) if !arms.contains(k) => k -> held.refs.toList }
        )
    }

  // A class's constructors as the ν completion reads them: an enum's cases (a value case has no
  // field) or a concrete class's own; a family has none, nor a class its builders build.
  private def constructors(
      k: Instance,
      observer: Option[Symbol]
  ): Either[String, Option[List[(List[Type], Env)]]] =
    World.tree(k.cls).flatMap { tree =>
      val inside = Env(k.cls.typeParams.zip(k.arguments).toMap, k.cls, observer = observer)
      if (k.cls.isEnum)
        cases(tree, inside).map(found => Some(found.map(_.fold(Nil -> inside)(fields.tupled))))
      // A family, or a class its builders build (`restricted`), is read through what it names.
      else if (Shapes.isFamily(k.cls) || built(tree)) Right(None)
      else Right(Some(List(fields(tree, inside))))
    }

  private def arm(keys: Set[Instance])(
      types: List[Type],
      env: Env
  ): Fixpoint.Arm[Instance, Values] = {
    val classified = types.map(tpe => tpe -> continuation(tpe, env, keys))
    val rest = classified.collect { case (tpe, None) => tpe }
    val (names, deferred) = Fixpoint.joined(rest.map(mentions(_, env)))
    Fixpoint.Arm(classified.flatMap(_._2), sized(rest, env), names, deferred)
  }

  // The classes of a system a field holds where its constructor demands them, and those it names
  // only under a by-name type or a function's result (a context function's included; a domain's
  // are demanded). A form not taken apart here (a match type, a wildcard argument, a refinement)
  // names its classes both ways, so a cycle through it is not completed but blocked.
  private def mentions(tpe: Type, env: Env): (Set[Instance], Set[Instance]) = {
    val all = names(tpe, env)
    val none = Set.empty[Instance]
    def joined(parts: List[Type]) = Fixpoint.joined(parts.map(mentions(_, env)))
    val (strict, deferred) = tpe.dealias match {
      case _: ByNameType                                                             => (none, all)
      case applied @ World.Applied(_, domain :+ result) if World.functional(applied) =>
        (domain.flatMap(names(_, env)).toSet, names(result, env))
      case World.Applied(_, parts) => joined(parts)
      case and: AndType            => joined(List(and.first, and.second))
      case or: OrType              => joined(List(or.first, or.second))
      // An opaque alias read inside its scope is not taken apart: blocked, as any other form.
      case ref: TypeRef if !ref.optSymbol.exists(World.opaque) => (all, none)
      case _                                                   => (all, all)
    }
    // A class the parts do not place (the applied class itself) is demanded.
    (strict ++ (all -- deferred), deferred)
  }

  // A field that continues a cycle where its constructor does not demand it (coinductive
  // completion, docs/site/arithmetic/counting-data.md §8): `=> X`, `=> Option[X]` and `() => X`
  // deterministically, a strict `Option[X]`, and `D => X` (not a context function) with a domain
  // that names no class of the system, where `X` is a class of the system named without arguments.
  private def continuation(
      tpe: Type,
      env: Env,
      keys: Set[Instance]
  ): Option[Fixpoint.Continuation[Instance, Values]] = {
    import Fixpoint.Continuation.Kind
    def instance(t: Type) = t match {
      case World.Named(ref, Nil) =>
        ref.optSymbol.collect { case c: ClassSymbol => Instance(c, Nil) }.filter(keys)
      case _ => None
    }
    def target(t: Type) = t match {
      case World.Applied("scala.Option", List(inner)) => instance(inner)
      case other                                      => instance(other)
    }
    def edge(kind: Kind, domain: List[Type])(to: Instance) =
      Fixpoint.Continuation(to, kind, sized(List(tpe), env), sized(domain, env))
    tpe.dealias match {
      case by: ByNameType => target(by.resultType).map(edge(Kind.Deterministic, Nil))
      case World.Applied(name, domain :+ result)
          if name.matches("scala\\.Function\\d+") && domain.forall(names(_, env).isEmpty) =>
        target(result).map(
          edge(if (domain.isEmpty) Kind.Deterministic else Kind.FunctionField, domain)
        )
      case World.Applied("scala.Option", List(inner)) =>
        instance(inner).map(edge(Kind.OptionBranch, Nil))
      case _ => None
    }
  }

  private def sized(types: List[Type], env: Env)(values: Values): Size =
    settled(each(types, env.copy(system = Some(values))), NothingSize)(Algebra.product(_).size)

  private def names(tpe: Type, env: Env): Set[Instance] =
    settled(of(tpe, env.copy(system = Some(Values()))), Set.empty[Instance])(_.refs)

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
  final private case class Env(
      binders: Map[Symbol, Held],
      site: Symbol,
      visiting: Set[ClassSymbol] = Set.empty,
      isValue: Boolean = false,
      input: Boolean = false,
      observer: Option[Symbol] = None,
      system: Option[Equations.Values] = None,
      written: Map[Symbol, (Type, Env)] = Map.empty
  )

  // A reading that reaches a class it is inside of, which `solved` reads again as a system: no
  // other refusal may start with these words.
  private object Reaches {
    private val words = "a definition that reaches itself: "
    def apply(c: ClassSymbol): String = words + c.displayFullName
    def unapply(why: String): Boolean = why.startsWith(words)
  }

  // Whether an alias's body, under its parameters, is a match type.
  private def matches(body: Type): Boolean = body match {
    case lambda: TypeLambda => matches(lambda.resultType)
    case _: MatchType       => true
    case _                  => false
  }

  private val EmptyTuple = """scala\.Tuple\$package\$?\.EmptyTuple""".r

}
