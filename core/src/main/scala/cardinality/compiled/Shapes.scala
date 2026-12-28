package cardinality.compiled

import scala.PartialFunction.{cond, condOpt}
import scala.collection.mutable

import cardinality.analysis.inhabitation.Inhabitation.{Head, Shape}
import cardinality.analysis.inhabitation.PolymorphicMembers
import cardinality.analysis.resolution.{LiteralTypes, StuckProjections}
import cardinality.analysis.{BuiltinTypes, Estimates, StdlibModel}
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Modifiers.{OpenLevel, Variance}
import tastyquery.Symbols.*
import tastyquery.Trees.*
import tastyquery.Types.*

/** Types as the method side reads them (slice S1; docs/plans/compiled-own-types.md, "Front end:
  * design and status"). A class the standard model holds is read by it, under its fully qualified
  * name (the compiler bound it, decision D3). A class of the module, and one of a dependency with
  * TASTy outside the standard library and the JDK (`World.readByDeclaration`; its bodies are not
  * read), is read by its declaration (`DeclaredClasses`; v1.md §2):
  *
  *   - a case class whose one parameter list is its whole product (no written parent, no member but
  *     a secondary constructor, no restricted field or constructor) is the product of its fields;
  *   - an enum and a sealed family are the sum of their cases (`Sums`);
  *   - a trait or class with only type members is one value;
  *   - any other class or trait is a capability record (`record`): the tuple of its public fields
  *     and of what its abstract members supply, a package over its unbounded abstract type members
  *     (`∃X. tuple`);
  *   - an opaque alias is one value outside the scope its representation is visible in (rule F),
  *     which every dependency's and the standard library's is (a named tuple, which the standard
  *     model reads under its own name, aside).
  *
  * A dependency's class without TASTy (Java, Scala 2) is read from its symbols
  * (`DependencyClasses`): the sum of its constants or children, the product of its primary
  * constructor's parameters, or a capability record (`Receivers.dependency`); a generic one is not
  * read yet.
  *
  * A literal type is its one constant, and a written `p.type` the one value p (`singleton`). A
  * union is the tagged sum of its alternatives where their values are told apart
  * (`Relations.union`), an intersection the meet of its parts (`Relations.intersection`), a match
  * type what the compiler reduces it to, on the arguments a class was named with (`Env.written`),
  * or a stuck projection's atom (`matchType`). Paths, refinements and the polymorphic identity are
  * read by `PathTypes`.
  *
  * A type that reaches itself is refused (`recursive type not read`), but for data made of sums,
  * products and sequences (`RecursiveData`). What the reading does not cover yet stays `Uncovered`,
  * each by its reason.
  */
final private[compiled] class Shapes(world: World, receivers: => Receivers)(using Context) {
  import Shapes.Env
  import Unread.{Refused, Uncovered}

  private val relations = new Relations(
    world,
    of,
    (c, member, env) =>
      Shapes.siteMember(env.site, c.displayFullName).exists(receivers.holds(c, member, _))
  )

  private val paths = new PathTypes(of, new Bounds(this).witness)
  private val expansions = new Expansions(Inhabited(world), () => closures.size + paths.named)

  /** The classes read by their declaration. */
  val classes = new DeclaredClasses(world, this, relations, expansions, receivers)
  import classes.declared

  /** The shape of `tpe` read from `env`'s site, its type parameters bound as `env` says. */
  // A value `preceding` (built before the measured declaration, capabilities C6a) is the one a
  // class written as the whole type names: what it is read through or holds is not.
  def of(tpe: Type, env: Env): Either[Unread, Shape] = {
    val parts = env.copy(preceding = false)
    PathTypes.follow(tpe) match {
      case by: ByNameType => of(by.resultType, parts)
      // `Nothing` is a type of its own in the tree, with no class to name.
      case _: NothingType              => standard("scala.Nothing", Nil).getOrElse(uncovered(tpe))
      case repeated: RepeatedType      => of(repeated.elemType, parts).map(Shape.Repeated(_))
      case env.Set(alias, at)          => of(alias, at)
      case world.Effects()             => Right(Shape.Product(Nil))
      case World.Named(ref, arguments) =>
        paths
          .existential(ref, arguments, env)
          .getOrElse(applied(arguments).flatMap(named(ref, _, env)))
      case witness: TypeParamRef =>
        env.argument(witness).fold(paths.witness(witness))((argument, at) => of(argument, at))
      case constant: ConstantType  => literal(constant).map(Shape.Singleton(_, None))
      case path: TermRef           => singleton(path, parts)
      case or: OrType              => relations.union(Relations.alternatives(or), parts)
      case and: AndType            => relations.intersection(Relations.conjuncts(and), parts)
      case matched: MatchType      => matchType(matched, parts)
      case refined: TypeRefinement => setting(refined, parts)
      // A refinement naming its own value (`T { type X = this.Y }`) is read as the refinement
      // is: what it fixes is read where a path selects it, as that path sees it.
      case recursive: RecType      => of(recursive.parent, parts)
      case refined: TermRefinement =>
        paths.polyFunction(refined, parts).getOrElse(uncovered(refined))
      case app: AppliedType => appliedWitness(app, parts)
      case other            => uncovered(other)
    }
  }

  // A constructor witness (`PathTypes.existential`) applied: an uninterpreted application over its
  // arguments, each read as the type it is (`key`).
  private def appliedWitness(app: AppliedType, env: Env): Either[Unread, Shape] =
    app.tycon match {
      case ref: TypeParamRef =>
        paths.witness(ref).flatMap {
          case Shape.Constructor(id) => applied(app.args).flatMap(rigid(id, _, env))
          case _                     => uncovered(app)
        }
      case _ => uncovered(app)
    }

  private def rigid(id: String, arguments: List[Type], env: Env): Either[Unread, Shape] =
    Traversals.sequence(arguments.map(key(_, env))).map(Shape.rigid(id, _))

  // A match type is what the compiler reduces it to; one stuck on an unbounded type parameter under
  // a single tuple projection (`A match { case (f, s) => f }`), without a bound, is the projection's
  // atom (`StuckProjections`, members MT3), and `Readings` refuses arities no instantiation meets. A
  // scrutinee that is a class's parameter is the argument the class was named with (`Env.written`).
  private def matchType(matched: MatchType, env: Env): Either[Unread, Shape] =
    (matched.scrutinee.dealias match {
      case ref: TypeRef => ref.optSymbol.filter(Shapes.binds(ref, _, env)).flatMap(env.written.get)
      // A scrutinee that is itself a match type scalac reduces is matched reduced.
      case inner: MatchType => PathTypes.trusted(inner).map(_ -> env)
      case _                => None
    }) match {
      case Some((argument, outer)) =>
        // Read with the binders of both sites, as a written constructor is (`bound`); the
        // argument's own parameters are the arguments of the site that wrote it, an earlier one.
        // A symbol the two sites bind apart (a class named again in its own argument, at another
        // one) is the argument's where the cases do not name it.
        env.under(outer).orElse(env.apart(outer, matched)) match {
          case None =>
            Left(Uncovered(s"a match type over a parameter bound again: ${matched.showBasic}"))
          case Some(both) =>
            matchType(
              MatchType(matched.bound, argument, matched.cases),
              both.copy(written = outer.written)
            )
        }
      case None =>
        (PathTypes.trusted(matched), matched.reduced) match {
          case (Some(reduced), _) => of(reduced, env)
          case (_, Some(_))       => uncovered(matched)
          case _                  =>
            val stuck = for {
              (arity, index) <- Shapes.projection(matched.cases)
              if matched.bound.isSameType(defn.AnyType)
              case ref: TypeRef <- Some(matched.scrutinee.dealias)
              // An unbounded type parameter, or an abstract member of a path (`p.X`).
              read <- Shapes
                .rigidParameter(ref)
                .filter(Shapes.binds(ref, _, env))
                .fold(paths.member(ref, env))(env.binding)
                .toOption
              case Shape.Atom(id) <- Some(read)
            } yield Shape.Atom(StuckProjections.Projection(arity, index, id))
            stuck
              .orElse(key(matched.scrutinee, env).toOption.flatMap(opaque(matched, _)))
              .toRight(Uncovered(s"a type: ${matched.showBasic}"))
        }
    }

  // Estimate: a match type no reduction reads, one opaque value of its cases, without the name this
  // site gives the scrutinee, over the scrutinee's key.
  private def opaque(matched: MatchType, scrutinee: Shape): Option[Shape] = {
    val shown = matched.showBasic
    val cases = shown.stripPrefix(s"(${matched.scrutinee.showBasic}")
    Estimates.fallback(s"a guess, a match type read as one opaque value: $shown")(
      Shape.Applied(Head.Nominal(cases), List(scrutinee))
    )
  }

  // A literal type's one value, named by `LiteralTypes` (the report's spelling); a floating
  // zero is read too, since the compiled constant keeps its sign.
  private def literal(constant: ConstantType): Either[Unread, String] =
    LiteralTypes.identity(constant.value.value).toRight(Uncovered(s"a type: ${constant.showBasic}"))

  // A written `p.type` has the one value p (v1.md §2): its goal is terminal. A method's parameter
  // is that value of its declared type, under the identity its binding has (`Readings`). A static
  // object that is built is one value whatever it holds (`World.oneObject`): its members are code
  // every body reaches without it. So is any other static path (a value of the standard library, an
  // enum's value case), under its own name. A constructor's `val`, a local value and a path through an instance are not
  // read yet.
  private def singleton(path: TermRef, env: Env): Either[Unread, Shape] =
    path.optSymbol match {
      case Some(term: TermSymbol) if term.owner.isTerm =>
        (term.owner, term.declaredType) match {
          case (method: TermSymbol, declared: Type) if PathTypes.methodParameter(term) =>
            of(declared, env).map(read =>
              Shape.Singleton(s"${method.displayFullName}.${term.name}", Some(read))
            )
          case _ => uncovered(path)
        }
      case Some(term: TermSymbol) if World.inObjects(term) =>
        Either.cond(
          term.moduleClass.isEmpty || world.oneObject(path, env.site),
          Shape.Singleton(s"path:${term.displayFullName}", None),
          Refused(s"singleton module member environment not resolved: ${term.name}")
        )
      case _ => uncovered(path)
    }

  private def applied(arguments: List[TypeOrWildcard]): Either[Unread, List[Type]] =
    World.proper(arguments).left.map(Uncovered(_))

  // A type as an argument of an uninterpreted application: its identity, not its values. A
  // binder is its atom, its constructor or an application of one; one standing for a written
  // constructor is the type written. A class or an opaque alias is its name over its arguments'
  // keys (an alias is followed first: `Id[A]` is `A`); a literal type, its constant. A binder bound
  // to a value's shape, and any other form, is not read.
  private[compiled] def key(tpe: Type, env: Env): Either[Unread, Shape] =
    keyOf(tpe, env).map { key =>
      keyed
        .getOrElseUpdate(env.site, mutable.LinkedHashMap.empty)
        .getOrElseUpdate(key, (tpe, env.copy(visiting = Set.empty, tied = false)))
      key
    }

  // The type each key met names, by the site that reads it: what a site may see decides a type's
  // values.
  private val keyed = mutable.Map.empty[Symbol, mutable.LinkedHashMap[Shape, (Type, Env)]]

  /** The values of the type a key names at `site`, where they are read. */
  def values(site: Symbol)(key: Shape): Option[Shape] =
    naming(site, key).flatMap((tpe, env) => of(tpe, env).toOption)

  // The type a key names at `site`: one met there, or one written nowhere, which an instance makes
  // of a type met there (`opt[A](fa: F[A]): F[Option[A]]` at `B` makes `Option[B]`).
  private[compiled] def naming(site: Symbol, key: Shape): Option[(Type, Env)] =
    keyed.get(site).flatMap { met =>
      met.get(key).orElse {
        val size = met.size
        absent.get((site, key)) match {
          case Some(`size`) => None
          case _            =>
            val found = met.toList.iterator.flatMap(instance(site, key, _, _)).nextOption()
            if (found.isEmpty) absent((site, key)) = size
            found
        }
      }
    }

  // The keys no type met at a site names, with how many types the site had met: a key's parts are
  // looked for again under every type that may hold them.
  private val absent = mutable.Map.empty[(Symbol, Shape), Int]

  // A type met as `pattern`, its type parameters read as what `key` has in their places; the new
  // reading must name `key`, so a parameter reached by another way leaves it unread.
  private def instance(site: Symbol, key: Shape, pattern: Shape, met: (Type, Env)) = {
    val (tpe, env) = met
    val own = env.binders.collect { case (p: TypeParamSymbol, Shape.Atom(id)) => p -> id }
    for {
      _ <- Option.when(pattern.isInstanceOf[Shape.Applied])(())
      fixed <- PolymorphicMembers.matching(pattern, key, own.values.toSet)
      read <- Traversals.defined(own.toList.collect {
        case (p, id) if fixed.contains(id) => standing(site, fixed(id)).map(p -> _)
      })
      at = env.copy(
        binders = env.binders ++ read.map((p, held) => p -> held._1),
        written = env.written -- read.map(_._1) ++ read.flatMap((p, held) => held._2.map(p -> _))
      )
      _ <- this.key(tpe, at).toOption.filter(_ == key)
    } yield (tpe, at)
  }

  // What a type parameter standing for the type `key` names holds, and that type; a parameter's
  // own key is its atom.
  private def standing(site: Symbol, key: Shape): Option[(Shape, Option[(Type, Env)])] = key match {
    case atom: Shape.Atom => Some((atom, None))
    case _                =>
      naming(site, key).flatMap((tpe, env) => of(tpe, env).toOption.map((_, Some((tpe, env)))))
  }

  private def keyOf(tpe: Type, env: Env): Either[Unread, Shape] = PathTypes.follow(tpe) match {
    case constant: ConstantType      => literal(constant).map(LiteralTypes.nominal)
    case env.Set(alias, at)          => key(alias, at)
    case World.Named(ref, arguments) => applied(arguments).flatMap(namedKey(tpe, ref, _, env))
    case ref: TypeParamRef           =>
      // A polymorphic function's own parameter is its atom, as a method's is.
      env
        .argument(ref)
        .fold(if (paths.polymorphic(ref)) paths.witness(ref) else uncovered(ref))((argument, at) =>
          key(argument, at)
        )
    case PathTypes.Eta(constructor)                   => key(constructor, env)
    case or: OrType if or.first.isSameType(or.second) => key(or.first, env)
    case other                                        => uncovered(other)
  }

  // `tpe`, which names `ref` over the arguments `proper`, as a key.
  private def namedKey(tpe: Type, ref: TypeRef, proper: List[Type], env: Env) =
    ref.optSymbol match {
      case Some(binder) if Shapes.binds(ref, binder, env) => binderKey(ref, binder, proper, env)
      case Some(_) if PathTypes.undefined(ref).nonEmpty   =>
        nominal(PathTypes.undefined(ref).mkString, proper, env)
      // An opaque alias seen inside its scope is its representation (rule F).
      case Some(alias: TypeMemberSymbol) if World.owners(env.site).contains(alias.owner) =>
        alias.typeDef match {
          case TypeMemberDefinition.OpaqueTypeAlias(_, body) => key(body.appliedTo(proper), env)
          case _                                             => uncovered(tpe)
        }
      // A static class or opaque alias is the same type at every use; one reached through a
      // value's path, and an abstract type member, may differ per path: not read.
      case Some(named @ (_: ClassSymbol | _: TypeMemberSymbol)) if Shapes.static(named) =>
        nominal(named.displayFullName, proper, env)
      // An abstract type member on a parameter's path is that path's own type (`p.X`).
      case Some(_: TypeMemberSymbol) if proper.isEmpty => paths.key(ref, env)
      case _                                           => uncovered(tpe)
    }

  private def nominal(name: String, proper: List[Type], env: Env) =
    Traversals.sequence(proper.map(key(_, env))).map(Shape.Applied(Head.Nominal(name), _))

  private def binderKey(ref: TypeRef, binder: Symbol, proper: List[Type], env: Env) =
    Shapes
      .binding(ref, binder, env)
      .flatMap((_, proper) match {
        // A written constructor used whole is the type written, in its own scope.
        case (Shape.Constructor(id), Nil) if closures.contains(id) =>
          val (written, outer) = closures(id)
          key(written, outer)
        // A binder's own atom or constructor, or an application of one, is its identity. A
        // class's parameter bound to another shape holds the values of its argument, and two
        // types with one shape are two types: not read as a key.
        case (
              shape @ (Shape.Atom(_) | Shape.Constructor(_) | Shape.Applied(Head.Rigid(_), _)),
              _
            ) =>
          bound(ref, shape, proper, env, key)
        // One bound to the type written for it (a class's argument, a proof's side) is that type.
        case _ if proper.isEmpty && env.written.contains(binder) =>
          val (written, at) = env.written(binder)
          key(written, at.copy(written = at.written - binder))
        case _ =>
          Left(Uncovered(s"a class's parameter bound to a value, as a type: ${ref.showBasic}"))
      })

  private def uncovered(tpe: Type): Either[Unread, Shape] =
    Left(Uncovered(s"a type: ${tpe.showBasic}"))

  // What the standard model says of a name it holds: a refusal of its own is for good, not left to
  // a later slice.
  // An array whose element's runtime class the definition holds (`Env.tagged`) is the sequence of
  // its elements, whatever the element: an array of it is built as any other (`Array.copyOf`).
  private def standard(
      name: String,
      arguments: List[Shape],
      tagged: Set[Shape] = Set.empty
  ): Option[Either[Unread, Shape]] =
    (name, arguments) match {
      case ("scala.Array", List(element)) if tagged(element) => Some(Right(Shape.Repeated(element)))
      case _ => BuiltinTypes.known(name, arguments).map(_.left.map(Refused(_)))
    }

  private def named(ref: TypeRef, arguments: List[Type], env: Env): Either[Unread, Shape] =
    ref.optSymbol match {
      case Some(parameter) if Shapes.binds(ref, parameter, env) =>
        Shapes.binding(ref, parameter, env).flatMap(bound(ref, _, arguments, env, of))
      case Some(symbol) => bySymbol(ref, symbol, arguments, env)
      // A member a refinement declares (`p: { type X }`) has no symbol.
      case None if arguments.isEmpty => paths.member(ref, env)
      case None                      => uncovered(ref)
    }

  private def bySymbol(ref: TypeRef, symbol: Symbol, arguments: List[Type], env: Env) =
    symbol match {
      // An evidence type compares its arguments as types, and two types of the program with one
      // shape are two types: their shapes are not read there.
      case _ if env.nominal && world.shaped(symbol) =>
        Left(Uncovered(s"a type of the module in an evidence type: ${symbol.displayFullName}"))
      case c: ClassSymbol =>
        ofClass(c, arguments, env, own = PathTypes.own(ref, c, env.site))
      // A type a pattern binds (`case p: C[?]`'s `_$1`), unbounded: a parameter of no method's
      // signature, abstract in its clause, a type of its own as a package's witness is.
      case local: LocalTypeParamSymbol if arguments.isEmpty && patternBound(local) =>
        Right(Shape.Atom(s"pattern:${local.owner.displayFullName}#${local.name}"))
      case alias: TypeMemberSymbol =>
        alias.typeDef match {
          case TypeMemberDefinition.OpaqueTypeAlias(_, body) => opaque(alias, body, arguments, env)
          case _ if PathTypes.undefined(ref).nonEmpty        => unfixed(ref, arguments, env)
          case _ => paths.member(ref, env).flatMap(bound(ref, _, arguments, env, of))
        }
      case _ => uncovered(ref)
    }

  // A type of an object that no code defines is one value, but for the collections the model names.
  private def unfixed(ref: TypeRef, arguments: List[Type], env: Env): Either[Unread, Shape] =
    PathTypes.undefined(ref).filter(StdlibModel.Foreign) match {
      case Some(name) => Traversals.each(arguments)(of(_, env)).flatMap(standard(name, _).get)
      case None       => Right(Shape.Product(Nil))
    }

  private def patternBound(local: LocalTypeParamSymbol): Boolean =
    Shapes.unbounded(local.declaredBounds) && local.owner.tree.forall {
      case d: DefDef => !Shapes.typeParameters(d).contains(local)
      case _         => true
    }

  // An open template refined by types for its abstract type members is its record with each
  // member that names one read as that type (docs/research/type-members.md, M6); any other
  // refinement is `PathTypes.refinement`'s.
  private def setting(refined: TypeRefinement, env: Env): Either[Unread, Shape] =
    SetMembers.of(world, refined) match {
      case None                      => paths.refinement(refined, env)
      case Some((c, arguments, set)) =>
        ofClass(c, arguments, env, set.map((member, tpe) => member -> (tpe, env)))
          .fold(why => paths.refinement(refined, env).left.map(_ => why), Right(_))
    }

  private def ofClass(
      c: ClassSymbol,
      arguments: List[Type],
      whole: Env,
      fixed: Map[Symbol, (Type, Env)] = Map.empty,
      own: Boolean = false
  ): Either[Unread, Shape] = {
    // The members left out are the class's own, none of its arguments'.
    val env = whole.copy(omitted = Set.empty)
    // A context function is a function: only implicit search tells its argument apart.
    val library =
      world.library(c).map(_.replaceFirst("^scala\\.ContextFunction", "scala.Function"))
    val inside = if (library.exists(Shapes.Evidence)) env.copy(nominal = true) else env
    val higher = c.typeParams.map(_.declaredBounds.high.isInstanceOf[TypeLambda])
    val shapes =
      arguments.zipWithIndex.map((a, i) =>
        argument(a, higher.lift(i).contains(true), inside.copy(preceding = false))
      )
    // A class nested in the one being read has the types a refinement sets there (`this.T`).
    val writing = written(c, arguments, env)
      .copy(fixed = if (own) env.fixed else fixed, omitted = whole.omitted)
    def related(why: Unread) =
      library.filter(Shapes.Evidence).flatMap(evidence(_, arguments, env)).toRight(why)
    Traversals.sequence(shapes) match {
      case Right(read) =>
        library
          .flatMap(standard(_, read, env.tagged))
          .map(_.fold(related, Right(_)))
          .getOrElse(
            if (world.readByDeclaration(c)) declared(c, read, writing, own)
            else elsewhere(c, arguments, env)
          )
      // A record or plain class of the module whose argument does not read is read with the
      // one-valued `Shape.Product(Nil)` in that argument's place and its reason in `Env.unread`,
      // which `binding` prefers wherever the class's value reads the parameter: a class whose
      // value ignores it is counted. Any refusal keeps the argument's reason. An enum or a sealed
      // family is not read so: its cases read its arguments.
      case Left(why) if ownRecord(c) =>
        val unread = c.typeParams.zip(shapes).collect { case (p, Left(reason)) => p -> reason }
        val partial = writing.copy(unread = writing.unread ++ unread)
        declared(c, shapes.map(_.getOrElse(Shape.Product(Nil))), partial, own).left.map(_ => why)
      case Left(why) => related(why)
    }
  }

  // A proof between two types that have no identity as shapes, by their keys: of one type, it
  // carries nothing; between two types of classes alone, it carries nothing or has no value;
  // beside a type whose only proofs are the ones supplied (`free`), it relates the two keys
  // (`EvidenceAnalysis`). Any other is not read: the keys do not tell which declared type is below
  // which, nor what a bound says of its parameter.
  private def evidence(name: String, sides: List[Type], env: Env): Option[Shape] = {
    val equality = name.endsWith("=:=")
    sides.map(standing(_, env)) match {
      // Two types of classes alone are related or not wherever they are written.
      case List(left, right) if Shapes.ground(left) && Shapes.ground(right) =>
        val related = if (equality) left.isSameType(right) else left.isSubType(right)
        Some(if (related) Shape.Product(Nil) else Shape.Sum(Nil))
      case _ =>
        Traversals.sequence(sides.map(key(_, env))).toOption.collect {
          case List(left, right) if left == right                          => Shape.Product(Nil)
          case List(left, right) if List(left, right).exists(free(_, env)) =>
            Shape.Evidence(left, right, equality)
        }
    }
  }

  /** What says that a class's arguments are one type, or a type (`Equalities`). */
  val equalities = new Equalities(this)

  // The type a class's parameter was named with, any other type itself.
  private[compiled] def standing(tpe: Type, env: Env): Type =
    Some(tpe)
      .collect { case ref: TypeRef => ref }
      .flatMap(ref => ref.optSymbol.filter(Shapes.binds(ref, _, env)))
      .flatMap(p =>
        env.written.get(p).map((named, at) => (named, at.copy(written = at.written - p)))
      )
      .fold(tpe)(standing(_, _))

  // A type whose only proofs are the ones supplied: a type parameter without bounds, or a wildcard's
  // witness bounded by such types alone, whose package supplies the proofs.
  private[compiled] def free(key: Shape, env: Env): Boolean = env.binders.exists {
    case (p: TypeParamSymbol, `key`) =>
      Shapes.unbounded(p.declaredBounds) && Shapes.binder(p.owner, p).contains(key)
    case _ => false
  } || paths
    .bounds(key)
    .exists(_.forall {
      case Shape.Evidence(left, right, _) =>
        List(left, right).filterNot(_ == key).forall(free(_, env))
      case _ => false
    })

  // The environment a class's declaration is read in: its parameters bound to the arguments written.
  private def written(c: ClassSymbol, arguments: List[Type], env: Env) =
    env.copy(written = env.written ++ c.typeParams.zip(arguments.map(_ -> env)))

  private def ownRecord(c: ClassSymbol): Boolean =
    world.ofModule(c) && !c.isEnum && !Shapes.isFamily(c)

  // A class the standard model does not hold that is not read by its declaration: from its symbols;
  // one of the standard library, estimated (`Fallbacks.standard`).
  private def elsewhere(c: ClassSymbol, arguments: List[Type], env: Env) =
    if (World.standard(c))
      Fallbacks
        .standard(c.displayFullName, arguments.map(key(_, env)))
        // The type is met as a key, so a proof beside it knows it for one opaque value.
        .map { opaque =>
          if (Shapes.static(c)) { val _ = key(c.staticRef.appliedTo(arguments), env) }
          opaque
        }
        .toRight(Uncovered(s"a class of a dependency: ${c.displayFullName}"))
    else withoutTasty(c, env)

  // The type constructors written as type arguments (`Functor[[X] =>> Either[E, X]]`,
  // `Functor[List]`), each kept with the environment it was read in, by the token that stands for
  // it. A token is never a key: a key reads the written type instead.
  private val closures = scala.collection.mutable.Map.empty[String, (Type, Env)]

  // A class's type argument is read as a type's shape. For a parameter that takes a type
  // constructor, it is that constructor instead: a binder's own if it reads as one, otherwise the
  // written type kept as a closure.
  private def argument(tpe: Type, higher: Boolean, env: Env): Either[Unread, Shape] =
    of(tpe, env) match {
      case read @ Right(Shape.Constructor(_)) => read
      case read if !higher                    => read
      case _                                  =>
        val token = s"closure:${closures.size}"
        closures(token) = (tpe, env)
        Right(Shape.Constructor(token))
    }

  // A binder applied to arguments: what it stands for, read as a value (`of`) or as a type (`key`).
  private def bound(
      ref: TypeRef,
      shape: Shape,
      arguments: List[Type],
      env: Env,
      read: (Type, Env) => Either[Unread, Shape]
  ): Either[Unread, Shape] =
    (shape, arguments) match {
      case (_, Nil) => Right(shape)
      // A binder that stands for a written constructor (`[X] =>> Either[E, X]`, `List`) is that
      // constructor applied to the arguments, read with the binders of both the site that wrote
      // it and the site that applies it. Where one symbol is bound differently at the two sites (a
      // class's parameter passed back to the class), a written lambda's body is read at the site
      // that wrote it alone, each of its parameters the argument read where it is applied
      // (`Env.applied`); any other constructor is refused.
      case (Shape.Constructor(id), applied) if closures.contains(id) =>
        val (written, outer) = closures(id)
        (env.under(outer), PathTypes.follow(written)) match {
          case (Some(both), _) => read(written.appliedTo(applied), both)
          case (None, lambda: TypeLambda) if lambda.paramRefs.sizeIs == applied.size =>
            read(lambda.resultType, env.within(outer, lambda, applied))
          case _ =>
            Left(Uncovered(s"a written constructor over a parameter bound again: ${ref.showBasic}"))
        }
      // A higher-kinded binder applied is an uninterpreted application over its arguments,
      // each read as the type it is (`key`), not as its values.
      case (Shape.Constructor(id), applied) =>
        rigid(id, applied, env)
      case _ =>
        Left(
          Uncovered(s"an applied type parameter not read as a constructor: ${ref.showBasic}")
        )
    }

  // Rule F: outside the scope its representation is visible in (its owner), an opaque alias is one
  // value; inside, it is its representation. No measured site is inside a dependency's scope.
  // The standard library's are read by the standard model where it holds them, else one value
  // (`PathTypes.standard`).
  private def opaque(
      alias: TypeMemberSymbol,
      body: Type,
      arguments: List[Type],
      env: Env
  ): Either[Unread, Shape] =
    if (World.standard(alias)) paths.standard(alias, arguments, env)
    else if (!World.owners(env.site).contains(alias.owner)) Right(Shape.Product(Nil))
    // The compiler refuses an alias that refers to itself: a cycle passes through a class.
    else of(body.appliedTo(arguments), env)

  // A dependency's class without TASTy (Java, Scala 2), read from its symbols: a sum of its
  // constants or its children, the product of its primary constructor's parameters, or a record
  // of what its members supply (`Receivers.dependency`). A generic one and what the symbols do not
  // say are not read yet.
  private def withoutTasty(c: ClassSymbol, env: Env): Either[Unread, Shape] = {
    import DependencyClasses.Declared
    // What a field or member of the value holds may be built after it: only the value itself is
    // `preceding`, as in a record of the module.
    val inside = env.copy(visiting = env.visiting + c, preceding = false)
    def field(symbol: TermSymbol) = symbol.declaredType match {
      case tpe: Type => of(tpe, inside)
      case _         => Left(Uncovered(s"a parameter of a method type: ${symbol.name}"))
    }
    if (expansions.visiting(c, env)) expansions.recursive(c)
    else if (c.typeParams.nonEmpty)
      Left(Uncovered(s"a generic class without TASTy: ${c.displayFullName}"))
    else
      world.withoutTasty(c).left.map(why => Uncovered(s"a class of a dependency: $why")).flatMap {
        case Declared.Sum(cases) =>
          Traversals
            .sequence(cases.map {
              case child: ClassSymbol if !child.isModuleClass =>
                withoutTasty(child, inside)
              case _ => Right(Shape.Product(Nil))
            })
            .map(Shape.Sum(_))
        case Declared.Fields(_, fields) =>
          Traversals.sequence(fields.map(field)).map(Shape.Product(_))
        case record: Declared.Record =>
          val refused = Shapes.unread(c.displayFullName)
          for {
            _ <- refused(!World.ownSelf(c), "with a self type")
            _ <- refused(
              Shapes.abstractType((c :: World.ancestors(c)).flatMap(_.declarations)),
              "with an abstract type member"
            )
            _ <- refused(
              Shapes.clash(c, env.site),
              "with a member named like the measured definition"
            )
            site <- Shapes.siteMember(env.site, c.displayFullName)
            // A class whose constructor the site may not call holds what its scope builds.
            _ <- refused(
              c.declarations.exists {
                case k: TermSymbol => World.isConstructor(k) && !World.callable(k, site)
                case _             => false
              },
              "with a restricted constructor"
            )
            held <- receivers.dependency(c, record, site, inside)
          } yield Shape.Product(held)
      }
  }

  /** A class of the module as the receiver of a member written in it: its type parameters are the
    * atoms `env` binds them to. A final one the standard model reads is its value there too.
    */
  def receiver(c: ClassSymbol, env: Env): Either[Unread, Shape] =
    Traversals
      .sequence(c.typeParams.map { binder =>
        if (env.binds(binder)) env.binding(binder)
        else Left(Uncovered(s"a type parameter not bound: ${binder.name}"))
      })
      .flatMap(arguments =>
        world.valued(c).flatMap(standard(_, arguments)).getOrElse(declared(c, arguments, env))
      )

  /** What a member a subclass supplies gives a body that holds the instance (`where` names that
    * instance in a reason): a value of its type, or one function from all of a method's parameters
    * to its result; an abstract given with a `using` clause is such a method (not a value of its
    * result type). A one-valued result (`Unit`, an opaque type outside its scope) supplies nothing,
    * whatever its inputs: every body builds it without the member.
    */
  def member(member: ValOrDefDef, where: String, env: Env): Either[Unread, Option[Shape]] =
    Shapes.unreadMember(member) match {
      case Left(what) => Left(Uncovered(s"$what among the members of $where: ${member.name}"))
      case _ if member.symbol.isInline => inlineMember(member, where, env)
      case _                           => supplied(member, env)
    }

  private def inlineMember(member: ValOrDefDef, where: String, env: Env) =
    (member, Shapes.inlineSite(env.site)) match {
      // Each implementation of a deferred `inline val` is a constant of its own.
      case (value: ValDef, true) =>
        Left(Uncovered(s"a deferred inline value of $where: ${value.name}"))
      case (_, true) => supplied(member, env)
      // A deferred inline member is called from inline code alone: the compiler rejects a call of
      // it from any other body, to which it supplies nothing. But the instance exists only where
      // some class implements it: a type built from nothing (its atoms rigid) constrains nothing;
      // any other may empty the environment (`inline def neg: A => Nothing` beside an `a: A`),
      // which is not decided.
      case (_, false) =>
        supplied(member, env).flatMap { shape =>
          Either.cond(
            shape.forall(Readings.count(Nil, _).atLeast(1)),
            None,
            Uncovered(s"a deferred inline member whose type may be empty: ${member.name}")
          )
        }
    }

  private def supplied(member: ValOrDefDef, env: Env): Either[Unread, Option[Shape]] =
    member match {
      case value: ValDef => of(value.tpt.toType, env).map(Some(_))
      // A capability's parameter is an argument its caller passes, named or not.
      case method: DefDef =>
        Capabilities.method(method.symbol, Shapes.typeParameters(method), env)(
          inside => of(method.resultTpt.toType, inside),
          inputs(Shapes.parameters(method), _)
        )
    }

  /** A class's constructor parameters, read with its type parameters bound to `arguments`: the
    * constructor's own copies of them, which its parameter types name, and the class's.
    */
  def inputs(parameters: List[ValDef], env: Env): Either[Unread, List[Shape]] =
    Traversals.sequence(parameters.map(parameter => of(parameter.tpt.toType, env)))

}

private[compiled] object Shapes {

  /** How the method side refuses a class it is reading again. */
  val Recursive = "recursive type not read: "

  /** Why a record is not read: a constructor parameter it does not show. */
  val NoField = "with a parameter that is no public field"

  /** How a type reads in an environment: `Shapes.of`, which its helpers are given. */
  type Reading = (Type, Env) => Either[Unread, Shape]

  /** What a type is read in (`ShapeEnv`). */
  type Env = ShapeEnv
  val Env: ShapeEnv.type = ShapeEnv

  private val Unbounded = "a guess, a bounded higher-kinded parameter read without its bound"
  private val Invariant = "a guess, a variant higher-kinded parameter read as invariant"

  // The types whose arguments are compared as types.
  private val Evidence = Set("scala.<:<", "scala.=:=")

  // Whether a type names classes and nothing else: no parameter, path, opaque type or wildcard.
  def ground(tpe: TypeOrWildcard)(using Context): Boolean = tpe match {
    case named: Type =>
      named.dealias.isInstanceOf[NothingType] || World.Named.unapply(named.dealias).exists {
        (ref, arguments) =>
          ref.optSymbol.exists(_.isClass) && arguments.forall(ground)
      }
    case _ => false
  }

  /** Whether what is in a class at `pinned` in a slot is in it at `argument`: where each type names
    * classes alone, as the compiler relates them.
    */
  def admits(variance: Variance, argument: Type, pinned: Type)(using Context): Option[Boolean] =
    Option.when(ground(argument) && ground(pinned))(variance match {
      case Variance.Invariant     => argument.isSameType(pinned)
      case Variance.Covariant     => pinned.isSubType(argument)
      case Variance.Contravariant => argument.isSubType(pinned)
    })

  /** What a type parameter of a measured definition or a receiver stands for, its identity being
    * its owner's name and its own: one atom where any type instantiates it; a rigid constructor
    * where any invariant type constructor does (`F[_]`, `F[_[_]]`), applied as an uninterpreted
    * head over its arguments' identities (`key`). A proper parameter with bounds is an atom too,
    * its bounds being proofs beside it (`Bounds`). A constructor with a bound, or with a variance
    * on a parameter of its own, is refused (hkt: a bound or a variance constrains which
    * constructors instantiate it).
    */
  def binder(owner: Symbol, parameter: TypeParamSymbol, copies: List[Symbol] = Nil)(using
      Context
  ): Either[Unread, Shape] = {
    val bounds = parameter.declaredBounds
    val id = s"${owner.displayFullName}[${parameter.name}]"
    // Estimate: read as any invariant constructor, a guess.
    def guessed(why: String, guess: String) = Left(
      Unread.Guessed(
        s"$why: ${parameter.name}",
        s"$guess: ${parameter.name}",
        Shape.Constructor(id)
      )
    )
    if (proper(bounds)) Right(Shape.Atom(id))
    // Its bound's capabilities are left unused, and its bound may leave out instantiations that tell
    // two bodies apart.
    else if (!plain(bounds))
      guessed("bounded higher-kinded parameter requires its bound's capabilities", Unbounded)
    // A class's parameter keeps its variance on the constructor's copy of it. An upcast between two
    // of its applications is left out.
    else if ((parameter :: copies).exists(Shapes.variant))
      guessed("variant higher-kinded parameter requires subtyping between applications", Invariant)
    // A class's `+F[_]` relates the class's types, not two applications of `F`.
    else Right(Shape.Constructor(id))
  }

  // Bounds that say nothing: `Nothing` below and `Any` above, or for a constructor a type lambda
  // over parameters whose bounds say nothing in turn. Read from the bounds, not from what is
  // written: `F[_] <: Any` says nothing.
  private def plain(bounds: TypeBounds)(using Context): Boolean = {
    def top(tpe: Type): Boolean = tpe match {
      case lambda: TypeLambda => lambda.paramTypeBounds.forall(plain) && top(lambda.resultType)
      case other              => other.isSameType(defn.AnyType)
    }
    def bottom(tpe: Type): Boolean = tpe match {
      case lambda: TypeLambda => bottom(lambda.resultType)
      case other              => other.isSameType(defn.NothingType)
    }
    top(bounds.high) && bottom(bounds.low)
  }

  // What a reference names that the environment binds: a type parameter, or an abstract type
  // member on the instance of a receiver that holds it (`this.T`, `Receivers.typeMember`'s id, each
  // instance its own where two hold one declaration), never one reached through another path.
  private def holding(ref: TypeRef, binder: Symbol, env: Env)(using
      Context
  ): Option[Either[Unread, Shape]] = (binder, ref.prefix) match {
    case (_: TypeMemberSymbol, self: ThisType) =>
      val id = s"${self.cls.displayFullName}#${binder.name}"
      (env.binders.get(binder) ++ env.held)
        .find(shape => shape == Shape.Atom(id) || shape == Shape.Constructor(id))
        .map(Right(_))
        .orElse(env.unread.get(binder).map(Left(_)))
    case (_: TypeMemberSymbol, _) => None
    case _                        => Option.when(env.binds(binder))(env.binding(binder))
  }

  private def binds(ref: TypeRef, binder: Symbol, env: Env)(using Context): Boolean =
    holding(ref, binder, env).isDefined

  // What a reference `binds` names (its callers have asked).
  private def binding(ref: TypeRef, binder: Symbol, env: Env)(using
      Context
  ): Either[Unread, Shape] = holding(ref, binder, env).getOrElse(env.binding(binder))

  export TypeBoundsFacts.*

  /** A constructor's or method's own type parameters: a constructor's are copies of its class's.
    */
  def typeParameters(method: DefDef): List[Symbol] =
    method.paramLists.flatMap(_.toOption.toList.flatten).map(_.symbol)

  /** A constructor's or method's value parameters, clause after clause. */
  def parameters(method: DefDef): List[ValDef] =
    method.paramLists.flatMap(_.left.toOption.toList.flatten)

  /** A class written `final`: the closed world's finality is `World.extended`'s to say. */
  def isFinal(c: ClassSymbol): Boolean = c.openLevel == OpenLevel.Final

  private def static(named: Symbol): Boolean = named match {
    case member: TypeMemberSymbol => World.inObjects(member) && member.isOpaqueTypeAlias
    case _                        => World.inObjects(named)
  }

  // Whether the measured definition is inline.
  private def inlineSite(site: Symbol): Boolean =
    cond(site) { case term: TermSymbol => term.isInline }

  // Why a capability is not read yet; a given without a name is found by search alone.
  private def unreadMember(member: ValOrDefDef)(using Context): Either[String, Unit] =
    if (Readings.contextual(member.symbol) && member.name.toString.startsWith("given_"))
      Left("an anonymous given")
    else Readings.later(member.symbol)

  /** Whether a record has a member named like the measured definition, own or inherited, which may
    * be that one on another receiver; a constructor row measures no member.
    */
  private def clash(c: ClassSymbol, site: Symbol)(using Context): Boolean =
    !World.isConstructor(site) &&
      (c.declarations.collect { case term: TermSymbol => term } ++
        World.ancestors(c).flatMap(_.declarations)).exists { member =>
        !member.isSynthetic && member.name.toString == site.name.toString
      }

  /** The measured member a record of `name` is read for, or why a site that is none leaves it. */
  def siteMember(site: Symbol, name: String): Either[Unread, TermSymbol] = site match {
    case site: TermSymbol => Right(site)
    case _ => Left(Unread.Uncovered(s"a capability record read outside a member: $name"))
  }

  /** Whether one of `members` is an abstract type member. */
  def abstractType(members: List[Symbol]): Boolean = members.exists {
    case member: TypeMemberSymbol => member.isAbstractMember
    case _                        => false
  }

  /** A record of `name` left where it has `what` (`left`). */
  def unread(name: String)(left: Boolean, what: String): Either[Unread, Unit] =
    Either.cond(!left, (), Unread.Uncovered(s"a capability record $what: $name"))

  /** The unbounded type parameter `ref` names where it is held rigid: a method's, or a class's own
    * through `this` (not one selected on another instance, whose bounds a prefix may change).
    */
  def rigidParameter(ref: TypeRef)(using Context): Option[TypeParamSymbol] =
    heldParameter(ref).filter(p => Shapes.unbounded(p.declaredBounds))

  /** The same, whatever its bounds. */
  def heldParameter(ref: TypeRef)(using Context): Option[TypeParamSymbol] =
    ref.optSymbol.collect {
      case p: TypeParamSymbol if ref.prefix match {
            case NoPrefix       => true
            case self: ThisType => self.cls == p.owner
            case _              => false
          } =>
        p
    }

  /** What a class's type parameters hold (the arguments it was named with, `Env.written`, or what
    * they are bound to), for the constructor's copies of them, which its parameter types name.
    */
  def copied[A](copies: List[Symbol], c: ClassSymbol, held: Map[Symbol, A]): List[(Symbol, A)] =
    copies.zip(c.typeParams).flatMap((copy, parameter) => held.get(parameter).map(copy -> _))

  /** The component a match type's single case projects, as (arity, 1-based index): a pattern
    * `TupleN` over distinct binders of the case, whose result is one of them (a projection: one
    * implementation, the component itself; `Tuple1` is not taken, only arity 2 and above).
    */
  private def projection(cases: List[MatchTypeCase])(using Context): Option[(Int, Int)] =
    cases match {
      case List(single) =>
        def binder(tpe: Type) =
          condOpt(tpe) { case ref: TypeParamRef if ref.binder eq single => ref.paramNum }
        single.pattern match {
          case pattern: AppliedType
              if pattern.args.sizeIs >= 2 &&
                World
                  .classNamed(pattern)
                  .exists(_.displayFullName == s"scala.Tuple${pattern.args.size}") =>
            StuckProjections.component(
              pattern.args.map {
                case argument: Type => binder(argument)
                case _              => None
              },
              binder(single.result)
            )
          case _ => None
        }
      case _ => None
    }

  /** A sealed trait or abstract class, which is the sum of its subtypes; an enum is read by its own
    * rule.
    */
  def isFamily(c: ClassSymbol): Boolean =
    c.openLevel == OpenLevel.Sealed && c.isAbstractClass && !c.isEnum

  /** The term a term is and nothing else: a name, or a member of `this`, ascribed or not. */
  def named(term: TermTree)(using Context): Option[TermSymbol] = term match {
    case Typed(inner, _)             => named(inner)
    case Inlined(inner, _, _)        => named(inner)
    case Block(Nil, inner)           => named(inner)
    case ident: Ident                => World.named(ident)
    case select @ Select(_: This, _) => World.named(select)
    case _                           => None
  }

  /** A class's tree, or what it needs that is not read. */
  def tree(c: ClassSymbol): Either[Unread, ClassDef] = World.tree(c).left.map(Unread.Uncovered(_))

  // A template written without a parent: the compiler's own parents have no extent.
  def parentless(tree: ClassDef): Boolean = tree.rhs.parents.forall(_.pos.isZeroExtent)

}
