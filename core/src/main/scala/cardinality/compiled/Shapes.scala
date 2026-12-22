package cardinality.compiled

import cardinality.analysis.inhabitation.Inhabitation.{Head, Shape}
import cardinality.analysis.inhabitation.{Card, ClosedSpaces}
import cardinality.analysis.resolution.{LiteralTypes, StuckProjections}
import cardinality.analysis.{BuiltinTypes, Estimates}
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Modifiers.OpenLevel
import tastyquery.Symbols.*
import tastyquery.Trees.*
import tastyquery.Types.*

/** Types as the method side reads them (slice S1; docs/plans/compiled-own-types.md, "Front end:
  * design and status"). A class the standard model holds is read by it, under its fully qualified
  * name (the compiler bound it, decision D3). A class of the module, and one of a dependency with
  * TASTy outside the standard library and the JDK (`World.readByDeclaration`; its bodies are not
  * read), is read by its declaration (v1.md §2):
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
  * A type that reaches itself and an enum's class case as a type are refused (`recursive type not
  * read`, `enum case type not read`). What the reading does not cover yet stays `Uncovered`, each
  * by its reason.
  */
final private[compiled] class Shapes(world: World, receivers: => Receivers)(using Context) {
  import Shapes.Env
  import Unread.{Refused, Uncovered}

  private val sums = new Sums(world, this)
  private val relations = new Relations(world, of)
  private val paths = new PathTypes(of)
  private val expansions = new Expansions(() => closures.size + paths.named)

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
      case refined: TypeRefinement => paths.refinement(refined, parts)
      // A refinement naming its own value (`T { type X = this.Y }`) is read as the refinement
      // is: what it fixes is read where a path selects it, as that path sees it.
      case recursive: RecType      => of(recursive.parent, parts)
      case refined: TermRefinement =>
        paths.polyFunction(refined, parts).getOrElse(uncovered(refined))
      case app: AppliedType => paths.appliedWitness(app, parts, key)
      case other            => uncovered(other)
    }
  }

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
            stuck.toRight(Uncovered(s"a type: ${matched.showBasic}"))
        }
    }

  // A literal type's one value, named by `LiteralTypes` (the report's spelling); a floating
  // zero is read too, since the compiled constant keeps its sign.
  private def literal(constant: ConstantType): Either[Unread, String] =
    LiteralTypes.identity(constant.value.value).toRight(Uncovered(s"a type: ${constant.showBasic}"))

  // A written `p.type` has the one value p (v1.md §2): its goal is terminal. A method's parameter
  // is that value of its declared type, under the identity its binding has (`Readings`). A static
  // object read by its declaration is one value only where it is written without a parent and
  // declares types alone, so nothing it holds tells it apart (the compiler's own members and
  // parents aside). Any other static path (an object or value of the standard library, an enum's
  // value case) is a value of its own name. A constructor's `val`, a local value and a path through
  // an instance are not read yet.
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
        val typesAlone =
          term.moduleClass.filter(world.readByDeclaration).flatMap(_.tree).forall { template =>
            Shapes.parentless(template) && template.rhs.body.forall {
              case _: TypeMember       => true
              case member: ValOrDefDef => member.symbol.isSynthetic
              case _                   => false
            }
          }
        Either.cond(
          typesAlone,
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
  private def key(tpe: Type, env: Env): Either[Unread, Shape] = PathTypes.follow(tpe) match {
    case constant: ConstantType      => literal(constant).map(LiteralTypes.nominal)
    case World.Named(ref, arguments) => applied(arguments).flatMap(namedKey(tpe, ref, _, env))
    case ref: TypeParamRef           =>
      env.argument(ref).fold(uncovered(ref))((argument, at) => key(argument, at))
    case PathTypes.Eta(constructor)                   => key(constructor, env)
    case or: OrType if or.first.isSameType(or.second) => key(or.first, env)
    case other                                        => uncovered(other)
  }

  // `tpe`, which names `ref` over the arguments `proper`, as a key.
  private def namedKey(tpe: Type, ref: TypeRef, proper: List[Type], env: Env) =
    ref.optSymbol match {
      case Some(binder) if Shapes.binds(ref, binder, env) => binderKey(ref, binder, proper, env)
      // An opaque alias seen inside its scope is its representation (rule F).
      case Some(alias: TypeMemberSymbol) if World.owners(env.site).contains(alias.owner) =>
        alias.typeDef match {
          case TypeMemberDefinition.OpaqueTypeAlias(_, body) => key(body.appliedTo(proper), env)
          case _                                             => uncovered(tpe)
        }
      // A static class or opaque alias is the same type at every use; one reached through a
      // value's path, and an abstract type member, may differ per path: not read.
      case Some(named @ (_: ClassSymbol | _: TypeMemberSymbol)) if Shapes.static(named) =>
        Traversals
          .sequence(proper.map(key(_, env)))
          .map(Shape.Applied(Head.Nominal(named.displayFullName), _))
      // An abstract type member on a parameter's path is that path's own type (`p.X`).
      case Some(_: TypeMemberSymbol) if proper.isEmpty => paths.key(ref, env)
      case _                                           => uncovered(tpe)
    }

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
      case c: ClassSymbol => ofClass(c, arguments, env)
      // A type a pattern binds (`case p: C[?]`'s `_$1`), unbounded: a parameter of no method's
      // signature, abstract in its clause, a type of its own as a package's witness is.
      case local: LocalTypeParamSymbol if arguments.isEmpty && patternBound(local) =>
        Right(Shape.Atom(s"pattern:${local.owner.displayFullName}#${local.name}"))
      case alias: TypeMemberSymbol =>
        alias.typeDef match {
          case TypeMemberDefinition.OpaqueTypeAlias(_, body) => opaque(alias, body, arguments, env)
          case _ => paths.member(ref, env).flatMap(bound(ref, _, arguments, env, of))
        }
      case _ => uncovered(ref)
    }

  private def patternBound(local: LocalTypeParamSymbol): Boolean =
    Shapes.unbounded(local.declaredBounds) && local.owner.tree.forall {
      case d: DefDef => !Shapes.typeParameters(d).contains(local)
      case _         => true
    }

  private def ofClass(c: ClassSymbol, arguments: List[Type], env: Env): Either[Unread, Shape] = {
    // A context function is a function: only implicit search tells its argument apart.
    val library =
      world.library(c).map(_.replaceFirst("^scala\\.ContextFunction", "scala.Function"))
    val inside = if (library.exists(Shapes.Evidence)) env.copy(nominal = true) else env
    val higher = c.typeParams.map(_.declaredBounds.high.isInstanceOf[TypeLambda])
    val shapes =
      arguments.zipWithIndex.map((a, i) =>
        argument(a, higher.lift(i).contains(true), inside.copy(preceding = false))
      )
    val writing = written(c, arguments, env)
    Traversals.sequence(shapes) match {
      case Right(read) =>
        library
          .flatMap(standard(_, read, env.tagged))
          .getOrElse(byDeclaration(c, read, arguments, env))
      // A record or plain class of the module whose argument does not read is read with the
      // one-valued `Shape.Product(Nil)` in that argument's place and its reason in `Env.unread`,
      // which `binding` prefers wherever the class's value reads the parameter: a class whose
      // value ignores it is counted. Any refusal keeps the argument's reason. An enum or a sealed
      // family is not read so: its cases read its arguments.
      case Left(why) if ownRecord(c) =>
        val unread = c.typeParams.zip(shapes).collect { case (p, Left(reason)) => p -> reason }
        val partial = writing.copy(unread = writing.unread ++ unread)
        declared(c, shapes.map(_.getOrElse(Shape.Product(Nil))), partial).left.map(_ => why)
      case Left(why) => Left(why)
    }
  }

  // The environment a class's declaration is read in: its parameters bound to the arguments written.
  private def written(c: ClassSymbol, arguments: List[Type], env: Env) =
    env.copy(written = env.written ++ c.typeParams.zip(arguments.map(_ -> env)))

  private def ownRecord(c: ClassSymbol): Boolean =
    world.ofModule(c) && !c.isEnum && !Shapes.isFamily(c)

  // A class the standard model does not hold: read by its declaration, or from its symbols; one of
  // the standard library, estimated (`Fallbacks.standard`).
  private def byDeclaration(c: ClassSymbol, read: List[Shape], arguments: List[Type], env: Env) =
    if (world.readByDeclaration(c)) declared(c, read, written(c, arguments, env))
    else if (World.standard(c))
      Fallbacks
        .standard(c.displayFullName, arguments.map(key(_, env)))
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
        Traversals.sequence(applied.map(key(_, env))).map(Shape.rigid(id, _))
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
    if (expansions.visiting(c, env)) recursive(c)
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

  private def recursive(c: ClassSymbol): Either[Unread, Shape] =
    Fallbacks.recursive(c.displayFullName).toRight(Refused(Shapes.Recursive + c.displayFullName))

  // ---- classes of the module ----------------------------------------------------------------

  private def declared(c: ClassSymbol, arguments: List[Shape], env: Env): Either[Unread, Shape] =
    Shapes.tree(c).flatMap { tree =>
      if (!World.inObjects(c) && !nestedReadable(tree, env))
        Left(Uncovered(s"a class nested in a class or a body: ${c.displayFullName}"))
      else if (expansions.visiting(c, env)) recursive(c)
      else if (c.typeParams.sizeIs != arguments.size)
        Left(Uncovered(s"a type constructor: ${c.displayFullName}"))
      else if (c.isEnum && c.isCaseClass)
        Left(Refused(s"enum case type not read: ${c.displayFullName}"))
      else expansions.once(c, arguments, env)(byKind(tree, arguments, _))
    }

  private def byKind(tree: ClassDef, arguments: List[Shape], inside: Env) =
    if (tree.symbol.isEnum || Shapes.isFamily(tree.symbol)) sums.of(tree, arguments, inside)
    else if (typesOnly(tree)) Right(Shape.Product(Nil))
    else if (plainCase(tree)) fields(tree, arguments, inside).map(Shape.Product(_))
    else record(tree, arguments, inside)

  // A member of a class nested in a class or a body may read what is around it. A class whose
  // members are types alone reads nothing of it, nor does a plain case class (its members are its
  // public fields) where no field's type names a symbol of a class around it or that class's
  // `this` (a type parameter, a type member, inherited or not, a path through the instance): such
  // a type means another thing on each instance around, which the class's prefix names.
  private def nestedReadable(tree: ClassDef, env: Env): Boolean = {
    val c = tree.symbol
    val classes = World.owners(c.owner).collect { case k: ClassSymbol if !k.isModuleClass => k }
    def around(symbol: Symbol) = {
      val chain = World.owners(symbol)
      !chain.contains(c) && chain.exists(classes.contains)
    }
    def namesNothingAround = Shapes
      .parameters(tree.rhs.constr)
      .forall(p => World.mentioned(p.tpt.toType, around).isEmpty)
    val plain = typesOnly(tree) || (plainCase(tree) && namesNothingAround)
    plain && !classes.exists(unbuildable(_, env))
  }

  // An instance of a nested class needs one of each class around it: one never built (D26),
  // written `final abstract`, or final with nothing the site may call to build it (rule B) leaves
  // it.
  private def unbuildable(k: ClassSymbol, env: Env): Boolean =
    Shapes.finalAbstract(k) || world.unbuilt(k, Some(env.site)) || unconstructible(k, env)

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
  private def record(template: ClassDef, bound: List[Shape], env: Env): Either[Unread, Shape] = {
    val c = template.symbol
    // A template whose construction always throws, its own or an ancestor's of the module, or a
    // class written `final abstract`, has no value: the empty sum.
    if (Shapes.finalAbstract(c) || world.unbuilt(c, Some(env.site))) Right(Shape.Sum(Nil))
    else
      for {
        _ <- recordRefusal(c, env)
        site <- Shapes.siteMember(env.site, c.displayFullName)
        // What a member of the value returns may be built after it, the receiver among them: only
        // the value itself is `preceding`.
        read = Shapes.bind(template, bound, env).copy(preceding = false)
        shape <- recordAt(template, site, read)
      } yield shape
  }

  // A class written `final`, or a concrete one nothing extends.
  private def fixed(c: ClassSymbol): Boolean =
    !c.isTrait && !c.isAbstractClass && (Shapes.isFinal(c) || !world.extended(c))

  private def recordRefusal(c: ClassSymbol, env: Env): Either[Unread, Unit] = {
    val refused = Shapes.unread(c.displayFullName)
    for {
      _ <- refused(c.openLevel == OpenLevel.Sealed, "of a sealed class")
      _ <- refused(!World.ownSelf(c), "with a self type")
      _ <- Either.cond(
        !relations.clash(c, env) || !Fallbacks.clash(s"${c.displayFullName}.${env.site.name}"),
        (),
        Refused(
          s"capability record member may be the measured declaration on its receiver: ${c.displayFullName}.${env.site.name}"
        )
      )
      // A concrete case class open to extension (closed world: a supplied subclass): not read
      // yet.
      _ <- refused(
        c.isCaseClass && !c.isAbstractClass && !fixed(c),
        "of a case class something extends"
      )
      // A subclass that is never built has no instance (D26), so what it overrides does not vary
      // across the instances of the class, trait or abstract class: not read yet.
      _ <- refused(
        !fixed(c) && world.unbuiltBelow(c),
        "of a class something extends that is never built"
      )
    } yield ()
  }

  // The record read from the measured member `site`.
  private def recordAt(template: ClassDef, site: TermSymbol, read: Env): Either[Unread, Shape] = {
    val (c, name) = (template.symbol, template.symbol.displayFullName)
    val refused = Shapes.unread(name)
    val public = World.callable(template.rhs.constr.symbol, site)
    for {
      _ <- refused(!fixed(c) && !public, "with a restricted constructor")
      _ <- refused(public && hidden(template, site, read), Shapes.NoField)
      // A final class no constructor callable from the site builds is one of what the site may
      // call to build one, over the fields it observes (rule B).
      shape <-
        if (fixed(c) && !public)
          factories.record(template, site, read, this)(receivers.record(template, site, read))
        else receivers.record(template, site, read)
    } yield shape
  }

  // Whether a constructor parameter is no public field, nor in a fixed class one the site
  // observes as itself, nor one nothing there reads of a closed space, where no estimate reads the
  // public part alone (`Fallbacks`).
  private def hidden(template: ClassDef, site: TermSymbol, read: Env): Boolean = {
    val c = template.symbol
    val fieldNames = template.rhs.body.collect {
      case v: ValDef
          if v.symbol.isParamAccessor && (v.symbol.isPublic || World.observable(v.symbol, site)) =>
        v.name
    }.toSet
    val quiet = unread(template, site, read)
    !Shapes.parameters(template.rhs.constr).forall { p =>
      fieldNames(p.name) || fixed(c) && observers.exposed(template, p.symbol, site, read) ||
      quiet.get(p.name.toString).exists(_.nonEmpty)
    } && Fallbacks.noField(c.displayFullName)
  }

  /** The constructor parameters of a class that nothing at the site reads (`Factories.observed`),
    * by name, each with its space where that is closed: values that differ only there are not told
    * apart, so each is one value, whichever constructor builds the class, and one of an empty type
    * leaves the class no value (owner ruling 2026-12-21). A case class's first clause is none of
    * them: its public `_1`, `_2`, … and its extractor read it wherever the class is. Nor is one
    * passed to a parent's constructor, whose members may show it. Nor is any where the site is in
    * the class or its companion: TASTy pickles a `private` member read on `this` alone as an
    * explicit `private[this]` one, and a new body there may still select it on another value
    * (`World.selectable`).
    */
  def unread(template: ClassDef, site: Symbol, read: Env): Map[String, Option[Card]] = {
    val c = template.symbol
    val around = World.owners(site).toSet
    if (around(c) || c.companionClass.exists(around)) Map.empty
    else {
      val clauses = template.rhs.constr.paramLists.flatMap(_.left.toOption)
      val cased = if (c.isCaseClass) clauses.headOption.toList.flatten else Nil
      val seen = (cased ++ factories.observed(template, site)).map(_.symbol).toSet
      Shapes
        .parameters(template.rhs.constr)
        .collect {
          case p if !seen(p.symbol) && !factories.passed(template)(p) =>
            p.name.toString -> of(p.tpt.toType, read).toOption.flatMap(ClosedSpaces.count)
        }
        .toMap
    }
  }

  /** A class of the module as the receiver of a member written in it: its type parameters are the
    * atoms `env` binds them to.
    */
  def receiver(c: ClassSymbol, env: Env): Either[Unread, Shape] =
    Traversals
      .sequence(c.typeParams.map { binder =>
        if (env.binds(binder)) env.binding(binder)
        else Left(Uncovered(s"a type parameter not bound: ${binder.name}"))
      })
      .flatMap(declared(c, _, env))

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

  def fields(tree: ClassDef, arguments: List[Shape], env: Env): Either[Unread, List[Shape]] = {
    val inside = Shapes.bind(tree, arguments, env)
    val quiet = unread(tree, env.site, inside)
    Traversals.sequence(Shapes.parameters(tree.rhs.constr).map { p =>
      // A parameter nothing at the site reads is one value, or none (`unread`).
      quiet.get(p.name.toString).flatten.fold(of(p.tpt.toType, inside))(Shapes.unseen)
    })
  }

  private def plainCase(tree: ClassDef): Boolean =
    tree.symbol.isCaseClass && !tree.symbol.isAbstractClass && Shapes.bare(tree) &&
      tree.rhs.constr.paramLists.count(_.isLeft) == 1 &&
      tree.rhs.body.forall {
        case v: ValDef    => v.symbol.isParamAccessor && v.symbol.isPublic
        case d: DefDef    => d.symbol.isSynthetic || World.isConstructor(d.symbol)
        case _: TypeParam => true
        case _            => false
      }

  private lazy val factories = new Factories(world)

  private lazy val observers = new Observers(of, factories.observed(_, _))

  // A trait or plain class whose only members are types: no observation tells two of its values
  // apart, and it has a value where each abstract member can be given a type (one bound at most).
  private def typesOnly(tree: ClassDef): Boolean = {
    val c = tree.symbol
    c.openLevel != OpenLevel.Sealed && !c.isCaseClass && Shapes.bare(tree) &&
    Shapes.parameters(tree.rhs.constr).isEmpty && World.ownSelf(c) && !Shapes.finalAbstract(c) &&
    tree.rhs.body.forall {
      case member: TypeMember => Shapes.givable(member.symbol)
      case _: TypeParam       => true
      case _                  => false
    }
  }

}

private[compiled] object Shapes {

  /** A constructor parameter nothing at the site reads (`Shapes.unread`): one value, or none where
    * its space is empty.
    */
  def unseen(space: Card): Either[Unread, Shape] =
    Right(if (space.isZero) Shape.Sum(Nil) else Shape.Product(Nil))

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

  // The types whose arguments are compared as types.
  private val Evidence = Set("scala.<:<", "scala.=:=")

  /** What a type parameter of a measured definition or a receiver stands for, its identity being
    * its owner's name and its own: one atom where any type instantiates it; a rigid constructor
    * where any invariant type constructor does (`F[_]`, `F[_[_]]`), applied as an uninterpreted
    * head over its arguments' identities (`key`). A proper parameter with bounds is an atom too,
    * its bounds being proofs beside it (`Bounds`). A constructor with a bound, or with a variance
    * on a parameter of its own, is refused (hkt: a bound or a variance constrains which
    * constructors instantiate it); one declared variant itself is not read yet.
    */
  def binder(owner: Symbol, parameter: TypeParamSymbol, copies: List[Symbol] = Nil)(using
      Context
  ): Either[Unread, Shape] = {
    val bounds = parameter.declaredBounds
    val id = s"${owner.displayFullName}[${parameter.name}]"
    def refused(why: String) = Left(Unread.Refused(s"$why: ${parameter.name}"))
    if (proper(bounds)) Right(Shape.Atom(id))
    // Estimate: a bounded constructor read as an unbounded one, a guess (its bound's capabilities
    // are left unused, and its bound may leave out instantiations that tell two bodies apart).
    else if (!plain(bounds))
      Estimates
        .fallback(s"$Unbounded: ${parameter.name}")(Right(Shape.Constructor(id)))
        .getOrElse(refused("bounded higher-kinded parameter requires its bound's capabilities"))
    // A class's parameter keeps its variance on the constructor's copy of it.
    else if ((parameter :: copies).exists(Shapes.variant))
      refused("variant higher-kinded parameter requires subtyping between applications")
    else if (constructor(parameter)) Right(Shape.Constructor(id))
    else
      Left(
        Unread.Uncovered(
          s"a type parameter of another kind than an invariant F[_]: ${parameter.name}"
        )
      )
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
    case (_: TypeMemberSymbol, _) => None
    case _                        => Option.when(env.binds(binder))(env.binding(binder))
  }

  private def binds(ref: TypeRef, binder: Symbol, env: Env)(using Context): Boolean =
    holding(ref, binder, env).isDefined

  // What a reference `binds` names (its callers have asked).
  private def binding(ref: TypeRef, binder: Symbol, env: Env)(using
      Context
  ): Either[Unread, Shape] = holding(ref, binder, env).getOrElse(env.binding(binder))

  // Whether a parameter whose bounds say nothing and which declares no variance on a parameter of
  // its own is a constructor (`F[_]`, `F[_[_]]`), and not itself declared `+F[_]` or `-F[_]` (a
  // class's: its applications are related by subtyping).
  private def constructor(parameter: TypeParamSymbol): Boolean = {
    val invariant = parameter match {
      case declared: ClassTypeParamSymbol =>
        declared.declaredVariance == tastyquery.Modifiers.Variance.Invariant
      case _ => true
    }
    invariant && parameter.declaredBounds.high.isInstanceOf[TypeLambda]
  }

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

  // A class written `final abstract`.
  private def finalAbstract(c: ClassSymbol): Boolean = isFinal(c) && c.isAbstractClass

  // A type member that can be given a type: an alias, or an abstract one with one bound at most.
  private def givable(member: TypeMemberSymbol)(using Context): Boolean = member.typeDef match {
    case TypeMemberDefinition.AbstractType(bounds) =>
      bounds.low.isSameType(defn.NothingType) || bounds.high.isSameType(defn.AnyType)
    case _: TypeMemberDefinition.TypeAlias => true
    case _                                 => false
  }

  private def static(named: Symbol): Boolean = named match {
    case member: TypeMemberSymbol => World.inObjects(member) && member.isOpaqueTypeAlias
    case _                        => World.inObjects(named)
  }

  // Whether the measured definition is inline.
  private def inlineSite(site: Symbol): Boolean = site match {
    case term: TermSymbol => term.isInline
    case _                => false
  }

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
  private def siteMember(site: Symbol, name: String): Either[Unread, TermSymbol] = site match {
    case site: TermSymbol => Right(site)
    case _ => Left(Unread.Uncovered(s"a capability record read outside a member: $name"))
  }

  /** Whether one of `members` is an abstract type member. */
  def abstractType(members: List[Symbol]): Boolean = members.exists {
    case member: TypeMemberSymbol => member.isAbstractMember
    case _                        => false
  }

  /** A record of `name` left where it has `what` (`left`). */
  private def unread(name: String)(left: Boolean, what: String): Either[Unread, Unit] =
    Either.cond(!left, (), Unread.Uncovered(s"a capability record $what: $name"))

  /** The unbounded type parameter `ref` names where it is held rigid: a method's, or a class's own
    * through `this` (not one selected on another instance, whose bounds a prefix may change).
    */
  def rigidParameter(ref: TypeRef)(using Context): Option[TypeParamSymbol] =
    ref.optSymbol.collect {
      case p: TypeParamSymbol if Shapes.unbounded(p.declaredBounds) && (ref.prefix match {
            case NoPrefix       => true
            case self: ThisType => self.cls == p.owner
            case _              => false
          }) =>
        p
    }

  // `env` with a class's type parameters, and its constructor's copies of them, bound to
  // `arguments`.
  private def bind(tree: ClassDef, arguments: List[Shape], env: Env): Env = {
    val copies = typeParameters(tree.rhs.constr)
    val bound = (copies.zip(arguments) ++ tree.symbol.typeParams.zip(arguments)).toMap
    env.copy(
      binders = env.binders ++ bound,
      written = env.written ++ copied(copies, tree.symbol, env.written),
      unread = env.unread ++ copied(copies, tree.symbol, env.unread)
    )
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
        def binder(tpe: Type) = tpe match {
          case ref: TypeParamRef if ref.binder eq single => Some(ref.paramNum)
          case _                                         => None
        }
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

  /** Whether a template declares an abstract type member. */
  def abstractTypeMember(tree: ClassDef): Boolean =
    abstractType(tree.rhs.body.collect { case member: TypeMember => member.symbol })

  /** A class's tree, or what it needs that is not read. */
  def tree(c: ClassSymbol): Either[Unread, ClassDef] = World.tree(c).left.map(Unread.Uncovered(_))

  // A class written without a parent whose constructor is public.
  private def bare(tree: ClassDef): Boolean = parentless(tree) && tree.rhs.constr.symbol.isPublic

  // A template written without a parent: the compiler's own parents have no extent.
  def parentless(tree: ClassDef): Boolean = tree.rhs.parents.forall(_.pos.isZeroExtent)

}
