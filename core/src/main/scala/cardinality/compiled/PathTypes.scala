package cardinality.compiled

import scala.util.Try

import cardinality.analysis.StdlibModel
import cardinality.analysis.inhabitation.Inhabitation.Shape
import cardinality.analysis.inhabitation.{Inhabitation, PolymorphicMembers}
import cardinality.analysis.resolution.TopTypes
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Names.{typeName, TypeName}
import tastyquery.Symbols.*
import tastyquery.Types.*

/** Types selected on paths and refined, as the method side reads them (`Shapes` asks): a member
  * alias as its prefix sees it (`follow`), an abstract member of a parameter as the path's own atom
  * (`member`, members M0), a refinement of type members over a type whose values nothing tells
  * apart (`refinement`), the polymorphic identity (`polyIdentity`), the standard library's opaque
  * aliases (`standard`) and a class applied to wildcards (`existential`); and which match types
  * scalac reduces (`trusted`).
  */
final private[compiled] class PathTypes(
    of: Shapes.Reading,
    proofs: (Shape, TypeBounds, Shapes.Env) => Either[Unread, List[Shape]]
)(using Context) {
  import Shapes.Env
  import Unread.Uncovered
  import cardinality.analysis.Estimates

  // A refinement of type members (`R { type X = A }`, `{ type X <: Tuple }`) over a type whose values
  // nothing tells apart (only type members, or a top type) is that type, where it can be satisfied:
  // the member is new or abstract and unbounded in a trait or abstract class (or `Object`), and the
  // refinement fixes it or bounds it on one side. One that sets members of an open template is
  // `SetMembers`'; over any other type, what the members fixed change of what its members supply
  // is not read yet.
  def refinement(refined: TypeRefinement, env: Env): Either[Unread, Shape] = {
    val satisfiable = PathTypes.freeMember(refined.parent, refined.refinedName) &&
      PathTypes.oneSided(refined.refinedBounds)
    val refused = Uncovered(s"a type: ${refined.showBasic}")
    // Estimate: the parent alone, the refinement's members not read.
    def estimate(read: Shape) =
      Estimates
        .fallback(s"a refinement read as its parent: ${refined.showBasic}")(read)
        .toRight(refused)
    if (!satisfiable) of(refined.parent, env).toOption.toRight(refused).flatMap(estimate)
    else
      of(refined.parent, env).flatMap(read =>
        if (PathTypes.featureless(read)) Right(read) else estimate(read)
      )
  }

  // An abstract type member selected on a parameter of the measured definition or of a method
  // around it (`p.X`), unbounded as the path sees it: the witness of the package the parameter's
  // value opens, an atom of the path's own, so two paths never share it and `q: p.type` is p's path
  // (docs/research/type-members.md, M1). Read only where the parameter's type tells none of its
  // values apart (only type members, or a top type), so nothing else it holds supplies the member.
  // Another method's parameter (a capability's, a constructor's read as a field) is one path per
  // call: not read.
  def member(ref: TypeRef, env: Env): Either[Unread, Shape] = {
    val constructor = PathTypes.rigid(ref)
    val atom = for {
      (where, declared) <- path(ref.prefix, env.site)
      if ref.optAliasedType.isEmpty && (Shapes.unbounded(ref.bounds) || constructor)
      read <- of(declared, env).toOption
      if PathTypes.featureless(read)
      id = s"path:$where#${ref.name}"
    } yield if (constructor) Shape.Constructor(id) else Shape.Atom(id)
    // Estimate: one opaque value per path, as a type parameter is, whatever else holds it.
    def opaque = {
      val id = path(ref.prefix, env.site).fold(s"estimate:${ref.showBasic}")((where, _) =>
        s"path:$where#${ref.name}"
      )
      if (constructor) Shape.Constructor(id) else Shape.Atom(id)
    }
    atom
      .orElse(
        Estimates.fallback(s"a type member read as one opaque value: ${ref.showBasic}")(opaque)
      )
      .toRight(Uncovered(s"a type: ${ref.showBasic}"))
  }

  /** The same member as an argument of an uninterpreted application, where only its identity is
    * read: the path's own atom whatever else the parameter holds, since no value of it is read
    * there; otherwise as `member` reads it.
    */
  def key(ref: TypeRef, env: Env): Either[Unread, Shape] =
    path(ref.prefix, env.site)
      .filter(_ => ref.optAliasedType.isEmpty)
      .fold(member(ref, env)) { (where, _) =>
        val id = s"path:$where#${ref.name}"
        Right(if (PathTypes.rigid(ref)) Shape.Constructor(id) else Shape.Atom(id))
      }

  // The parameter a path names (`p`, or `q` for a `q: p.type`) of the measured definition or of a
  // method around `site`, with its declared type.
  private def path(prefix: Prefix, site: Symbol): Option[(String, Type)] = prefix match {
    case term: TermRef =>
      term.optSymbol
        .collect {
          case p: TermSymbol
              if PathTypes.methodParameter(p) && World.owners(site).contains(p.owner) =>
            p
        }
        .flatMap(declared(_, site))
    case _ => None
  }

  private def declared(p: TermSymbol, site: Symbol): Option[(String, Type)] =
    p.declaredType match {
      case singleton: TermRef => path(singleton, site)
      case _: ByNameType      => None
      case tpe: Type          => Some(s"${p.owner.displayFullName}.${p.name}" -> tpe)
      case _                  => None
    }

  /** An opaque alias of the standard library, read by the standard model under the name it spells
    * (a named tuple is its fields, `StdlibModel`); any other is one value (rule F): no measured
    * site is inside the library's scope.
    */
  def standard(alias: TypeMemberSymbol, arguments: List[Type], env: Env): Either[Unread, Shape] = {
    StdlibModel.entry(alias.displayFullName.replace("$.", ".")) match {
      case None        => Right(Shape.Product(Nil))
      case Some(entry) =>
        Traversals
          .sequence(arguments.map(of(_, env)))
          .flatMap(StdlibModel.read(entry, _).left.map(Unread.Refused(_)))
    }
  }

  // The type lambdas `existential` builds, each parameter a witness. A witness's atom only needs to
  // differ from every other atom of the count (the solver renames an input package's witnesses per
  // value), so the order the lambdas are built in changes no count.
  private val witnesses = scala.collection.mutable.ListBuffer.empty[TypeLambda]

  private val bounding = scala.collection.mutable.Map.empty[Shape, List[Shape]]

  /** The proofs of a witness's bounds; none for any other shape. */
  def bounds(witness: Shape): Option[List[Shape]] = bounding.get(witness)

  private def witnessId(lambda: Int, parameter: Int) = s"wildcard:$lambda:$parameter"

  /** A class applied to wildcards (`Packed[?, R]`) is a package whose witnesses are the wildcards,
    * one each: `∃W. Packed[W, R]`. The solver opens an input package per value and refuses to build
    * one as a result (as `ExistentialInputs` does). Read where the parameter each wildcard stands
    * for is unbounded and takes types. A wildcard's bound is a proof each value of the package
    * holds beside its own (`C[? >: E]` is `∃W. C[W] × (E <:< W)`, `Bounds.witness`). Or, as a guess
    * (`Receivers.Shared`), where the wildcard is an invariant `F[_]` with rigid bounds, read as one
    * rigid constructor every value shares (`packed`). None otherwise (`World.proper` refuses the
    * wildcard).
    */
  def existential(
      ref: TypeRef,
      arguments: List[TypeOrWildcard],
      env: Env
  ): Option[Either[Unread, Shape]] = {
    val parameters = ref.optSymbol.collect { case c: ClassSymbol => c.typeParams }.toList.flatten
    val wildcards = arguments.collect { case wildcard: WildcardTypeArg => wildcard }
    val read = wildcards.nonEmpty && parameters.sizeIs == arguments.size &&
      arguments.lazyZip(parameters).forall {
        case (wildcard: WildcardTypeArg, parameter) => PathTypes.packed(wildcard, parameter)
        case _                                      => true
      }
    Option.when(read) {
      val lambda = TypeLambda(wildcards.indices.map(i => typeName(s"W$i")).toList)(
        _ => wildcards.map(_.bounds),
        lambda => {
          val refs = lambda.paramRefs.iterator
          AppliedType(
            ref,
            arguments.map {
              case _: WildcardTypeArg => refs.next()
              case argument           => argument
            }
          )
        }
      )
      witnesses += lambda
      val ids = wildcards.indices.collect {
        case i if Shapes.proper(wildcards(i).bounds) => witnessId(witnesses.size, i)
      }.toList
      for {
        held <- Traversals.sequence(
          wildcards.zip(lambda.paramRefs).filter(w => Shapes.proper(w._1.bounds)).map {
            (wildcard, ref) =>
              for {
                atom <- witness(ref)
                found <- proofs(atom, wildcard.bounds, env)
              } yield {
                bounding(atom) = found
                found
              }
          }
        )
        // Read once its witnesses' proofs are known (`bounds`).
        read <- of(lambda.resultType, env)
      } yield held.flatten match {
        case _ if ids.isEmpty => read
        case Nil              => Shape.Existential(ids, read)
        case bounds           => Shape.Existential(ids, Shape.Product(read :: bounds))
      }
    }
  }

  // The polymorphic function types `polyFunction` reads, each parameter a binder of its own.
  private val polys = scala.collection.mutable.ListBuffer.empty[PolyType]

  /** Whether a type names a parameter of a polymorphic function type `polyFunction` reads. */
  def polymorphic(ref: TypeParamRef): Boolean = polys.exists(_ eq ref.binder)

  /** How many witnesses and polymorphic functions have a name of their own so far. */
  def named: Int = witnesses.size + polys.size

  private def polyBinder(index: Int, name: String) =
    Inhabitation.Binder(s"poly:$index", name)

  /** A polymorphic function type (`[b] => (X, F[b]) => R`) is its `apply`: a function over its own
    * unbounded type parameters, closed as a polymorphic capability is (`PolymorphicMembers.close`),
    * each parameter an atom of its own. Read where every parameter takes types and is unbounded,
    * and the method takes values; none otherwise.
    */
  def polyFunction(refined: TermRefinement, env: Env): Option[Either[Unread, Shape]] =
    PathTypes.polyType(refined).map(poly => poly -> poly.resultType) match {
      case _ if PathTypes.polyIdentity(refined) => Some(Right(Shape.Product(Nil)))
      case Some(poly, method: MethodType)
          if poly.paramTypeBounds.forall(Shapes.unbounded) && !method.isImplicitOrContextual =>
        polys += poly
        val index = polys.size
        val names = poly.paramNames.map(_.toString)
        Some(for {
          inputs <- Traversals.sequence(method.paramTypes.map(of(_, env)))
          output <- method.resultType match {
            case tpe: Type => of(tpe, env)
            case other     => Left(Uncovered(s"a type: ${other.showBasic}"))
          }
          closed <- PolymorphicMembers
            .close(
              s"poly:$index",
              names.map(PolymorphicMembers.Declared(_, lower = false, upper = false)),
              Shape.Function(inputs, output)
            )
            .left
            .map(Uncovered(_))
        } yield closed)
      case _ => None
    }

  /** A constructor witness (`existential`) applied: an uninterpreted application over its
    * arguments, each read as the type it is (`key`).
    */
  def appliedWitness(
      app: AppliedType,
      env: Env,
      key: (Type, Env) => Either[Unread, Shape]
  ): Either[Unread, Shape] =
    (app.tycon match {
      case ref: TypeParamRef => witness(ref)
      case _                 => Right(Shape.Product(Nil))
    }).flatMap {
      case Shape.Constructor(id) =>
        World
          .proper(app.args)
          .left
          .map(Uncovered(_))
          .flatMap(args => Traversals.sequence(args.map(key(_, env))))
          .map(Shape.rigid(id, _))
      case _ => Left(Uncovered(s"a type: ${app.showBasic}"))
    }

  /** A wildcard's witness (`existential`), or a polymorphic function's parameter (`polyFunction`),
    * as its atom.
    */
  def witness(ref: TypeParamRef): Either[Unread, Shape] =
    (witnesses.indexWhere(_ eq ref.binder), polys.lastIndexWhere(_ eq ref.binder)) match {
      case (-1, poly) if poly >= 0 =>
        Right(Shape.Atom(polyBinder(poly + 1, ref.paramName.toString).id))
      case (-1, _) =>
        Estimates
          .fallback(s"a wildcard read as one opaque value: ${ref.showBasic}")(
            Shape.Atom(s"estimate:${ref.showBasic}")
          )
          .toRight(Uncovered(s"a type: ${ref.showBasic}"))
      case (index, _) =>
        val id = witnessId(index + 1, ref.paramNum)
        Right(if (Shapes.proper(ref.bounds)) Shape.Atom(id) else Shape.Constructor(id))
    }

}

private[compiled] object PathTypes {

  /** Whether `ref` names a class nested in a class or a body as the site's own instance or
    * evaluation has it (`this.C`, a local `C`), the site being inside everything around the class.
    */
  def own(ref: TypeRef, c: ClassSymbol, site: Symbol)(using Context): Boolean = {
    val here = ref.prefix match {
      case prefix: ThisType => prefix.cls == c.owner
      case NoPrefix         => c.owner.isTerm
      case _                => false
    }
    here && World.owners(c.owner).filterNot(_.isPackage).forall(World.owners(site).contains)
  }

  // A wildcard a package reads: a type over an unbounded parameter, its witness an atom. One of
  // kind `F[_]`, bounds rigid and invariant, is one rigid constructor every value shares, a guess
  // (each value may pick its own; the solver renames only atom witnesses per value).
  private def packed(wildcard: WildcardTypeArg, parameter: ClassTypeParamSymbol)(using
      Context
  ): Boolean = {
    val bounds = parameter.declaredBounds
    def constructor =
      Shapes.rigidBounds(wildcard.bounds) && Shapes.rigidBounds(bounds) &&
        parameter.declaredVariance == tastyquery.Modifiers.Variance.Invariant &&
        tastyquery.Variances.invariant(bounds.high) &&
        cardinality.analysis.Estimates
          .fallback(s"${Receivers.Shared}: ${parameter.name}")(())
          .nonEmpty
    Shapes.proper(wildcard.bounds) && Shapes.unbounded(bounds) || constructor
  }

  // Whether a refinement's member `name` is new, or abstract and unbounded, in a trait or abstract
  // class (or `Object`) it refines, through the refinements between.
  private def freeMember(parent: Type, name: TypeName)(using Context): Boolean = parent match {
    case inner: TypeRefinement => inner.refinedName != name && freeMember(inner.parent, name)
    case _                     =>
      World.classNamed(parent).exists { c =>
        (c == defn.ObjectClass || c.isTrait || c.isAbstractClass) &&
        c.linearization.flatMap(_.getDecl(name)).forall(unboundedAbstract)
      }
  }

  private def unboundedAbstract(member: Symbol)(using Context): Boolean = member match {
    case member: TypeMemberSymbol =>
      member.typeDef match {
        case TypeMemberDefinition.AbstractType(declared) => Shapes.unbounded(declared)
        case _                                           => false
      }
    case _ => false
  }

  // Bounds a refinement fixes the member to, or bounds it by on one side.
  private def oneSided(bounds: TypeBounds)(using Context): Boolean =
    bounds.isInstanceOf[TypeAlias] || bounds.low.isSameType(defn.NothingType) ||
      bounds.high.isSameType(defn.AnyType)

  // A member of kind `F[_]`, invariant and rigid as the path sees it, is the path's own rigid
  // constructor (`Shapes.free`), applied as a type parameter of that kind is.
  private def rigid(ref: TypeRef)(using Context): Boolean = ref.optSymbol.exists {
    case member: TypeMemberSymbol =>
      Shapes.free(member) && Shapes.rigidBounds(ref.bounds) &&
      tastyquery.Variances.invariant(ref.bounds.high)
    case _ => false
  }

  /** Whether a polymorphic function type is the identity's, `[A] => A => A` with `A` unbounded: its
    * one implementation (by parametricity, its only total function). Any other is not read yet.
    */
  def polyIdentity(refined: TermRefinement)(using Context): Boolean =
    polyType(refined).exists(poly =>
      poly.paramNames.sizeIs == 1 && Shapes.unbounded(poly.paramTypeBounds.head) &&
        identityArrow(poly)
    )

  // A polymorphic function type's `apply`.
  private def polyType(refined: TermRefinement)(using Context): Option[PolyType] =
    (World.classNamed(refined.parent).map(_.displayFullName), refined.refinedType) match {
      case (Some("scala.PolyFunction"), poly: PolyType) => Some(poly)
      case _                                            => None
    }

  // `A => A` over a polymorphic type's own parameter `A`.
  private def identityArrow(poly: PolyType): Boolean = poly.resultType match {
    case method: MethodType =>
      !method.isImplicitOrContextual && method.paramTypes.sizeIs == 1 &&
      ownParameter(method.paramTypes.head, poly) && ownParameter(method.resultType, poly)
    case _ => false
  }

  private def ownParameter(tpe: TypeOrMethodic, poly: PolyType): Boolean = tpe match {
    case ref: TypeParamRef => ref.binder eq poly
    case _                 => false
  }

  /** A type lambda that applies one constructor to its parameters in their order is that
    * constructor (`[y] =>> G[y]` is `G`, `[a, b] =>> Either[a, b]` is `Either`).
    */
  object Eta {

    def unapply(lambda: TypeLambda): Option[TypeRef] = lambda.resultType match {
      case applied: AppliedType =>
        applied.tycon match {
          case constructor: TypeRef if applied.args.corresponds(lambda.paramRefs) {
                case (argument: TypeParamRef, own) =>
                  (argument.binder eq lambda) && argument.paramNum == own.paramNum
                case _ => false
              } =>
            Some(constructor)
          case _ => None
        }
      case _ => None
    }

  }

  /** A type with its aliases followed as the compiler sees them: a member alias through the prefix
    * it is selected on (`p.X` for a `p: R { type X = A }` is `A`; `Y` of a parent seen from a
    * subclass, its arguments substituted), which `dealias` does not do, and a member its bounds pin
    * to one type (`pinned`), applied or not. An opaque alias stays.
    */
  def follow(tpe: Type)(using Context): Type = tpe match {
    case ref: TypeRef if ref.optSymbol.forall {
          case member: TypeMemberSymbol => !member.isOpaqueTypeAlias
          case _                        => true
        } =>
      ref.optAliasedType.map(own(ref.prefix, _)).orElse(pinned(ref)).fold(tpe.dealias)(follow)
    case World.Named(ref, arguments) =>
      pinned(ref).fold(tpe.dealias)(body => follow(body.appliedTo(arguments)))
    case _ => tpe.dealias
  }

  // A member of a refinement's own value (`T { type X = this.Y }`, or a sibling `{ type X = Y }`),
  // which tasty-query leaves unsubstituted in the alias it gives a member selected on the
  // refinement (`p.X`, `R[A, B]#X`), is that member of what it was selected on (`p.Y`, `R[A, B]#Y`).
  private def own(prefix: Prefix, body: Type)(using Context): Type = (prefix, body) match {
    case (on: Type, member: TypeRef) =>
      // A `this` directly in the member's alias is the refinement declaring the member, the one
      // it was selected on (a fresh copy, once an alias's arguments are substituted).
      val refined = on match {
        case path: TermRef => path.underlying
        case other         => other.dealias
      }
      (member.prefix, refined) match {
        case (_: RecThis, _: RecType) => TypeRef(on, member.name)
        case _                        => body
      }
    case _ => body
  }

  /** An abstract type member bounded by one type on both sides, as its prefix sees it: that type.
    * An export's alias is one (`export Types.Pair`), and so is a member a refinement fixes (`R#X`
    * for `R = { type X = Unit }` or `{ type X <: Nothing }`).
    */
  def pinned(ref: TypeRef)(using Context): Option[Type] =
    ref.optSymbol
      .fold(Some(ref.bounds)) {
        case member: TypeMemberSymbol =>
          Option.when(member.typeDef.isInstanceOf[TypeMemberDefinition.AbstractType])(ref.bounds)
        case _ => None
      }
      .collect { case bounds if exported(bounds) => bounds.high }

  /** An abstract type member no code defines: selected on an object (`O.T`, or `this.T` inside it),
    * which nothing extends, or inherited by it, with no alias and no bounds that pin it. Only a
    * cast builds a value of it (cats' `NonEmptyChainImpl.Type`), so it is one value everywhere, as
    * an opaque type is outside its scope (rule F; owner ruling 2026-12-23), and as a type argument
    * it keeps the identity given here.
    */
  def undefined(ref: TypeRef)(using Context): Option[String] = for {
    case member: TypeMemberSymbol <- ref.optSymbol
    if member.typeDef.isInstanceOf[TypeMemberDefinition.AbstractType]
    if ref.optAliasedType.isEmpty && !exported(ref.bounds)
    owner <- holder(ref.prefix)
    if owner.isModuleClass && World.inObjects(owner)
  } yield s"${owner.displayFullName}.${member.name}"

  // The class of the object, or of the instance around, a prefix names.
  private def holder(prefix: Prefix)(using Context): Option[ClassSymbol] = prefix match {
    case self: ThisType => Some(self.cls)
    case path: TermRef  => path.optSymbol.flatMap(_.moduleClass)
    case _              => None
  }

  /** Bounds that meet, one type on both sides (or bounds written so, which only that type meets):
    * an export's alias, a member a refinement fixes.
    */
  def exported(bounds: TypeBounds)(using Context): Boolean = bounds.low.isSameType(bounds.high)

  /** Whether a shape tells none of a type's values apart: a type of type members alone, or a top.
    */
  def featureless(shape: Shape): Boolean =
    shape == Shape.Product(Nil) || shape == TopTypes.terminal

  /** Whether a term is a value parameter of a method. */
  def methodParameter(term: TermSymbol): Boolean = term.owner match {
    case method: TermSymbol => method.paramSymss.exists(_.left.exists(_.contains(term)))
    case _                  => false
  }

  /** What a match type reduces to where scalac reduces it too: tasty-query reduces on an abstract
    * scrutinee where scalac does not (`Fst[T]` for a `T <: (Int, String)` is `Int` there, stuck in
    * scalac), so its reduction is trusted on a ground scrutinee, and where the first case's pattern
    * matches whatever the scrutinee's abstract parts are (`covers`).
    */
  def trusted(matched: MatchType)(using Context): Option[Type] =
    matched.reduced.filter(_ =>
      !empty(matched.scrutinee) && (ground(matched.scrutinee) ||
        matched.cases.headOption.exists(first => Covering(first).holds(matched.scrutinee)))
    )

  // `Any`, a binder of the case met once, or a tuple of such patterns over a tuple of the
  // scrutinee's arity: the subtype test scalac makes succeeds whatever the parts are.
  final private class Covering(first: MatchTypeCase)(using Context) {

    def holds(scrutinee: Type): Boolean = {
      val bound = binders(first.pattern)
      bound.distinct == bound && covers(first.pattern, scrutinee)
    }

    private def binder(tpe: TypeOrWildcard) = tpe match {
      case ref: TypeParamRef if ref.binder eq first => List(ref.paramNum)
      case _                                        => Nil
    }

    private def binders(pattern: TypeOrWildcard): List[Int] = pattern match {
      case applied: AppliedType => applied.args.flatMap(binders)
      case other                => binder(other)
    }

    private def covers(pattern: TypeOrWildcard, scrutinee: Type): Boolean =
      (pattern, scrutinee.dealias) match {
        case (any: Type, _) if any.isSameType(defn.AnyType) => true
        case (ref, _) if binder(ref).nonEmpty               => true
        case (tuple: AppliedType, applied: AppliedType)     => tuples(tuple, applied)
        case _                                              => false
      }

    private def tuples(tuple: AppliedType, applied: AppliedType): Boolean =
      World.classNamed(tuple).exists(_.displayFullName == s"scala.Tuple${tuple.args.size}") &&
        World.classNamed(applied) == World.classNamed(tuple) &&
        tuple.args.lazyZip(applied.args).forall {
          case (part, written: Type) => covers(part, written)
          case _                     => false
        }

  }

  /** Whether a scrutinee may be one scalac finds uninhabited, where it leaves the match stuck: it,
    * or a type argument in it at any depth, is below `Nothing` (`(Nothing, Int)`, an
    * `A <: Nothing`, a member bounded so). One that cannot be told may.
    */
  private def empty(tpe: TypeOrWildcard)(using Context): Boolean = tpe match {
    case t: Type =>
      Try(t.isSubType(defn.NothingType) || (t.dealias match {
        case applied: AppliedType => applied.args.exists(empty)
        case _                    => false
      })).getOrElse(true)
    case _ => false
  }

  /** A type built of static classes and constants alone: no type parameter, abstract member, path
    * or other form a reduction would have to reason about.
    */
  private def ground(tpe: TypeOrWildcard)(using Context): Boolean = tpe match {
    case ref: TypeRef if ref.dealias ne ref => ground(ref.dealias)
    case ref: TypeRef                       =>
      ref.optSymbol.exists {
        // `Null` is below every nullable class: tasty-query reduces on it where scalac does not.
        case c: ClassSymbol => World.inObjects(c) && c != defn.NullClass
        case _              => false
      }
    case applied: AppliedType if applied.dealias ne applied => ground(applied.dealias)
    case applied: AppliedType => ground(applied.tycon) && applied.args.forall(ground)
    case _: ConstantType      => true
    case _                    => false
  }

}
