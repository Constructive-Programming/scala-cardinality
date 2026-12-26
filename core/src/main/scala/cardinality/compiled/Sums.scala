package cardinality.compiled

import scala.PartialFunction.cond

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Shape
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Modifiers.{Variance, Visibility}
import tastyquery.Symbols.*
import tastyquery.Trees.{ClassDef, DefDef, TermTree, Tree, TypeTree, ValDef}
import tastyquery.Types.*

/** Enums and sealed families as the method side reads them (v1.md §2): the sum of their cases, each
  * the product of its fields. An object or a value case is one value; a class case, a case class or
  * a class nothing extends is the parameters of all its lists, each field public or read by nothing
  * at the site; an intermediate is its own cases, those of the supplied classes that extend it
  * where it is not sealed (`isLevel`), any tuple of its members where nothing does (`isChildless`).
  * A class case something extends is its own values and theirs.
  *
  * A sum with one missing branch is a wrong sum, so a case the model does not read refuses the
  * whole: an anonymous instance, an inner or local subtype, a parameter that is no member and that
  * a member reads.
  *
  * A case whose construction always throws is never built and adds no summand (register D26), and
  * so is every case of a level whose own construction does.
  *
  * What the reading does not cover yet stays `Uncovered`: a construction that inherits an abstract
  * member of the empty type; an enum's value case, or an enum class, under a sealed family; a given
  * instance; an abstract subtype whose subclasses are not all known; a restricted field or
  * constructor (rule B); a class whose subclasses are not all known; a plain class with no
  * parameter (`class L` and `class L()` are one tree); a subtype two levels name at other
  * arguments; an abstract member of the empty type that takes parameters; a sum whose cases the
  * classpath does not list; a subtype without a tree; and a subtype that instantiates its parent
  * otherwise than `Sums.carried` reads.
  */
final private[compiled] class Sums(world: World, classes: DeclaredClasses)(using Context) {
  import Shapes.Env
  import Unread.{Refused, Uncovered}

  // The cases of a sum: each subtype that is one, with the shapes of its fields.
  private type Cases = Either[Unread, List[(Symbol, List[Shape])]]

  /** The sum an enum or a sealed class or trait is, its type parameters standing for `arguments`.
    */
  def of(tree: ClassDef, arguments: List[Shape], env: Env): Either[Unread, Shape] = {
    val level = new Level(tree, arguments, env)
    (if (tree.symbol.isEnum) level.enumCases else level.familyCases).flatMap { cases =>
      // A subtype under two sealed levels is one case, which each of them reads.
      Sums
        .apart(cases.map(_._1))
        .map(twice => Uncovered(s"a sealed subtype reached twice: ${twice.displayFullName}"))
        .toLeft(Shape.Sum(cases.distinctBy(_._1).map((_, fields) => Shape.Product(fields))))
    }
  }

  /** An enum's class case as a type of its own: its summand in the enum, its type parameters
    * standing for `arguments`. Nothing extends it.
    */
  def enumCase(tree: ClassDef, arguments: List[Shape], env: Env): Either[Unread, Shape] =
    new Level(tree, arguments, env).alone

  // One level of a sum: the enum or sealed template, what its type parameters stand for, and where
  // it is read from.
  final private class Level(tree: ClassDef, arguments: List[Shape], env: Env) {
    private val symbol = tree.symbol

    def enumCases: Cases = {
      val cases = symbol.sealedChildren
      val singletons = Sums.singletons(symbol)
      for {
        // An enum has a case: none means the classpath lacks the annotation that lists them.
        _ <- Either.cond(cases.nonEmpty, (), unlisted)
        read <- Traversals.sequence(cases.map {
          case cls: ClassSymbol  => summand(cls, tree :: cls.tree.toList)
          case value: TermSymbol => summand(value, tree :: singletons)
        })
      } yield read.flatten
    }

    // The level where it is no sum but one case, named by itself.
    def alone: Either[Unread, Shape] =
      construction(tree).flatMap(built =>
        if (built) own.map(Shape.Product(_)) else Right(Shape.Sum(Nil))
      )

    // What the level's own constructor builds.
    private def own: Either[Unread, List[Shape]] =
      accessRefusal(symbol, tree).toLeft(()).flatMap(_ => classes.fields(tree, arguments, env))

    // A case's summand where every template that builds it is built (register D26), else none.
    private def summand(c: ClassSymbol | TermSymbol, templates: List[ClassDef]): Cases =
      Traversals.sequence(templates.map(construction)).flatMap { built =>
        if (built.forall(identity)) caseFields(c).map(fields => List(c -> fields)) else Right(Nil)
      }

    // Whether a template is ever built (register D26): not where building an instance evaluates
    // something that always throws, in itself or in a template of the module it extends, the
    // measured member's own initializer aside. One that inherits an abstract member of the empty
    // type is not read yet (its own is its level's).
    private def construction(template: ClassDef): Either[Unread, Boolean] = {
      val above = template.symbol.linearization.drop(1).filter(world.ofModule).flatMap(_.tree)
      Either.cond(
        above.forall(absurdMembers(_).isEmpty),
        !world.unbuilt(template.symbol, Some(env.site)),
        Uncovered(
          s"a construction that inherits a member of the empty type: ${template.symbol.displayFullName}"
        )
      )
    }

    // A sealed family's cases: those its file declares, each read whole or the family refused.
    def familyCases: Cases =
      construction(tree)
        .flatMap(built => if (built) uninhabited(tree) else Right(true))
        .flatMap(isUninhabited =>
          if (isUninhabited) Right(Nil) else members.fold(namedCases)(Right(_))
        )

    // A family no named class extends, as one case.
    private def members: Option[List[(Symbol, List[Shape])]] =
      Sums
        .members(world, symbol)(classes.record(tree, arguments, env).toOption, Shape.Product(Nil))
        .map(held => List(symbol -> List(held)))

    private def namedCases: Cases = {
      val children = Sums.children(world, symbol)
      val (named, unnamed) =
        children.partition(c => (c != symbol || !symbol.isAbstractClass) && World.inObjects(c))
      // Estimate: the named cases alone, a lower bound (docs/plans/estimates.md).
      if (
        unnamed.nonEmpty &&
        Estimates.refuses(s"a lower bound, the named cases of a sealed family: ${symbol.name}")
      )
        Left(Refused(hiding(unnamed)))
      // A family without subtypes has no value; one something extends has them listed.
      else if (children.isEmpty && world.extended(symbol)) Left(unlisted)
      else Traversals.sequence(named.map(subtype)).map(_.flatten)
    }

    // Why a family with cases no name reaches is not read. A local or anonymous subclass registers
    // a sealed family as its own child.
    private def hiding(unnamed: List[ClassSymbol | TermSymbol]) =
      unnamed
        .find(_ != symbol)
        .fold(s"sealed family has local or anonymous subclasses in its file: ${symbol.name}")(
          child => s"sealed subtype is an inner or local class: ${child.name}"
        )

    private def unlisted: Unread =
      Uncovered(s"a sum whose cases are not listed: ${symbol.displayFullName}")

    // The cases one subtype adds to the family's sum.
    private def subtype(child: ClassSymbol | TermSymbol): Cases = child match {
      // A given object; one with parameters is a class, which the class's own checks stop.
      case value: TermSymbol if value.isGivenOrUsing =>
        Left(Uncovered(s"a sealed family with a given instance: ${symbol.displayFullName}"))
      // An enum's value case under a family of its own is the enum's construction to read first.
      case value: TermSymbol if value.isEnumCase =>
        Left(Uncovered(s"an enum case under a sealed family: ${value.displayFullName}"))
      case value: TermSymbol =>
        value.moduleClass
          .fold(Right(Nil))(Shapes.tree(_).map(List(_)))
          .flatMap(summand(value, _))
      // A concrete level's own values, beside those of the classes below it.
      case cls: ClassSymbol if cls == symbol => own.map(fields => List(cls -> fields))
      case cls: ClassSymbol                  =>
        Shapes.tree(cls).flatMap(classCases(cls, _))
    }

    // An enum under a sealed family, and a trait or abstract class whose subclasses are not all
    // known, are not read yet.
    private def classCases(cls: ClassSymbol, below: ClassDef): Cases =
      if (cls.isEnum) Left(Uncovered(s"an enum under a sealed family: ${cls.displayFullName}"))
      else if (Sums.isLevel(world, cls))
        instantiated(cls).flatMap(read =>
          new Level(below, read, passed(cls)).familyCases
            .map(_.map((c, fields) => c -> packed(cls, read)(proofs(cls) ++ fields)))
        )
      else if (Sums.isChildless(world, cls))
        instantiated(cls)
          .flatMap(classes.declared(cls, _, passed(cls)))
          .map(record => List(cls -> (proofs(cls) :+ record)))
      else if (cls.isAbstractClass)
        Left(Uncovered(s"a sealed family with an abstract subtype: ${cls.displayFullName}"))
      else summand(cls, List(below))

    // The fields of one case: an object or a value case has none, a class its parameters.
    private def caseFields(child: ClassSymbol | TermSymbol): Either[Unread, List[Shape]] =
      child match {
        case value: TermSymbol =>
          // It has no type parameter, so what it stands for is no field either.
          instantiated(value).map(proofs(value) ++ _)
        case cls: ClassSymbol =>
          Shapes.tree(cls).flatMap { below =>
            shapeRefusal(cls)
              .orElse(accessRefusal(cls, below))
              .toLeft(())
              .flatMap(_ => instantiated(cls))
              .flatMap(read =>
                classes
                  .fields(below, read, passed(cls))
                  .map(fields => packed(cls, read)(proofs(cls) ++ fields))
              )
          }
      }

    // A case's fields with each parameter `cls`, the case or a level above it, keeps hidden: a
    // witness of each value (`carried`).
    private def packed(cls: ClassSymbol, read: List[Shape])(fields: List[Shape]): List[Shape] = {
      val witnesses = cls.typeParams.zip(read).collect {
        case (p, Shape.Atom(id)) if id == Sums.witness(p) => id
      }
      if (witnesses.isEmpty) fields
      else List(Shape.Existential(witnesses, Shape.Product(fields)))
    }

    // Why a class case's shape is not read: a class something extends that is no level, since the
    // classes below it are not all known.
    private def shapeRefusal(cls: ClassSymbol): Option[Unread] =
      Option.when(world.extended(cls))(
        Uncovered(s"a sealed subtype something extends: ${cls.displayFullName}")
      )

    // Why the site may not build or observe every value of a class case.
    private def accessRefusal(cls: ClassSymbol, below: ClassDef): Option[Unread] = {
      val name = cls.displayFullName
      // A parameter nothing at the site reads is one value, however hidden (`DeclaredClasses.unread`).
      val quiet = classes.unread(below, env.site, env)
      val accessors = below.rhs.body.collect {
        // One the site observes (a case field its `_N` shows: `World.observable`) is no refusal.
        case v: ValDef
            if v.symbol.isParamAccessor && !quiet.contains(v.name.toString) &&
              !World.observable(v.symbol, env.site) =>
          v.symbol
      }
      // Each refusal has an estimate: the case's fields read as if public, an upper bound
      // (rule B: no builder makes more than its fields hold; docs/plans/estimates.md).
      def upper(refusal: Unread): Option[Unread] =
        Option.when(
          Estimates.refuses(s"an upper bound, the fields of a case read as public: $name")
        )(
          refusal
        )
      // Rule B: a constructor the site may call (`private[p]` inside `p`) builds every value.
      if (!World.callable(below.rhs.constr.symbol, env.site))
        upper(Uncovered(s"a restricted constructor: $name"))
      // The compiler gives a plain class's parameter without `val` an accessor private to
      // the instance. It is no member; one nothing at the site reads is one value (`quiet`), one a
      // member reads is not read here.
      else if (accessors.exists(_.visibility == Visibility.PrivateThis))
        upper(Refused(s"${Sums.Hides}${cls.name}"))
      // A field the site may not select, or may select on `this` alone (`protected[this]`).
      else if (!accessors.forall(World.selectable(_, env.site)))
        upper(Uncovered(s"a restricted field: $name"))
      else None
    }

    // What a case holds beside its fields: what its clause says of this level's arguments
    // (`Sums.equated`), none where a proof is not read.
    private def equalities(cls: ClassSymbol | TermSymbol): Option[List[Shape]] =
      Traversals
        .defined(Sums.equated(cls, symbol).map(classes.equality(tree, arguments, env)(_)))
        .map(_.flatten)

    private def proofs(cls: ClassSymbol | TermSymbol): List[Shape] =
      equalities(cls).toList.flatten

    // The arguments this level was named with, carried to a subtype's own type parameters as its
    // parent clause passes them (`Shapes.Env.written`).
    private def passed(child: ClassSymbol): Env = {
      val carried =
        Sums.proved(child, symbol)(symbol.typeParams.map(env.written.get), _ => Some(None))
      env.copy(written = env.written ++ child.typeParams.zip(carried.getOrElse(Nil)).collect {
        case (parameter, Some(argument)) => parameter -> argument
      })
    }

    // What a subtype's own type parameters stand for, where this level is applied to
    // `arguments`.
    private def instantiated(child: ClassSymbol | TermSymbol): Either[Unread, List[Shape]] =
      Sums
        .proved(child, symbol)(arguments, p => Some(Shape.Atom(Sums.witness(p))))
        .filter(_ => equalities(child).nonEmpty)
        // Estimate: each of the subtype's own parameters as the type parameter in the first slot of
        // the parent that names it, else as the argument in its place where as many line up, else
        // one opaque value (docs/plans/estimates.md).
        .orElse(
          Estimates.fallback(
            s"a sealed subtype's parameters read as its parent's arguments: ${child.displayFullName}"
          ) {
            val own = Sums.slots(child, symbol)
            val placed = Option.when(own.sizeIs == arguments.size)(arguments)
            own.zipWithIndex.map {
              case ((p, slots), index) =>
                slots.headOption
                  .map(arguments)
                  .collect { case atom: Shape.Atom => atom }
                  .orElse(placed.map(_(index)))
                  .getOrElse(Shape.Atom(s"estimate:${child.displayFullName}#${p.name}"))
            }
          }
        )
        .toRight(
          Uncovered(
            "a sealed subtype that does not pass its own parameters to its parent: " +
              child.displayFullName
          )
        )

  }

  // The abstract members of the empty type a template declares, each by its parameters.
  private def absurdMembers(template: ClassDef): List[List[ValDef]] = template.rhs.body.collect {
    case v: ValDef if v.symbol.isAbstractMember && nothing(v.tpt)       => Nil
    case d: DefDef if d.symbol.isAbstractMember && nothing(d.resultTpt) => Shapes.parameters(d)
  }

  private def nothing(tpt: TypeTree): Boolean = tpt.toType.isSameType(defn.NothingType)

  // Whether a level declares an abstract member of the empty type: every case inherits it and no
  // pure, total body implements `Nothing`, so the level has no value. One that takes parameters is
  // implemented where a parameter's type is empty, which is not read here.
  private def uninhabited(level: ClassDef): Either[Unread, Boolean] = {
    val members = absurdMembers(level)
    Either.cond(
      members.forall(_.isEmpty),
      members.nonEmpty,
      Uncovered(
        s"an abstract member of the empty type with parameters: ${level.symbol.displayFullName}"
      )
    )
  }

}

private[compiled] object Sums {

  /** A parameter of a level whose argument is one type with another's, or is a type. */
  type Same = (ClassTypeParamSymbol, ClassTypeParamSymbol | Type)

  /** Why the stored side does not read a built subtype of a sealed family: an enum, or one whose
    * subclasses are not all known; a level below is read as its own sum.
    */
  def unreadSubtype(world: World, cls: ClassSymbol): Option[String] =
    if (cls.isEnum) Some(s"an enum under a sealed family: ${cls.displayFullName}")
    else if (isLevel(world, cls) || isChildless(world, cls)) None
    else if (cls.isAbstractClass)
      Some(s"a family with an abstract subtype: ${cls.displayFullName}")
    else if (world.extended(cls))
      Some(s"a family with a subtype something extends: ${cls.displayFullName}")
    // A subtype nothing extends is final in the closed world, written so or not: it is read.
    else None

  /** The witness a case's hidden type parameter is in each of its values (`carried`). */
  def witness(parameter: ClassTypeParamSymbol): String =
    s"${parameter.owner.displayFullName}#${parameter.name}"

  /** Whether a level has instances and every one is of an anonymous, a local or an inner class. The
    * first two register a sealed family as its own child.
    */
  def unnamed(world: World, level: ClassSymbol)(using Context): Boolean = {
    val found = children(world, level)
    level.isAbstractClass && found.nonEmpty && found.forall(c => c == level || !World.inObjects(c))
  }

  /** Estimate: a family no named class extends (`unnamed`) as any tuple of its members, as a
    * template that is not sealed is read; as one value where `read` does not take them: some class
    * without a name builds one.
    */
  def members[A](world: World, level: ClassSymbol)(read: => Option[A], one: => A)(using
      Context
  ): Option[A] =
    Estimates.mode.filter(_ => unnamed(world, level)).flatMap { _ =>
      Estimates.recording(read) match {
        case (Some(held), logged) =>
          Estimates.replay(logged)
          Estimates.fallback(
            "a guess, the members of a sealed family whose instances are all anonymous or local: " +
              level.name
          )(held)
        case (None, _) =>
          Estimates.fallback(
            s"a lower bound, one value of a sealed family no named class extends: ${level.name}"
          )(one)
      }
    }

  /** Why a sealed subtype is not read: a plain parameter, which no member shows. */
  val Hides = "sealed subtype hides a parameter: "

  /** The templates an enum's value cases are built by: the companion that holds them, whose
    * initializer builds every value case, and the anonymous class of one with its own `extends`
    * clause.
    */
  def singletons(enumClass: ClassSymbol)(using Context): List[ClassDef] = {
    val values = enumClass.sealedChildren.collect { case value: TermSymbol => value }
    val companion = values.flatMap(_.owner.tree.toList.collect { case holder: ClassDef => holder })
    (companion ++ values.flatMap(_.tree.toList.flatMap(World.classes))).distinct
  }

  /** Whether a class is a level of a sealed family, the sum of the subtypes below it: a sealed one,
    * or one the program extends, a trait or abstract class (owner ruling 2026-12-22) or a concrete
    * class, whose own values are one more case (owner ruling 2026-12-24). One nothing extends is
    * none (`isChildless`). Named by itself, one that is not sealed is any tuple of its members
    * (`OpenRecords`), in no family.
    */
  def isLevel(world: World, c: ClassSymbol): Boolean = Shapes.isFamily(c) || isOpenLevel(world, c)

  /** Whether a class is a level that is not sealed. */
  def isOpenLevel(world: World, c: ClassSymbol): Boolean =
    openBelow(world, c).exists(_.nonEmpty)

  /** Whether a class is a trait or abstract class, not sealed, that nothing in the program extends:
    * a new body may still implement it, so in a family too it is any tuple of its members, as it is
    * by itself (owner ruling 2026-12-22).
    */
  def isChildless(world: World, c: ClassSymbol): Boolean =
    c.isAbstractClass && openBelow(world, c).exists(_.isEmpty)

  // The classes that extend a class that is no sealed family, where all are known.
  private def openBelow(world: World, c: ClassSymbol): Option[List[ClassSymbol]] =
    if (isOpen(c)) world.below(c) else None

  private def isOpen(c: ClassSymbol): Boolean =
    !c.isEnum && !Shapes.isFamily(c)

  /** The direct subtypes of a level: those the compiler lists for a sealed one, those the program
    * supplies for another, a concrete one's own values under its own name.
    */
  def children(world: World, level: ClassSymbol)(using
      Context
  ): List[ClassSymbol | TermSymbol] =
    if (isOpenLevel(world, level))
      Option.when(!level.isAbstractClass)(level).toList ++
        world
          .below(level)
          .toList
          .flatten
          .filter(_.parentClasses.contains(level))
          .map(c => c.moduleValue.getOrElse(c))
    else level.sealedChildren

  /** A family's subtypes as its own level counts them (`Stored`): a case under one of its levels is
    * that level's (a sealed trait that extends a sealed class makes its cases the class's too).
    */
  def ownCases(world: World, parent: ClassSymbol)(using
      Context
  ): List[ClassSymbol | TermSymbol] = {
    val found = children(world, parent)
    val levels = found.collect {
      case c: ClassSymbol if c != parent && isLevel(world, c) => c
    }
    found.filterNot { child =>
      val cls = child match {
        case c: ClassSymbol => Some(c)
        case v: TermSymbol  => v.moduleClass
      }
      // One whose clause names this level itself beside the sublevel extends it twice.
      cls.exists(c =>
        levels.exists(level => level != c && c.isSubClass(level)) &&
          !c.tree.exists(_.rhs.parents.exists(clauseNames(_, parent)))
      )
    }
  }

  // Whether a parent of a template is one somebody wrote (the compiler's own have no extent) that
  // names `parent`.
  private def clauseNames(clause: Tree, parent: ClassSymbol)(using Context): Boolean = {
    val named = clause match {
      case tree: TypeTree => Some(tree.toType)
      case term: TermTree => World.valued(term.tpe)
      case _              => None
    }
    !clause.pos.isZeroExtent && named.flatMap(World.classNamed).contains(parent)
  }

  /** The cases a family counts, through its levels. */
  def leaves(world: World, parent: ClassSymbol)(using Context): List[Symbol] =
    ownCases(world, parent).flatMap {
      case cls: ClassSymbol if cls != parent && isLevel(world, cls) => leaves(world, cls)
      case leaf                                                     => List(leaf)
    }

  /** The cases a family counts, each with what its own type parameters stand for where the family
    * is applied to `arguments`, none where its clauses do not say (`carried`).
    */
  def instances[A](world: World, parent: ClassSymbol, arguments: List[A])(using
      Context
  ): List[(Symbol, Option[List[A]])] =
    ownCases(world, parent).flatMap { child =>
      (child, carried(child, parent, arguments)) match {
        case (c: ClassSymbol, Some(passed)) if c != parent && isLevel(world, c) =>
          instances(world, c, passed)
        case (c: ClassSymbol, _) if c == parent => List(c -> Some(arguments))
        case (leaf, passed)                     => List(leaf -> passed)
      }
    }

  /** Of the cases a family's levels reach, one reached twice that is no single case: each level may
    * give the family its own arguments (`World.reachesTwice`). Any other holds the same values
    * under each of its levels, so it counts once.
    */
  def apart(reached: List[Symbol])(using Context): Option[Symbol] =
    reached.diff(reached.distinct).find {
      case c: ClassSymbol => World.reachesTwice(c)
      case v: TermSymbol  => v.moduleClass.exists(World.reachesTwice)
      case _              => true
    }

  /** How a subtype stands for its parent applied to `arguments`, by its clause: what each of its
    * own type parameters stands for, the argument of the parent's slot that carries it.
    * `C[Y] extends P[a]` holds the values of `C[t]` in `P[t]`, for every `t`, where each of the
    * subtype's parameters is passed to exactly one slot, bounded as the slot is (so every `t` the
    * parent admits the subtype admits), of its own variance or invariant where its fields keep the
    * slot's polarity (`keepsPolarity`), and every other slot is pinned bottom-up (`Nothing` into a
    * covariant one, `Any` into a contravariant one). A slot pinned to another type, a parameter no
    * slot or two slots carry, another bound and another variance each need more than this reads:
    * none.
    */
  def carried[A](
      child: ClassSymbol | TermSymbol,
      parent: ClassSymbol,
      arguments: List[A]
  )(using Context): Option[List[A]] =
    Option.when(equated(child, parent).isEmpty)(proved(child, parent)(arguments, _ => None)).flatten

  /** As `carried`, a parameter several slots carry and a slot pinned to a type read too: a member
    * of `P[a, b]` only where the arguments there are one type, or that type, which the caller must
    * hold beside it (`equated`).
    */
  def proved[A](child: ClassSymbol | TermSymbol, parent: ClassSymbol)(
      arguments: List[A],
      free: ClassTypeParamSymbol => Option[A]
  )(using Context): Option[List[A]] = {
    val (parents, parameters) = clause(child)
    val (passed, own) = (Sums.passed(parents, parent), parent.typeParams)
    val bound = slots(child, parent)
    val single = new Slots(
      parameters,
      parent,
      bound.collect { case (parameter, List(at)) => (parameter: Symbol) -> own(at) }.toMap
    )
    val fits = bound.forall {
      case (parameter, List(at)) => single.fits(child, parameter, own(at))
      case (parameter, Nil)      => hidden(parameter, passed)
      case (parameter, several)  => equates(parameter :: several.map(own))
    }
    val settled = passed.toList.flatten.zip(own).forall { (argument, slot) =>
      pinned(argument, slot) || parameters.exists(carries(argument, _)) ||
      typed(argument, slot).nonEmpty
    }
    Option
      .when(passed.exists(_.sizeIs == own.size) && settled && fits)(
        Traversals.defined(
          bound.map((parameter, at) =>
            at.headOption.fold(free(parameter))(slot => Some(arguments(slot)))
          )
        )
      )
      .flatten
  }

  /** What a subtype's clause says of its parent's arguments beside those it passes on: the slots it
    * passes one of its parameters to, by pairs, are one type in each of its values, where `equates`
    * holds (`SimpleLens[S, A] extends Lens[S, S, A, A]` is in `Lens[S, T, A, B]` where `S` is `T`
    * and `A` is `B`), and a slot pinned to a type is that type (`Lit extends Expr[Int]` is in
    * `Expr[A]` where `A` is `Int`), or one it is below or above where the slot is variant.
    */
  def equated(child: ClassSymbol | TermSymbol, parent: ClassSymbol)(using
      Context
  ): List[Same] =
    slots(child, parent)
      .map((parameter, at) => parameter -> at.map(parent.typeParams))
      .filter((parameter, at) => equates(parameter :: at))
      .flatMap((_, at) => at.zip(at.drop(1))) ++
      passed(clause(child)._1, parent).toList.flatten
        .zip(parent.typeParams)
        .flatMap((argument, slot) => typed(argument, slot).map(slot -> _))

  /** Whether what a subtype's clause says of its parent's arguments (`equated`) holds of the types
    * they `stand` for, where those name classes alone.
    */
  def admits(child: ClassSymbol | TermSymbol, parent: ClassSymbol)(
      stand: ClassTypeParamSymbol => Option[Type]
  )(using Context): Option[Boolean] =
    Traversals
      .defined(equated(child, parent).map { (slot, other) =>
        val same = other match {
          case tpe: Type               => Some(tpe)
          case p: ClassTypeParamSymbol => stand(p)
        }
        stand(slot).zip(same).flatMap(Shapes.admits(slot.declaredVariance, _, _))
      })
      .map(_.forall(identity))

  // The type of classes alone an unbounded slot is pinned to.
  private def typed(argument: TypeOrWildcard, slot: ClassTypeParamSymbol)(using
      Context
  ): Option[Type] =
    Some(argument).collect {
      case tpe: Type
          if !pinned(tpe, slot) && Shapes.unbounded(slot.declaredBounds) && Shapes.ground(tpe) =>
        tpe
    }

  // Whether a parameter several slots carry only says that their arguments are one type: it and
  // they are invariant and unbounded.
  private def equates(related: List[ClassTypeParamSymbol])(using Context): Boolean =
    related.forall(p =>
      p.declaredVariance == Variance.Invariant && Shapes.unbounded(p.declaredBounds)
    )

  // A parameter the clause does not mention, unbounded and invariant, is one the value was built
  // at and keeps hidden: the caller's witness of it, where it reads one (`C[A, M] extends P[A]` in
  // `P[a]` holds `∃M. C[a, M]`).
  private def hidden(parameter: ClassTypeParamSymbol, passed: Option[List[TypeOrWildcard]])(using
      Context
  ): Boolean =
    !passed.toList.flatten.exists(World.mentions(_, Set(parameter))) &&
      Shapes.unbounded(parameter.declaredBounds) &&
      parameter.declaredVariance == Variance.Invariant

  private def passedArguments(tpe: Type)(using Context): List[TypeOrWildcard] = tpe.dealias match {
    case applied: AppliedType => applied.args
    case _                    => Nil
  }

  // The subtype's clause and its own type parameters: a class's parents; for an object or a
  // value case, which has none, the object's parents, those of the anonymous class a value case
  // with its own `extends` clause is an instance of, or the value case's declared type.
  private def clause(child: ClassSymbol | TermSymbol)(using
      Context
  ): (List[TypeOrMethodic], List[ClassTypeParamSymbol]) = child match {
    case cls: ClassSymbol  => cls.parents -> cls.typeParams
    case value: TermSymbol =>
      value.moduleClass
        .orElse(value.tree.toList.flatMap(World.classes).map(_.symbol).headOption)
        .fold(List[TypeOrMethodic](value.declaredType))(_.parents) -> Nil
  }

  // A subtype's own type parameters, its parent, and the one slot each parameter carried by
  // exactly one slot is passed to.
  final private class Slots(
      parameters: List[ClassTypeParamSymbol],
      parent: ClassSymbol,
      slots: Map[Symbol, ClassTypeParamSymbol]
  )(using Context) {

    // Whether a parameter passed to `slot` admits what the slot admits, with its variance.
    def fits(
        child: ClassSymbol | TermSymbol,
        parameter: ClassTypeParamSymbol,
        slot: ClassTypeParamSymbol
    ): Boolean =
      implied(parameter.declaredBounds.low, slot.declaredBounds.low) &&
        implied(parameter.declaredBounds.high, slot.declaredBounds.high) &&
        (slot.declaredVariance == parameter.declaredVariance ||
          parameter.declaredVariance == Variance.Invariant &&
          keepsPolarity(child, parameter, slot.declaredVariance == Variance.Covariant))

    // A bound the slot's own bound implies: the same type, or the parameter another slot carries
    // where the slot is bounded by that slot's parameter (`D[A <: B, B] extends Q[A, B]`).
    private def implied(mine: Type, theirs: Type): Boolean = (mine, theirs) match {
      case (_: TypeLambda, _) | (_, _: TypeLambda)                                => false
      case (ref: TypeRef, other: TypeRef) if ref.optSymbol.exists(slots.contains) =>
        ref.optSymbol.flatMap(slots.get) == other.optSymbol
      case _ =>
        !World.mentions(mine, parameters.toSet) &&
        !World.mentions(theirs, parent.typeParams.toSet) && mine.isSameType(theirs)
    }

  }

  // Whether an invariant parameter passed to a variant slot adds no values there. `C[S] extends
  // P[S]` in `P[T]` holds `C[S]` for every `S` the slot admits (below `T` in a covariant slot,
  // above it in a contravariant one). Where every constructor parameter of a concrete class
  // mentions the parameter only at the slot's polarity, each such `C[S]` is a `C[T]` (`F(S) <:
  // F(T)`), so the union is `C[T]`'s values. A field the other way (`f: A => Boolean` beside a
  // covariant slot) holds functions a holder of `P[T]` cannot apply, and a sealed level below may
  // pass the parameter on to such a field: neither is read.
  private def keepsPolarity(
      child: ClassSymbol | TermSymbol,
      parameter: ClassTypeParamSymbol,
      positive: Boolean
  )(using
      Context
  ): Boolean = child match {
    case cls: ClassSymbol if !cls.isAbstractClass =>
      cls.tree.exists { tree =>
        val constructor = tree.rhs.constr
        val copies = Shapes.typeParameters(constructor).zip(cls.typeParams).collect {
          case (copy, p) if p == parameter => copy
        }
        Shapes
          .parameters(constructor)
          .forall(p => polar(p.tpt.toType, copies.toSet + parameter, positive))
      }
    case _ => false
  }

  // Whether a type mentions `parameters` only where `allowed` holds: a class's covariant argument
  // keeps the polarity, a contravariant one flips it, an invariant one or any other form may not
  // mention them. Aliases are expanded first, so a class's slots meet its own arguments.
  private def polar(tpe: TypeOrWildcard, parameters: Set[Symbol], allowed: Boolean)(using
      Context
  ): Boolean = (tpe match {
    case t: Type => t.dealias
    case other   => other
  }) match {
    case ref: TypeRef if ref.optSymbol.exists(parameters) => allowed
    case by: ByNameType       => polar(by.resultType, parameters, allowed)
    case applied: AppliedType =>
      val slots = World.classNamed(applied.tycon).toList.flatMap(_.typeParams)
      !World.mentions(applied.tycon, parameters) && slots.sizeIs == applied.args.size &&
      applied.args.lazyZip(slots).forall { (argument, slot) =>
        slot.declaredVariance match {
          case Variance.Covariant     => polar(argument, parameters, allowed)
          case Variance.Contravariant => polar(argument, parameters, !allowed)
          case Variance.Invariant     => !World.mentions(argument, parameters)
        }
      }
    case other => !World.mentions(other, parameters)
  }

  // A slot every instantiation admits: `Nothing` in a covariant one, `Any` in a contravariant one.
  private def pinned(argument: TypeOrWildcard, slot: ClassTypeParamSymbol)(using
      Context
  ): Boolean =
    argument match {
      case tpe: Type =>
        (slot.declaredVariance == Variance.Covariant && tpe.isSameType(defn.NothingType)) ||
        (slot.declaredVariance == Variance.Contravariant && tpe.isSameType(defn.AnyType))
      case _ => false
    }

  // The arguments a subtype's clause passes to `parent`.
  private def passed(parents: List[TypeOrMethodic], parent: ClassSymbol)(using Context) =
    parents.collectFirst {
      case tpe: Type if World.classNamed(tpe).contains(parent) => passedArguments(tpe)
    }

  // Each of a subtype's own type parameters, with the slots of `parent` its clause passes it to.
  private def slots(child: ClassSymbol | TermSymbol, parent: ClassSymbol)(using
      Context
  ): List[(ClassTypeParamSymbol, List[Int])] = {
    val (parents, parameters) = clause(child)
    val arguments = passed(parents, parent).toList.flatten.zipWithIndex
    parameters.map(p => p -> arguments.collect { case (a, index) if carries(a, p) => index })
  }

  // Whether a clause's argument is the subtype's own type parameter.
  private def carries(argument: TypeOrWildcard, parameter: ClassTypeParamSymbol)(using
      Context
  ): Boolean =
    cond(argument) { case ref: TypeRef => ref.optSymbol.contains(parameter) }

}
