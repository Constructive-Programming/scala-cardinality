package cardinality.compiled

import scala.util.Try

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.{Binding, Shape}
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Modifiers.{OpenLevel, Visibility}
import tastyquery.SourceLanguage
import tastyquery.Symbols.*
import tastyquery.Trees.*
import tastyquery.Types.*

/** What the classes around a member supply to its body (slice S4, v1.md §2): a member of a class
  * runs on an instance, so it reads what the instance holds. A value of a capability record is read
  * the same way, as what its template supplies as a receiver (`record`), and one of a dependency's
  * record without TASTy as what its members supply (`dependency`).
  *
  *   - Every parameter of the class's primary constructor is a value of the environment, `val` or
  *     not, whatever its visibility: the member is inside the class. (Its primary constructor is
  *     callable there: the member's site is rule B's site.)
  *   - Every abstract member of the class is a capability: a value of its type, or for a method one
  *     function from all its parameters to its result. One with a one-valued result supplies
  *     nothing: every body builds that value without it.
  *   - A concrete member supplies nothing: it computes from what the environment already holds.
  *     That holds where no class of the program overrides it (the closed world, `ClosedProgram`);
  *     one a class of the program overrides varies across instances, and is a capability as an
  *     abstract member is, its own body one of its behaviors.
  *   - The class's type parameters are atoms, or rigid constructors for `F[_]` (`Shapes.binder`),
  *     and so are its abstract type members, declared or inherited, on its own instance
  *     (`Receivers.typeMember`). An export's alias, bounded by one type on both sides, is that type
  *     (`PathTypes.follow`).
  *   - A class that inherits is read by its own state alone where every member it inherits is
  *     implemented and none can be overridden: a concrete class that is final or that nothing
  *     extends. An object is such a template with no state.
  *   - A class that inherits and is abstract or may be extended reads what it inherits as it
  *     resolves it: an abstract member is a capability, read from its signature as the class sees
  *     it, and a concrete one supplies nothing where no class of the program overrides it.
  *
  * A class around the class, and one around an object the member is in, supplies the same: an inner
  * instance holds its outer one.
  *
  * A sealed family or an enum is one value of its sum as a receiver: which case, and what the case
  * holds (`split`). Not read yet, each a `Left` naming it: a concrete sealed class or an enum
  * case's own class; a sum this reading does not take (`Readings` still counts an ω goal past an
  * enum built from nothing: finite programs bound it at ω); a class that reaches one parent through
  * two of its parents with other type arguments, or whose inherited members are not read; a parent
  * in a class or a body, a parent whose private constructor parameters a subclass passes, a
  * constructor field something overrides, and for a class that is not fixed a parent without TASTy
  * that is no trait; an overridden member a behavior of which may call the measured one
  * (`Reentry`), or overriders the classes read do not settle; a self type `SelfTypes` does not read
  * (one it reads supplies what its class does); a type parameter of another kind than `F[_]` that a
  * type read names; an abstract type member of a sum, a bounded one or one of another kind than
  * `F[_]`, a bounded one two enclosing instances hold, one of a class no class written elsewhere
  * extends, one another declaration of its name bounds or hides; a capability with type parameters
  * of its own; a deferred inline member whose type may be empty, or a deferred `inline val` an
  * inline body reads; and what implicit search chooses (S5's remainder): a contextual parameter
  * without a name, an abstract given without a name, an abstract extension method. A given written
  * `= deferred` is a capability like an abstract member.
  */
final private[compiled] class Receivers(world: World, shapes: Shapes, including: Boolean = false)(
    using Context
) {
  import Unread.Uncovered

  private val reentry = new Reentry(world)
  private val bounds = new Bounds(shapes)

  /** The classes around a member, outermost first. An object holds no state of its own; a
    * definition a class is written in is skipped (`Readings.enclosing` reads its methods, whose
    * parameters a local class captures); an anonymous class is read as the final template it is.
    */
  def around(owner: Symbol): Either[String, List[ClassDef]] = owner match {
    case _: PackageSymbol => Right(Nil)
    // A definition a class is written in: `Readings` reads what its methods supply.
    case term: TermSymbol                  => around(term.owner)
    case c: ClassSymbol if c.isModuleClass =>
      for {
        tree <- World.tree(c)
        _ <- inherits(tree)
        outer <- around(c.owner)
      } yield outer
    case c: ClassSymbol =>
      for {
        tree <- World.tree(c)
        _ <- covered(tree)
        outer <- around(c.owner)
      } yield outer :+ tree
    case other => Left(s"an enclosing definition: ${other.name}")
  }

  // What a template that inherits may still be read as: its own state alone. That holds where
  // every member it inherits is implemented and none can be overridden (an object, a concrete
  // class that is final or that nothing extends: the closed world's final), so that each computes
  // from what the template holds.
  //
  // A template that may be extended, or is abstract, reads what it inherits as it resolves it
  // (`inherited`): an abstract member is a capability, a concrete one computes from the instance
  // where nothing overrides it.
  //
  // A parent's constructor parameters are state its members may read: a function of what the
  // template holds where the template, or a class it extends, passes their arguments; where a
  // subclass passes them, each is a free value, which a public field of the parent observes (a
  // capability, `free`) and a private one, or a field the line overrides, hides (not read). A
  // constructor field something overrides is two values, what the parent was given and what its
  // getter answers (not read). A parent in a class holds that class's instance too, reached through
  // whatever path names it (not read). A fixed template reads its module's parents alone; one of
  // them without a tree (compiled from Java) is not read. A template that is not fixed reads every
  // parent, and one without a tree that is no trait sets state in constructors no signature shows.
  private def inherits(tree: ClassDef): Either[String, Unit] = {
    val c = tree.symbol
    val parents = World.ancestors(c)
    val whole = fixed(c)
    val overriddenField = (c :: parents).flatMap(fields).find { field =>
      world.overriding(c, field) == ClosedProgram.Overriding.Supplied
    }
    overriddenField
      .map(field =>
        s"an enclosing class with a constructor field something overrides: ${field.name}"
      )
      .orElse(
        parents
          .filter(parent => !whole || world.ofModule(parent))
          .flatMap(parent => why(c, parent, whole).map(reason => s"$reason: ${parent.name}"))
          .headOption
      )
      .toLeft(())
  }

  private def fields(k: ClassSymbol): List[TermSymbol] = k.declarations.collect {
    case field: TermSymbol if field.isParamAccessor => field
  }

  // Why `parent` keeps the template `c` from being read (`inherits`), if it does; `whole` where
  // `c` is fixed.
  private def why(c: ClassSymbol, parent: ClassSymbol, whole: Boolean): Option[String] =
    if (!instanceFree(c, parent)) Some("a parent with constructor parameters or in a class")
    else
      parent.tree match {
        case Some(_) =>
          val hidden = hiddenField(c, parent)
          Option.when(!passed(c, parent) && hidden)(
            "a parent with constructor parameters or in a class"
          )
        case None if whole           => Some("a parent compiled from Java")
        case None if !parent.isTrait => Some("a parent without TASTy that is no trait")
        case None                    => None
      }

  // A parent nested in objects alone, or written in a method body that also encloses the
  // template (objects and packages around both otherwise), holds no instance around it: what
  // that body captures, the template's members see as well (`Readings.enclosing`).
  private def instanceFree(c: ClassSymbol, parent: ClassSymbol): Boolean = {
    val enclosing = World.owners(c).toSet
    World.owners(parent.owner).forall {
      case k: ClassSymbol => k.isModuleClass
      case k: TermSymbol  => enclosing(k)
      case k              => k.isPackage
    }
  }

  // A private field of `parent`, or one the line answers otherwise than the parameter it was
  // given.
  private def hiddenField(c: ClassSymbol, parent: ClassSymbol): Boolean =
    fields(parent).exists { field =>
      !field.isPublic || Try(Receivers.resolved(field, c)).toOption.exists(_ != field)
    }

  // Whether the template, or a class it extends, passes the arguments of `parent`'s constructor.
  private def passed(c: ClassSymbol, parent: ClassSymbol): Boolean =
    (c :: World.ancestors(c)).exists { k =>
      k != parent && k.tree.exists(_.rhs.parents.exists {
        case term: TermTree =>
          term.tpe match {
            case tpe: Type => World.classNamed(tpe).contains(parent)
            case _         => false
          }
        case _ => false
      })
    }

  // A parent's field whose argument a subclass passes: a value each instance chooses (a private
  // one refuses the template first, in `inherits`).
  private def free(c: ClassSymbol, member: TermSymbol): Boolean =
    member.isParamAccessor && member.owner != c && !passed(c, member.owner.asClass)

  // `abstract final` is legal and implements nothing.
  private def fixed(c: ClassSymbol): Boolean =
    c.isModuleClass || (!c.isAbstractClass && !c.isTrait && world.finalClass(c))

  // The members a template that is not fixed inherits as it resolves them: each ancestor's member
  // no class nearer the template replaces (a universal marker's aside). None for a fixed one,
  // which implements all it inherits, and a `Left` where a signature is not read.
  private def inherited(c: ClassSymbol): Either[String, List[TermOrTypeSymbol]] =
    inheritance.getOrElseUpdate(c, inheritedOf(c))

  private val inheritance =
    scala.collection.mutable.Map.empty[ClassSymbol, Either[String, List[TermOrTypeSymbol]]]

  private def inheritedOf(c: ClassSymbol): Either[String, List[TermOrTypeSymbol]] =
    if (fixed(c)) Right(Nil)
    // A parent two of its parents extend with other type arguments is read once by the
    // linearization: not read yet.
    else if (World.reachesTwice(c))
      Left(
        s"an enclosing class that reaches a parent through two parents with other type arguments: ${c.name}"
      )
    else
      try {
        Right(
          World
            .ancestors(c)
            .flatMap(_.declarations)
            .filter {
              case _: ClassSymbol | _: TypeParamSymbol                                    => false
              case member: TermSymbol if member.isModuleVal || Receivers.accessor(member) => false
              case member                                                                 =>
                !member.isPrivate && !member.isSynthetic && !World.isConstructor(member) &&
                Receivers.resolved(member, c) == member
            }
            .distinct
        )
      } catch {
        case scala.util.control.NonFatal(_) =>
          Left(s"an enclosing class whose inherited members are not read: ${c.name}")
      }

  // What the members of a class run on: an instance of it, and of its self type.
  private def covered(tree: ClassDef): Either[String, Unit] =
    for {
      read <- SelfTypes
        .instance(tree)
        .toRight(s"an enclosing class with a self type: ${tree.symbol.name}")
      _ <- Traversals.sequence((tree :: read.templates).distinct.map(readable))
    } yield ()

  private def readable(tree: ClassDef): Either[String, Unit] = {
    val c = tree.symbol
    def refused(left: Boolean, what: String) = Either.cond(!left, (), s"$what: ${c.name}")
    // A concrete member a class of the program overrides is a capability of this class; one a
    // class that is not read may override is not known to be either.
    val inheriting = inherited(c)
    val sum = Receivers.split(c)
    for {
      // A sealed family or an enum is the sum of its cases (`split`); a concrete sealed class
      // something extends, a sum with itself among the cases, or an enum case's own class is not
      // read yet.
      _ <- refused(
        !sum && (c.parentClasses.exists(_.isEnum) ||
          c.openLevel == OpenLevel.Sealed && world.extended(c)),
        "an enclosing concrete sealed class or enum case"
      )
      // What a sum receiver inherits, or a case overrides, computes from the case it is, which
      // the sum holds.
      _ <- if (sum) Right(()) else inherits(tree).flatMap(_ => inheriting)
      _ <- refused(unsettled(tree), "an enclosing class whose overriders are not read")
    } yield ()
  }

  // Whether a class that is not read may override a concrete member of the template, own or
  // inherited, which is then not known to be a capability or to compute from the instance.
  private def unsettled(tree: ClassDef): Boolean =
    unsettled(
      tree.symbol,
      tree.rhs.body.collect {
        case member: ValOrDefDef if !Receivers.open(member) => member.symbol
      } ++ inherited(tree.symbol).getOrElse(Nil).collect {
        case member: TermSymbol if !Receivers.abstractLike(member) => member
      }
    )

  private def unsettled(c: ClassSymbol, concrete: List[TermSymbol]): Boolean =
    concrete.exists(world.overriding(c, _) == ClosedProgram.Overriding.Unknown)

  /** What a value of a capability record holds as the site observes it (v1.md §2), read as the
    * template's receiver reading reads it (`own`): its constructor's fields and the members a
    * subclass supplies, own or inherited, an overridden one included unless a behavior of it may
    * call the site (`Reentry`). Synthetic members, setters and members restating one every value
    * has (`universal`) observe nothing of the value and are set aside. Its abstract type members,
    * declared or inherited, are the witnesses of the package each value carries (`∃X. members over
    * X`, docs/research/type-members.md): each an atom on the record's instance, its bound a proof
    * beside the members, which the solver opens per value. Not read yet: a parent this reading does
    * not take (`inherits`, `inherited`), an abstract type member of another kind than a type, one
    * `atoms` would not read or one a receiver around the site holds too, a member the site may not
    * call, and overriders the classes read do not settle.
    */
  def record(template: ClassDef, site: TermSymbol, env: Shapes.Env): Either[Unread, Shape] = {
    val c = template.symbol
    val where = Receivers.Record
    val hidden = observed(template, site).find(!_.isPublic)
    for {
      inheriting <- inherits(template)
        .flatMap(_ => inherited(c))
        .left
        .map(reason =>
          Uncovered(
            s"$where whose parents are not read: ${reason.replace("an enclosing class", "a class")}"
          )
        )
      witnesses <- typeMembers(template, inheriting, env.fixed.contains)
        .flatMap(read => Traversals.sequence(read.map((member, shape) => shape.map(member -> _))))
      // An atom witness is bound by the record's own package (`∃X`, below), which the solver opens
      // per value apart from the receiver's: only a constructor witness, which no package binds,
      // would be the receiver's own.
      // Estimate: the receiver's constructor, which every value shares (below).
      _ <- Receivers.shared(witnesses, "an abstract type member a receiver holds")(
        env.binders.contains
      )
      // A witness's bound is a proof about each value's own type member, held beside its members
      // (`proofs`), as the template sees it.
      ids <- Traversals.sequence(witnesses.map {
        case (_, Shape.Atom(id)) => Right(Some(id))
        // A rigid constructor witness is no atom the solver renames per value: read only where
        // the record holds no value, which nothing tells apart (below).
        case (_, Shape.Constructor(_)) => Right(None)
        case (member, _)               =>
          Left(Uncovered(s"$where with an abstract type member of another kind: ${member.name}"))
      })
      // Estimate: the hidden member read as the site could observe it (docs/plans/estimates.md).
      _ <- hidden
        .filter(m =>
          Estimates.refuses(s"a member hidden at the use site read as observable: ${m.name}")
        )
        .map(member => Uncovered(s"$where with a member hidden at the use site: ${member.name}"))
        .toLeft(())
      _ <- Either.cond(
        !unsettled(template),
        (),
        Uncovered(s"$where whose overriders are not read: ${c.displayFullName}")
      )
      inside = env.copy(binders = env.binders ++ witnesses, omitted = Set.empty)
      proofs <- Traversals.sequence(
        for {
          case (member, atom: Shape.Atom) <- witnesses if Shapes.bounded(member)
        } yield bounds.witness(atom, member.boundsAsSeenFrom(c.thisType), inside)
      )
      held <- own(
        template,
        site,
        inside,
        where,
        member => Receivers.observes(member) && !env.omitted(member)
      )
      // Estimate: the constructor taken as one rigid constructor every value shares, where each
      // value may pick its own (docs/plans/estimates.md).
      _ <- Receivers.shared(witnesses, "an abstract type member of another kind")(_ =>
        held.nonEmpty
      )
    } yield {
      val product = Shape.Product(held.map(_.shape) ++ proofs.flatten)
      if (ids.isEmpty || ids.contains(None)) product else Shape.Existential(ids.flatten, product)
    }
  }

  /** What a value of a dependency's record without TASTy holds as the site observes it
    * (`DependencyClasses.Declared.Record`), read as `record` reads what a template inherits: each
    * abstract member, and each concrete one a class of the program overrides, is a capability read
    * from its signature; a concrete one nothing overrides is code that is not supplied, which
    * computes from the others. Code that is not supplied (the record's, or other code in the
    * member's scope) may read such a member the site may not call: then the sources do not say what
    * a value is, and the row is refused: the model's own `?`. A template with TASTy (`record`)
    * holds the code that may read its hidden member, so there the member is not read yet, with an
    * estimate. Not read yet: a parent reached through two parents or holding state, and overriders
    * the classes read do not settle.
    */
  def dependency(
      c: ClassSymbol,
      record: DependencyClasses.Declared.Record,
      site: TermSymbol,
      env: Shapes.Env
  ): Either[Unread, List[Shape]] = {
    val DependencyClasses.Declared.Record(abstracts, concrete) = record
    val name = c.displayFullName
    val open = (abstracts ++ concrete.filter(overridden(c, _, site))).filter(Receivers.observes)
    def unread(left: Boolean, why: Unread) = Either.cond(!left, (), why)
    for {
      _ <- unread(
        !open.forall(World.callable(_, site)),
        Unread.Refused(s"${Receivers.Record} with members hidden at the use site: $name")
      )
      // A parent class given arguments, or keeping Java state, holds what each instance chooses.
      _ <- unread(
        World.reachesTwice(c) || World.ancestors(c).exists { k =>
          !k.isTrait && (k.sourceLanguage == SourceLanguage.Java || k.declarations.exists {
            case t: TermSymbol =>
              World.isConstructor(t) && t.paramSymss.exists(_.left.exists(_.nonEmpty))
            case _ => false
          })
        },
        Uncovered(s"${Receivers.Record} whose parents are not read: $name")
      )
      _ <- unread(
        unsettled(c, concrete),
        Uncovered(s"${Receivers.Record} whose overriders are not read: $name")
      )
      held <- Traversals.sequence(
        open.map(inheritedCapability(c, _, Receivers.Asked(site, value = true), env))
      )
    } yield held.flatten.map(_.shape)
  }

  /** What the receivers' type parameters stand for (`Shapes.binder`), each read or not, and the
    * copies their constructors hold; and what their abstract type members, declared or inherited,
    * stand for (`Receivers.typeMember`), on the instance alone (`this.T`; `Shapes` reads no other
    * path to one).
    */
  def atoms(receivers: List[ClassDef]): Either[Unread, List[(Symbol, Either[Unread, Shape])]] =
    Traversals
      .sequence(receivers.map { tree =>
        val c = tree.symbol
        for {
          named = c.typeParams.map(Shapes.binder(c, _, Shapes.typeParameters(tree.rhs.constr)))
          held <-
            if (Receivers.split(c)) Right(Nil)
            else heldTypes(tree)
          own = c.typeParams.zip(named)
          // The type parameters of its self type, which stand for the class's own.
          self = SelfTypes.instance(tree).toList.flatMap(_.bound).flatMap { (parameter, standing) =>
            own.toMap[Symbol, Either[Unread, Shape]].get(standing).map(parameter -> _)
          }
        } yield own ++ Shapes.typeParameters(tree.rhs.constr).zip(named) ++ self ++
          held
      })
      .flatMap { pairs =>
        // Two instances around the member each hold their own type of one declaration, an atom
        // of each (`Shapes.Env.held`); the proofs of a bound are read for one alone (`Bounds`).
        val members = pairs.flatten.map(_._1).collect { case m: TypeMemberSymbol => m }
        val bounded = members.diff(members.distinct).find(Shapes.bounded)
        bounded
          .map(t =>
            Uncovered(s"a bounded abstract type member two enclosing instances hold: ${t.name}")
          )
          .toLeft(pairs.flatten)
      }

  // What the abstract type members of a receiver stand for on its instance. One not read (of
  // another kind, say; each of them where the program's classes pick them, `pinned`) refuses only
  // what names it.
  private def heldTypes(
      tree: ClassDef
  ): Either[Unread, List[(TypeMemberSymbol, Either[Unread, Shape])]] = {
    val inheriting = inherited(tree.symbol).getOrElse(Nil)
    pinned(tree.symbol) match {
      case Some(why) =>
        Right(abstractTypes(tree, inheriting).map(_ -> Left(Uncovered(why))))
      case None =>
        typeMembers(tree, inheriting, _ => false)
    }
  }

  private def abstractTypes(
      tree: ClassDef,
      inheriting: List[TermOrTypeSymbol]
  ): List[TypeMemberSymbol] =
    (tree.rhs.body.collect { case member: TypeMember => member.symbol } ++ inheriting).collect {
      case member: TypeMemberSymbol
          if member.isAbstractMember && !Shapes.bounds(member).exists(PathTypes.exported) =>
        member
    }

  // What the abstract type members of a template, declared or among those it inherits, stand for
  // on its instance (`Receivers.typeMember`), unless the program's classes pick them (`pinned`) or
  // another declaration bounds or hides one (`alike`); one a refinement has `set` stands for the
  // type it is set to.
  private def typeMembers(
      tree: ClassDef,
      inheriting: List[TermOrTypeSymbol],
      set: TypeMemberSymbol => Boolean
  ): Either[Unread, List[(TypeMemberSymbol, Either[Unread, Shape])]] = {
    val c = tree.symbol
    val members = abstractTypes(tree, inheriting)
    val open = members.filterNot(set)
    members.headOption
      .flatMap(_ => pinned(c))
      .orElse(open.view.flatMap(alike(c, _)).headOption)
      .map(Uncovered(_))
      .toLeft(open.map(member => member -> Receivers.typeMember(c, member)))
  }

  // Why the types an abstract type member of `c` stands for are only those the program's classes
  // pick (closed world): it counts one as any type only where a class written
  // anywhere may extend `c`, which is not so where `c` is never extended (final, `final abstract`,
  // a value class), where a restricted constructor of it or of a class it extends is callable only
  // in its scope, where `c` or a class around it is private to a template, or where it is written
  // in a body, which code elsewhere cannot name.
  private def pinned(c: ClassSymbol): Option[String] = {
    def confined(s: TermOrTypeSymbol, toPackage: Boolean) = s.visibility match {
      case Visibility.Private | Visibility.PrivateThis => true
      case Visibility.ScopedPrivate(scope)             => toPackage || !scope.isPackage
      case _                                           => false
    }
    (if (Shapes.isFinal(c) || c.isSubClass(defn.AnyValClass)) Some(s"${c.name} is never extended")
     else
       (c :: World.ancestors(c))
         .find(_.tree.exists(k => confined(k.rhs.constr.symbol, toPackage = true)))
         .map(k => s"the constructor of ${k.name} is not public")
         .orElse(World.owners(c).collectFirst {
           case k: ClassSymbol if confined(k, toPackage = false) => s"${k.name} is private"
           case _: TermSymbol                                    => s"${c.name} is local"
         })).map(why =>
      s"an abstract type member of a class no class written elsewhere extends: $why"
    )
  }

  // Another declaration of an abstract type member's name along `c`'s parents: a private one,
  // which tasty-query takes for the member when it matches members, or one that bounds it, which
  // the member's own declaration does not show.
  private def alike(c: ClassSymbol, member: TypeMemberSymbol): Option[String] =
    World.ancestors(c).flatMap(_.declarations).collectFirst {
      case other: TypeMemberSymbol
          if other != member && other.name == member.name &&
            (other.isPrivate || !Shapes.free(other)) =>
        s"an abstract type member another declaration of its name bounds or hides: ${member.name}"
    }

  /** What the receivers supply to `measured`: their constructors' parameters and their abstract
    * members, `measured` aside (a member is no capability of its own).
    */
  def bindings(
      receivers: List[ClassDef],
      measured: TermSymbol,
      env: Shapes.Env,
      evidenceFound: Set[Symbol]
  ): Either[Unread, List[Binding]] =
    Traversals
      .sequence(
        templates(receivers).map(r => supplied(r, measured, env, evidenceFound(r.symbol)))
      )
      .map(_.flatten)

  private def templates(receivers: List[ClassDef]): List[ClassDef] =
    receivers.flatMap(tree => SelfTypes.instance(tree).fold(List(tree))(_.templates))

  /** The names the receivers give a member's captures, as the report lists them: each constructor
    * parameter and each member a subclass supplies, the measured one aside. (A value that is an
    * alias of one of those is not listed, nor is a later overload named `name#2`.)
    */
  def names(receivers: List[ClassDef], measured: TermSymbol): List[String] =
    templates(receivers).flatMap { tree =>
      if (Receivers.split(tree.symbol)) List(Receivers.whole(tree.symbol))
      else
        // An anonymous contextual parameter is named by its class and position.
        Shapes.parameters(tree.rhs.constr).zipWithIndex.map { (p, index) =>
          if (Readings.anonymous(p)) s"<using#$index@${tree.symbol.displayFullName}>"
          else p.name.toString
        } ++ supplies(tree, measured, value = false)
          .collect {
            case member
                if !member.name.toString.endsWith("_=") &&
                  // A deferred inline member is supplied to inline code alone.
                  (measured.isInline || !member.symbol.isInline) =>
              member.name.toString
          } ++ inheritedOpen(tree.symbol, measured, value = false)
          .filter(!_.name.toString.endsWith("_="))
          .map(_.name.toString)
    }

  // The members a template that is not fixed inherits and a subclass may supply: capabilities, as
  // its own are, the measured one aside.
  private def inheritedOpen(
      c: ClassSymbol,
      measured: TermSymbol,
      value: Boolean
  ): List[TermSymbol] =
    inherited(c).getOrElse(Nil).collect {
      case member: TermSymbol
          if varies(c, member, measured) && member != measured &&
            !Definite(c, member, measured, value) =>
        member
    }

  // An inherited member a subclass supplies: abstract, overridden, or a free parent field.
  private def varies(c: ClassSymbol, member: TermSymbol, measured: TermSymbol): Boolean =
    Receivers.abstractLike(member) || overridden(c, member, measured) || free(c, member)

  // Whether an overridden member may be a behavior of the measured one's own (`Reentry`); a search
  // that meets what the classes read do not resolve may. `including` keeps every member the search
  // would leave as a capability (`Readings.bounded`'s upper bound); a definite one is still dropped.
  // On a receiver, a member of a one-valued result (`read` none) supplies nothing, whatever it
  // calls; a capability record's is searched like any other (group g1).
  private def reenters(
      c: ClassSymbol,
      member: TermSymbol,
      asked: Receivers.Asked,
      read: => Either[Unread, Option[?]]
  ): Boolean = {
    val Receivers.Asked(measured, value) = asked
    !including && overridden(c, member, measured) && (value || read != Right(None)) &&
    Try(reentry.may(c, member, measured, instance = !value)).getOrElse(true) &&
    // Estimate: a capability record's member kept as a free capability, an upper bound (register
    // D31, docs/plans/estimates.md); a receiver's takes `Readings.bounded`'s, whose 0 is exact.
    !(value && !Estimates.refuses(
      s"an upper bound, with the members that may call it as free capabilities: ${member.name}"
    ))
  }

  /** Whether a capability record of `c` read from `site` holds a member that varies (`record`). */
  def holds(c: ClassSymbol, member: TermSymbol, site: TermSymbol): Boolean =
    c.tree.exists(observed(_, site).contains(member))

  // The members a capability record holds: those a subclass supplies, own or inherited, that the
  // site may observe.
  private def observed(template: ClassDef, site: TermSymbol): List[TermSymbol] =
    (supplies(template, site, value = true).map(_.symbol) ++
      inheritedOpen(template.symbol, site, value = true)).filter(Receivers.observes)

  // The members of a template's own body a subclass supplies, the measured one aside.
  private def supplies(tree: ClassDef, measured: TermSymbol, value: Boolean): List[ValOrDefDef] = {
    val c = tree.symbol
    tree.rhs.body.collect {
      case member: ValOrDefDef
          if (Receivers.open(member) || overridden(c, member.symbol, measured)) &&
            member.symbol != measured && !Definite(c, member.symbol, measured, value) =>
        member
    }
  }

  // A concrete member a class of the program overrides varies across instances as an abstract
  // one does: it is a capability of the template, its own body one of its behaviors.
  private def overridden(c: ClassSymbol, member: TermSymbol, measured: TermSymbol): Boolean =
    // A constructor field something overrides refuses the template (`inherits`).
    !Receivers.abstractLike(member) && !member.isParamAccessor &&
      world.overriding(c, member) == ClosedProgram.Overriding.Supplied && !dormant(
        c,
        member,
        measured
      )

  // Whether every override of a member is in a class no instance of which is ever built: none of
  // them runs (D26). The measured member's own initializer is the choice being counted. None is
  // where no class extending `c` is ever built, however its initializers are read, nor where `c`
  // itself is never built: no call on it returns, and its capabilities stay as they are read.
  private def dormant(c: ClassSymbol, member: TermSymbol, measured: TermSymbol): Boolean =
    world.unbuiltBelow(c) && !world.unbuilt(c, Some(measured)) && world
      .overriders(c, member)
      .forall(_.exists(o => o.owner.isClass && world.idle(o.owner.asClass, measured)))

  // A receiver whose `evidenceFound` has anonymous contextual parameters search finds
  // (`Readings`): values like its other parameters.
  private def supplied(
      tree: ClassDef,
      measured: TermSymbol,
      env: Shapes.Env,
      evidenceFound: Boolean
  ): Either[Unread, List[Binding]] = {
    def members =
      own(
        tree,
        measured,
        env,
        "an enclosing class",
        _ => true,
        receiving = true,
        evidenceFound
      )
    // Estimate: the members every case supplies, not which case it is. A member that may call the
    // measured one is the row's to settle (`Readings.bounded`).
    def whole = Estimates.mode.flatMap { _ =>
      Estimates.recording(members) match {
        case (Right(held), logged) =>
          Estimates.replay(logged)
          Estimates.fallback(s"${Receivers.Whole}: ${tree.name}")(Right(held))
        case (Left(unread @ Unread.Uncovered(why)), _) if why.startsWith(Receivers.Reenters) =>
          Some(Left(unread))
        case _ => None
      }
    }
    // The receiver is one value of its family's sum: which case, and what that case holds.
    def sum = {
      val label = Receivers.whole(tree.symbol)
      shapes.receiver(tree.symbol, env).map(shape => List(Binding(label, shape, Some(label))))
    }
    if (!Receivers.split(tree.symbol)) members
    // Instances that are all anonymous are no case to tell apart.
    else if (Sums.unnamed(world, tree.symbol)) whole.getOrElse(unsplit(sum, None))
    else unsplit(sum, whole)
  }

  // A sum this reading does not take is its members where they are read (`whole`), and else leaves
  // the row uncovered, not refused: a row whose goal stands without the split (an infinite one) is
  // still counted.
  private def unsplit(
      sum: Either[Unread, List[Binding]],
      whole: => Option[Either[Unread, List[Binding]]]
  ) =
    sum.left.flatMap {
      case Unread.Refused(reason) =>
        whole.getOrElse(Left(Unread.Uncovered(s"${Receivers.Unsplit}: $reason")))
      case uncovered => Left(uncovered)
    }

  // What a receiver that is no sum supplies: its constructor's parameters and its members a
  // subclass supplies, `measured` aside, the ones `kept` keeps; `where` names the template in a
  // reason.
  private def own(
      template: ClassDef,
      measured: TermSymbol,
      env: Shapes.Env,
      where: String,
      kept: TermSymbol => Boolean,
      receiving: Boolean = false,
      evidenceFound: Boolean = false
  ) = {
    val value = !receiving
    val self = template.symbol.displayFullName
    // Overloads (extension methods on several receivers) are capabilities of their own: each is
    // named with its signature.
    def held(of: ValOrDefDef, shape: Shape) =
      Binding(s"$self.${of.symbol.signedName}", shape, Some(of.name.toString))
    val asked = Receivers.Asked(measured, value)
    val parameters = Shapes.parameters(template.rhs.constr)
    val capabilities = supplies(template, measured, value).filter(member => kept(member.symbol))
    for {
      _ <- if (evidenceFound) Right(()) else Readings.plainInputs(parameters)
      // A parameter nothing at the measured site reads is one value, or none (`DeclaredClasses.unread`);
      // the receiver's own are read on `this` by the body measured in it.
      quiet = if (receiving) Map.empty else shapes.classes.unread(template, measured, env)
      fields <- Traversals.sequence(parameters.map { p =>
        quiet
          .get(p.name.toString)
          .flatten
          .fold(parameterShape(template, p, env, receiving))(
            Shapes.unseen
          )
      })
      members <- Traversals.sequence(capabilities.map { member =>
        lazy val shape = shapes.member(member, where, env)
        // An extension method is a method of the template's instance, over all its clauses.
        if (reenters(template.symbol, member.symbol, asked, shape))
          Left(Uncovered(s"${Receivers.Reenters} among the members of $where: ${member.name}"))
        else shape.map(_.map(held(member, _)))
      })
      more <- Traversals.sequence(
        inheritedOpen(template.symbol, measured, value)
          .filter(kept)
          .map(inheritedCapability(template.symbol, _, asked, env))
      )
    } yield parameters.lazyZip(fields).map(held) ++ members.flatten ++ more.flatten
  }

  // A receiver's constructor parameter was built before it, and is never the receiver: one
  // whose field no class of the program overrides (with the receiver, say), and not inline
  // (by-name is read past its arrow, as nothing preceding).
  private def parameterShape(
      template: ClassDef,
      parameter: ValDef,
      env: Shapes.Env,
      receiving: Boolean
  ): Either[Unread, Shape] = {
    val fixed = template.rhs.body.exists {
      case field: ValDef =>
        field.name == parameter.name && field.symbol.isParamAccessor &&
        world.overriding(template.symbol, field.symbol) == ClosedProgram.Overriding.No
      case _ => false
    }
    val before = receiving && fixed && !parameter.symbol.isInline
    shapes.of(parameter.tpt.toType, env.copy(preceding = before))
  }

  // An inherited member a subclass supplies (abstract, overridden, or a free parent field) as a
  // capability, read from its signature as the template sees it: a value of its type, or one
  // function from all its parameters to its result.
  private def inheritedCapability(
      c: ClassSymbol,
      member: TermSymbol,
      asked: Receivers.Asked,
      env: Shapes.Env
  ): Either[Unread, Option[Binding]] = {
    // Overloads an ancestor declares are capabilities of their own: each is named with its
    // signature.
    val identity = s"${c.displayFullName}.${member.signedName}"
    lazy val binding = capability(c, member, env, identity)
    val where = if (asked.value) Receivers.Record else "an enclosing class"
    unreadCapability(c, member, asked, binding).left
      .map(what => Uncovered(s"$what among the members of $where: ${member.name}"))
      .flatMap(_ => binding)
  }

  // Why an inherited capability is not read, if it is not.
  private def unreadCapability(
      c: ClassSymbol,
      member: TermSymbol,
      asked: Receivers.Asked,
      binding: => Either[Unread, Option[Binding]]
  ): Either[String, Unit] =
    if (reenters(c, member, asked, binding)) Left(Receivers.Reenters)
    else if (Readings.contextual(member) && member.name.toString.startsWith("given_"))
      Left("an anonymous given")
    else if (member.isInline) Left("a deferred inline member")
    else Readings.later(member)

  private def capability(
      c: ClassSymbol,
      member: TermSymbol,
      env: Shapes.Env,
      identity: String
  ): Either[Unread, Option[Binding]] = {
    val name = member.name.toString
    // Its own type parameters, read at their symbols as a declared member's are (`Shapes.member`),
    // with the bounds it declares: a bound the subclass makes trivial still refuses.
    val own = member.paramSymss.flatMap(_.toOption.toList.flatten)
    val seen = member.typeAsSeenFrom(c.thisType)
    if (!member.isMethod)
      seen match {
        case tpe: Type =>
          shapes.of(tpe, env).map(s => Some(Binding(identity, s, Some(name))))
        case _ => Left(Uncovered(s"a value of a method type: $name"))
      }
    else
      Receivers.clauses(seen, Nil, own, name).flatMap { (parameters, result) =>
        Capabilities
          .method(member, own, env)(
            shapes.of(result, _),
            inside => Traversals.sequence(parameters.map(shapes.of(_, inside)))
          )
          .map(_.map(Binding(identity, _, Some(name))))
      }
  }

}

private[compiled] object Receivers {

  /** A record's type constructor member read as one rigid constructor its values and the receiver
    * share, a guess (docs/plans/estimates.md).
    */
  val Shared = "a type constructor member read as one rigid constructor"

  // A constructor witness `at` picks, read as `Shared` where a row estimates; refused otherwise.
  def shared(witnesses: List[(TypeMemberSymbol, Shape)], why: String)(
      at: TypeMemberSymbol => Boolean
  ): Either[Unread, Unit] =
    witnesses
      .collectFirst { case (member, _: Shape.Constructor) if at(member) => member }
      .filter(m => Estimates.refuses(s"$Shared: ${m.name}"))
      .map(member => Unread.Uncovered(s"${Receivers.Record} with $why: ${member.name}"))
      .toLeft(())

  /** The member `c` has where `member` is declared: the first one along its linearization that
    * matches it, unless that one is abstract and a concrete one matches in a parent it does not
    * extend (mixed in beside it), which implements it. An abstract declaration in a class that
    * extends the concrete one's makes the member abstract again.
    */
  def resolved(member: TermOrTypeSymbol, c: ClassSymbol)(using Context): TermOrTypeSymbol = {
    val matching = c.linearization.flatMap(member.matchingSymbol(_, c))
    matching.headOption.fold(member) { first =>
      if (!abstractLike(first)) first
      else
        matching
          .find { other =>
            !abstractLike(other) && !first.owner.asClass.isSubClass(other.owner.asClass)
          }
          .getOrElse(first)
    }
  }

  /** A member each class extending the template gives: an abstract one, or a deferred given. */
  def abstractLike(member: TermOrTypeSymbol)(using Context): Boolean = member match {
    case term: TermSymbol => term.isAbstractMember || deferred(term)
    case other            => other.isAbstractMember
  }

  /** What an abstract type member of a receiver stands for on its instance, as a type parameter
    * would (`Shapes.binder`): one atom, bounded or not (`Bounds` reads a bound's proofs), or a
    * rigid constructor for an invariant, unbounded `F[_]`.
    */
  def typeMember(owner: ClassSymbol, member: TypeMemberSymbol)(using
      Context
  ): Either[Unread, Shape] = {
    val id = s"${owner.displayFullName}#${member.name}"
    member.typeDef match {
      // Bounds that meet name one type (an exported alias): not an atom.
      case TypeMemberDefinition.AbstractType(bounds)
          if Shapes.proper(bounds) && !PathTypes.exported(bounds) =>
        Right(Shape.Atom(id))
      // A parameter declared `+X` or `-X` relates the member's applications by subtyping.
      case TypeMemberDefinition.AbstractType(bounds)
          if Shapes.free(member) && !Shapes.unbounded(bounds) =>
        Right(Shape.Constructor(id))
      case _ =>
        Left(
          Unread.Uncovered(
            s"an abstract type member that is an alias, variant, or of another kind: ${member.name}"
          )
        )
    }
  }

  /** A receiver read as one value of its sum: a sealed family or an enum. */
  def split(c: ClassSymbol): Boolean = Shapes.isFamily(c) || c.isEnum

  /** The name a sum receiver is bound and listed under in the report. */
  def whole(c: ClassSymbol): String = s"<receiver ${c.displayFullName.replace("$.", ".")}>"

  private val Record = "a capability record"

  // What a reading asks of a template: the member it measures, and whether it reads a value of a
  // capability record (else a receiver).
  final private case class Asked(measured: TermSymbol, value: Boolean)

  // A capability method's parameter types, all clauses in order, and its result.
  private def clauses(
      tpe: TypeOrMethodic,
      read: List[Type],
      own: List[TypeParamSymbol],
      name: String
  )(using Context): Either[Unread, (List[Type], Type)] =
    tpe match {
      case poly: PolyType if poly.paramNames.sizeIs == own.size =>
        clauses(poly.instantiate(own.map(_.localRef)), read, own, name)
      case _: PolyType =>
        Left(Unread.Uncovered(s"a capability with several clauses of type parameters: $name"))
      // A contextual parameter, named or not, is an input the caller supplies (it may pass one
      // explicitly with `using`): anonymity hides it from the declaring body alone.
      case method: MethodType => clauses(method.resultType, read ++ method.paramTypes, own, name)
      // A result that names a parameter has no shape: `shapes.of` leaves it uncovered.
      case result: Type => Right((read, result))
    }

  /** Whether a member observes a value of a capability record: synthetic members, setters and
    * members restating one every value has (`World.restates`) do not.
    */
  private def observes(member: TermSymbol)(using Context): Boolean =
    !member.isSynthetic && !member.name.toString.endsWith("_=") && !World.restates(member)

  /** A member the compiler adds to a trait for a `super` call (`superT$$m`): abstract, and
    * implemented by every class mixing the trait in as the call of the parent's member, which is
    * concrete code.
    */
  def accessor(member: TermSymbol): Boolean = member.name.toString.contains("$$")

  /** Why a sum receiver is not read. */
  val Unsplit = "an enclosing sum not read"

  /** Why a row that reads a sum receiver as its template's members is an estimate. */
  val Whole = "a guess, the receiver's members read, not which case of its sealed family it is"

  /** Why an overridden member a behavior of which may call the measured one is not read. */
  val Reenters = "an overridden member that may call it"

  /** A member a subclass supplies: an abstract one, or a given written `= deferred`
    * (`scala.compiletime.deferred`, as the compiler resolved the name), which each class extending
    * the trait gives.
    */
  def open(member: ValOrDefDef)(using Context): Boolean =
    !accessor(member.symbol) && (member.symbol.isAbstractMember || deferred(member.symbol))

  /** A given written `= deferred`, which each class extending the trait gives. */
  def deferred(member: TermSymbol)(using Context): Boolean =
    member.isGivenOrUsing && member.tree.exists {
      case definition: ValOrDefDef =>
        val body = definition match {
          case method: DefDef => method.rhs
          case value: ValDef  => value.rhs
        }
        body.exists {
          case reference: TermReferenceTree =>
            val named = reference.symbol
            named.name.toString == "deferred" && World.under(named, "scala.compiletime")
          case _ => false
        }
      case _ => false
    }

}
