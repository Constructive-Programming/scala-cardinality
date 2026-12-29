package cardinality.compiled

import scala.collection.mutable
import scala.reflect.NameTransformer
import scala.util.Try
import scala.util.control.NonFatal

import cardinality.tasty.CompiledClasses
import cats.syntax.foldable.toFoldableOps
import tastyquery.Contexts.*
import tastyquery.Exceptions.MemberNotFoundException
import tastyquery.Modifiers.OpenLevel
import tastyquery.SourceLanguage
import tastyquery.Symbols.*

/** The closed world over symbols (AGENTS.md, "The modelling assumption: a closed world"): the
  * module's classes and its dependencies' are the whole program, so a class or a member is open
  * only where one of them extends or overrides it. Every answer is about exact symbols.
  *
  * The program is read in two parts, each only when a question needs it:
  *
  *   - the module's classes (`own`), with every class their trees declare: nested, local and
  *     anonymous ones;
  *   - the classes of the dependency classpath (`dependencies`, the Scala library among them), with
  *     the classes their trees declare.
  *
  * A dependency is compiled before the module, so no class of it extends a class of the module: a
  * question about a class of the module reads the module alone.
  *
  * What is not listed is not known to be absent, and an answer says so (`complete` is false,
  * `Overriding.Unknown`, `finalClass` is false, `mixes` is true):
  *
  *   - a class that does not load (`unloaded` for the module, the second half of `dependencies` for
  *     the classpath) may extend anything its part of the program may;
  *   - a parent that is not read may extend any class outside the module, and may override any
  *     member of the class that mixes it in;
  *   - the JDK is not listed, so a class of it is closed only where it is written `final`;
  *   - a class without TASTy (Java, Scala 2) has local and anonymous classes no symbol stands for
  *     (`Lone$1`). `ownFiles` and `classpathFiles` list them from their class files
  *     (`CompiledClasses.unnamed`), for the module's output and its classpath: the classes each
  *     extends, by binary name, and the methods it declares. One of them under a class is a
  *     subclass of it that overrides the members it declares, by name. Where a parent of one does
  *     not resolve, it may extend anything.
  */
final private[compiled] class ClosedProgram(
    own: List[ClassSymbol],
    unloaded: List[String],
    dependencies: => (List[ClassSymbol], List[String]),
    ownFiles: => List[CompiledClasses.ClassFile],
    classpathFiles: => List[CompiledClasses.ClassFile]
)(using Context) {
  import ClosedProgram.*

  // One part of the program: each class it declares under the classes it extends, and whether
  // every parent of every class was read.
  final private class Part(tops: List[ClassSymbol], files: => List[CompiledClasses.ClassFile]) {

    val (below: Map[ClassSymbol, List[ClassSymbol]], parentsRead: Boolean) = {
      val read = tops.flatMap(declared).distinct.map { c =>
        val (line, whole) = linearized(c)
        (line.drop(1).map(_ -> c), whole)
      }
      (read.flatMap(_._1).groupMap(_._1)(_._2), read.forall(_._2))
    }

    lazy val (unnamed: List[Unnamed], unnamedRead: Boolean) = indexed(files)

  }

  private val ownTops = own.toSet

  private def ofModule(symbol: Symbol): Boolean = World.inside(symbol, ownTops)

  private lazy val module = new Part(own, ownFiles)
  private lazy val listing = dependencies
  private lazy val listed: Set[Symbol] = listing._1.toSet
  private lazy val outside = new Part(listing._1.filterNot(ofModule), classpathFiles)

  // The classes no symbol stands for in a part of the program, and whether every parent of each
  // resolved. One that extends another has that one's parents and declares its methods too.
  private def indexed(files: List[CompiledClasses.ClassFile]): (List[Unnamed], Boolean) = {
    val byName = files.map(file => file.binary -> file).toMap
    def resolved(binary: String, seen: Set[String]): List[(Option[ClassSymbol], List[String])] =
      byName.get(binary) match {
        // A class file that does not read has no parents: every other class has a super class.
        case Some(file) if file.parents.isEmpty => List((None, Nil))
        case Some(file) if !seen(binary)        =>
          file.parents.flatMap(resolved(_, seen + binary)).map((k, m) => (k, m ++ file.methods))
        case Some(_) => List((None, Nil))
        // A parent no classpath entry holds is outside the program: it is no class of it, though
        // it may override what the class has (`Unnamed.whole`).
        case None if absent(binary) => Nil
        // A Scala 2 specialization (`F$mcZI$sp`), which no symbol stands for, extends `F` alone
        // and may override any member `F` has.
        case None =>
          binary match {
            case Specialized(general) =>
              val k = named(general)
              val members = k.toList.flatMap(linearized(_)._1).flatMap(_.declarations)
              List((k, members.map(member => NameTransformer.encode(member.name.toString))))
            case _ => List((named(binary), Nil))
          }
      }
    def outside(binary: String, seen: Set[String]): Boolean = byName.get(binary) match {
      case Some(file) => !seen(binary) && file.parents.exists(outside(_, seen + binary))
      case None       => absent(binary)
    }
    val read = files.map { file =>
      val parents = resolved(file.binary, Set.empty)
      val methods = file.methods ++ parents.flatMap(_._2)
      (
        Unnamed(
          file.binary,
          parents.flatMap(_._1).distinct,
          methods.toSet,
          !outside(file.binary, Set.empty)
        ),
        parents.forall(_._1.nonEmpty)
      )
    }
    (read.map(_._1), read.forall(_._2))
  }

  /** The classes of the program that extend `c`, at any depth, and whether they are all of them. */
  val subclasses = new Memo[ClassSymbol, Subclasses](c =>
    if (c.openLevel == OpenLevel.Final || c.isModuleClass) Subclasses.Empty
    else sealedBelow(c).getOrElse(listedBelow(c))
  )

  // The compiler lists a Scala 3 sealed class's children, wherever they are: where each is a
  // class or an object, they and what extends them are all. A child that is the class itself
  // stands for a local or anonymous one, and an enum's value case is an anonymous class: those
  // are found by listing.
  private def sealedBelow(c: ClassSymbol): Option[Subclasses] =
    if (c.openLevel != OpenLevel.Sealed || c.sourceLanguage != SourceLanguage.Scala3) None
    else {
      val children = c.sealedChildren.map {
        case child: ClassSymbol if child != c => Some(child)
        case child: TermSymbol                => child.moduleClass
        case _                                => None
      }
      Option.when(children.forall(_.nonEmpty)) {
        val under = children.flatten.map(subclasses)
        Subclasses(
          (children.flatten ++ under.flatMap(_.found)).distinct,
          under.forall(_.complete),
          under.flatMap(_.unnamed).distinct
        )
      }
    }

  private def listedBelow(c: ClassSymbol): Subclasses = {
    // A parent the module does not read is no class of the module, and leads to none.
    val parts = if (ofModule(c)) List(module) else List(module, outside)
    Subclasses(
      parts.flatMap(_.below.getOrElse(c, Nil)).distinct,
      unloaded.isEmpty && parts.forall(_.unnamedRead) && (ofModule(c) || everyRead(c)),
      parts.flatMap(_.unnamed).filter(_.parents.exists(linearized(_)._1.contains(c)))
    )
  }

  // Whether every class of the program that may extend `c`, a class outside the module, was
  // listed and read, those no symbol stands for aside.
  private def everyRead(c: ClassSymbol): Boolean =
    module.parentsRead && listing._2.isEmpty && outside.parentsRead &&
      World.owners(c).exists(listed)

  /** Whether no instance of `c` is of a subclass: it is written `final`, or it is an object, or it
    * is a concrete class (no trait, not `abstract`) that no class of the program extends, written
    * `open` or `sealed` or not (AGENTS.md, the closed world). A constructor's visibility does not
    * open it: only its scope may extend it, and that scope is supplied.
    */
  def finalClass(c: ClassSymbol): Boolean =
    c.openLevel == OpenLevel.Final || c.isModuleClass ||
      (!c.isAbstractClass && subclasses(c) == Subclasses.Empty)

  private val overridings = mutable.Map.empty[(ClassSymbol, TermOrTypeSymbol), Overriding]

  /** How a class extending `owner` may override its member `member` (one it declares or inherits).
    * The question is asked from each subclass's side: the classes its linearization has before
    * `owner` are what the member resolves through there, a subclass of `owner` or a parent mixed in
    * beside it. One of them declaring a matching member overrides it; a mixed-in parent's abstract
    * declaration does not, since the member stays `owner`'s there. A parent that is not read, mixed
    * in beside `owner`, may override it.
    */
  def overriding(owner: ClassSymbol, member: TermOrTypeSymbol): Overriding =
    overridings.getOrElseUpdate(
      (owner, member),
      if (closedMember(owner, member)) Overriding.No
      else {
        val below = subclasses(owner)
        val ownerLine = linearized(owner)._1.toSet
        val each = below.found.map(namedOverriding(owner, member, ownerLine, _))
        val nameless = below.unnamed.map(unnamedOverriding(member, ownerLine, _))
        val rest = if (below.complete) Overriding.No else Overriding.Unknown
        (rest :: each ::: nameless).maxBy(_.ordinal)
      }
    )

  // A member nothing overrides, or whose every override agrees with it (`Capabilities.derived`, or
  // the laws of the traversal or fold beside it).
  private def closedMember(owner: ClassSymbol, member: TermOrTypeSymbol): Boolean =
    member.isPrivate || member.isFinalMember || World.isConstructor(member) ||
      (member match {
        case term: TermSymbol => Capabilities.derived(term) || traversed(owner, term)
        case _                => false
      })

  /** Whether `owner` has a traversal or a fold whose laws decide the member: it reads what the
    * class traverses, and it or one it overrides is declared in the traversal's class, one of its
    * parents or one that extends it. Where a type of either is not on the classpath, that is not
    * known.
    */
  def traversed(owner: ClassSymbol, member: TermSymbol): Boolean =
    util
      .Try {
        val declaring = (member :: member.allOverriddenSymbols.toList).map(_.owner.asClass)
        Traversed.reads(member) && linearized(owner)._1
          .exists(c => traversing(c) && declaring.exists(d => c.isSubClass(d) || d.isSubClass(c)))
      }
      .getOrElse(false)

  private val traversing = new Memo[ClassSymbol, Boolean](Traversed.declares(_))

  // How `subclass`, a class of the program extending `owner`, may override `member`.
  private def namedOverriding(
      owner: ClassSymbol,
      member: TermOrTypeSymbol,
      ownerLine: Set[ClassSymbol],
      subclass: ClassSymbol
  ): Overriding = {
    val (line, whole) = linearized(subclass)
    // A line that is not whole is in no sure order: everything of it that `owner` does not
    // extend may come before `owner`.
    // What may override a member is before its declaring class and outside what `owner`
    // extends (`owner` resolves the member to itself there).
    val between =
      if (whole) line.takeWhile(_ != member.owner).filterNot(ownerLine)
      else line.filterNot(ownerLine)
    if (declaresOverrider(member, subclass, between)) Overriding.Supplied
    else if (whole || !unreadBeside(subclass, owner)) Overriding.No
    else Overriding.Unknown
  }

  // Whether one of the classes `between` declares, for `subclass`, a member overriding `member`.
  private def declaresOverrider(
      member: TermOrTypeSymbol,
      subclass: ClassSymbol,
      between: List[ClassSymbol]
  ): Boolean =
    Try(between.exists(k => member.matchingSymbol(k, subclass).exists(overrides(member, k, _))))
      // A signature that is not read: a declaration of the name between the two is taken
      // for an overrider: the name alone decides (the member stays open).
      .getOrElse(between.exists(_.declarations.exists(d => d.name == member.name && !d.isPrivate)))

  // Whether `found`, the member of `k` matching `member`, overrides it.
  private def overrides(
      member: TermOrTypeSymbol,
      k: ClassSymbol,
      found: TermOrTypeSymbol
  ): Boolean =
    found != member && !found.isPrivate &&
      (!found.isAbstractMember || k.isSubClass(member.owner.asClass))

  // A class no symbol stands for overrides what it declares, by name, and so does what it
  // mixes in beside `owner`; a parent of it outside the program may override anything.
  private def unnamedOverriding(
      member: TermOrTypeSymbol,
      ownerLine: Set[ClassSymbol],
      subclass: Unnamed
  ): Overriding = {
    val between = subclass.parents.flatMap(linearized(_)._1).filterNot(ownerLine)
    val name = member.name.toString
    // A class file spells a method by its encoded name (`$plus` for `+`).
    if (subclass.methods(NameTransformer.encode(name)) || declaresName(between, name))
      Overriding.Supplied
    else if (subclass.whole) Overriding.No
    else Overriding.Unknown
  }

  private def declaresName(classes: List[ClassSymbol], name: String): Boolean =
    classes.exists(_.declarations.exists(d => d.name.toString == name && !d.isPrivate))

  /** What may override `member` in the instances of `owner`'s subclasses: the declarations of its
    * name in every class a subclass's linearization holds outside `owner`'s (the subclass itself,
    * what it mixes in beside `owner`), and `None` for a subclass no symbol stands for, whose body
    * is not read.
    */
  def overriders(owner: ClassSymbol, member: TermOrTypeSymbol): List[Option[TermSymbol]] =
    overriderLists.getOrElseUpdate((owner, member), overridersOf(owner, member))

  private val overriderLists =
    mutable.Map.empty[(ClassSymbol, TermOrTypeSymbol), List[Option[TermSymbol]]]

  private def overridersOf(owner: ClassSymbol, member: TermOrTypeSymbol) = {
    val below = subclasses(owner)
    val ownerLine = linearized(owner)._1.toSet
    val name = member.name.toString
    below.found
      .flatMap(s => linearized(s)._1)
      .filterNot(ownerLine)
      .distinct
      .flatMap(_.declarations.collect {
        case d: TermSymbol if d.name.toString == name => Some(d)
      }) ++ below.unnamed.collect {
      case u
          if !u.whole || u.methods(NameTransformer.encode(name)) ||
            u.parents.flatMap(linearized(_)._1).filterNot(ownerLine).exists {
              _.declarations.exists(_.name.toString == name)
            } =>
        None
    }
  }

  /** Whether an instance may be of both classes: one extends the other, or a class of the program
    * extends both, or the classes that extend each of them are not all known (or not all read).
    */
  def mixes(left: ClassSymbol, right: ClassSymbol): Boolean = {
    val ((leftLine, leftWhole), (rightLine, rightWhole)) = (linearized(left), linearized(right))
    !leftWhole || !rightWhole || leftLine.contains(right) || rightLine.contains(left) ||
    sharedBelow(left, right)
  }

  // A class of the program that extends both is among the subclasses of either: those of one
  // that are all known settle it.
  private def sharedBelow(left: ClassSymbol, right: ClassSymbol): Boolean = {
    val (lefts, rights) = (subclasses(left), subclasses(right))
    if (lefts.complete) within(lefts, right)
    else if (rights.complete) within(rights, left)
    else true
  }

  private def within(below: Subclasses, other: ClassSymbol): Boolean =
    below.found.exists(reaches(_, other)) ||
      below.unnamed.exists(u => !u.whole || u.parents.exists(reaches(_, other)))

  private def reaches(c: ClassSymbol, other: ClassSymbol): Boolean = {
    val (line, whole) = linearized(c)
    !whole || line.contains(other)
  }

}

private[compiled] object ClosedProgram {

  /** The classes of the program that extend a class: the ones a symbol stands for, whether they and
    * the `unnamed` ones are all of them, and the ones no symbol stands for.
    */
  final case class Subclasses(
      found: List[ClassSymbol],
      complete: Boolean,
      unnamed: List[Unnamed] = Nil
  )

  object Subclasses {

    /** No subclass, for sure. */
    val Empty: Subclasses = Subclasses(Nil, complete = true)

  }

  /** A local or anonymous class of a class without TASTy: its binary name, the classes it extends
    * that resolve, the names of the methods an instance of it declares, and whether every class it
    * extends is on the classpath. One outside the program extends none of its classes (the closed
    * world), but what it declares is not read: it may override anything the class has.
    */
  final case class Unnamed(
      name: String,
      parents: List[ClassSymbol],
      methods: Set[String],
      whole: Boolean = true
  )

  private val Specialized = "(.+)\\$mc[A-Za-z]+\\$sp".r

  // A binary name (`a/b/Outer$Inner`) as its top-level class's full name and its member classes.
  private def parts(binary: String): Option[(String, List[String])] = {
    val at = binary.lastIndexOf('/')
    val pkg = binary.take(at.max(0)).replace('/', '.')
    binary.substring(at + 1).split('$').toList.filter(_.nonEmpty) match {
      case Nil         => None
      case top :: rest => Some((if (pkg.isEmpty) top else s"$pkg.$top", rest))
    }
  }

  // Whether no classpath entry holds a binary name's top-level class or object. A lookup that
  // fails otherwise says nothing. A `$` may be part of a top-level name (`Op$Impl`, a symbolic
  // `$plus$plus`), so the whole name, encoded and decoded, must be missing too.
  private def absent(binary: String)(using Context): Boolean =
    parts(binary).exists { (top, _) =>
      def missing(name: String) =
        def gone(find: => Symbol) =
          try { find; false }
          catch {
            case _: MemberNotFoundException => true
            case NonFatal(_)                => false
          }
        gone(ctx.findStaticClass(name)) && gone(ctx.findStaticModuleClass(name))
      val whole = binary.replace('/', '.')
      List(top, whole, NameTransformer.decode(whole)).distinct.forall(missing)
    }

  // The class a binary name stands for: a top-level class or object, then its member classes, an
  // object's among them; else a top-level class whose name holds the `$` (`Op$Impl`, `$plus$plus`).
  private def named(binary: String)(using Context): Option[ClassSymbol] =
    nested(binary).orElse {
      val whole = binary.replace('/', '.')
      List(whole, NameTransformer.decode(whole)).distinct.iterator
        .flatMap(name => Try(ctx.findStaticClass(name)).toOption)
        .nextOption()
    }

  private def nested(binary: String)(using Context): Option[ClassSymbol] =
    Try {
      parts(binary).flatMap { (top, rest) =>
        // A member of an object without a companion class is under the object's class.
        val start = Try(ctx.findStaticClass(top)).orElse(Try(ctx.findStaticModuleClass(top)))
        start.toOption.flatMap(rest.foldLeftM(_) { (k, name) =>
          (k :: k.companionClass.toList)
            .flatMap(_.declarations)
            .collectFirst { case member: ClassSymbol if member.name.toString == name => member }
        })
      }
    }.toOption.flatten

  /** How a member may be overridden: not at all, or only by a class that is not read, or by a class
    * of the program.
    */
  enum Overriding {
    case No, Unknown, Supplied
  }

  // A class's linearization and whether it is whole: where a parent is not read, the class, the
  // parents that are and what they extend.
  private def linearized(c: ClassSymbol)(using Context): (List[ClassSymbol], Boolean) =
    Try((c.linearization, true)).getOrElse {
      val above = Try(c.parents).getOrElse(Nil).flatMap { parent =>
        Try(World.classNamed(parent).toList.flatMap(linearized(_)._1)).getOrElse(Nil)
      }
      ((c :: above).distinct, false)
    }

  // Whether a parent that is not read is among what `c` extends beside `owner`: not above it.
  private def unreadBeside(c: ClassSymbol, owner: ClassSymbol)(using Context): Boolean =
    c != owner && Try(c.parents.map(World.classNamed)).toOption
      .forall(_.exists(_.forall(unreadBeside(_, owner))))

  // A class and every class its tree declares: nested, local and anonymous ones. A class without
  // TASTy is itself and its member classes.
  private def declared(c: ClassSymbol)(using Context): List[ClassSymbol] =
    c.tree match {
      case Some(tree) => World.classes(tree).map(_.symbol)
      case None       =>
        val members = Try(c.declarations).getOrElse(Nil).collect { case k: ClassSymbol => k }
        c :: members.flatMap(declared)
    }

}
