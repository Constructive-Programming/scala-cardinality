package cardinality.compiled

import scala.PartialFunction.{cond, condOpt}
import scala.collection.mutable

import cardinality.analysis
import cardinality.types.Traversals
import cats.syntax.traverse.toTraverseOps
import tastyquery.Contexts.*
import tastyquery.Modifiers.Visibility
import tastyquery.Names.{nme, termName, Name}
import tastyquery.Symbols.*
import tastyquery.Trees.*
import tastyquery.Types.*
import tastyquery.{Modifiers, SourceLanguage}

/** The classes of the module (the top-level ones it compiles, and what is inside them) and which
  * classes outside it are read by their declarations. What extends a class and what overrides a
  * member is the closed world's to say (`ClosedProgram`), and what a dependency's class without
  * TASTy is, `DependencyClasses`'.
  */
final private[compiled] class World(
    val module: Set[ClassSymbol],
    closed: ClosedProgram,
    dependencies: DependencyClasses
)(using Context) {

  /** Whether a symbol is the module's: one of its top-level classes, or inside one. */
  def ofModule(symbol: Symbol): Boolean = symbol != null && inModule(symbol)

  private val inModule: Symbol => Boolean = new Memo({
    case c: ClassSymbol if module(c) => true
    case symbol                      => ofModule(symbol.owner)
  })

  /** Every class the module's trees declare. */
  lazy val classes: List[ClassDef] = module.toList.flatMap(_.tree).flatMap(World.classes)

  /** What shows a member the code outside its class may not select. */
  val hidden = new HiddenMembers

  /** The fully qualified name of a top-level class of the standard library or the JDK
    * (`World.standard`) that the module does not compile itself, or a class of cats the model reads
    * (`StdlibModel.Foreign`): the only names the standard model and the base types are asked.
    */
  def library(c: ClassSymbol): Option[String] =
    Option(c.displayFullName).filter(name =>
      c.owner.isPackage && (analysis.StdlibModel.Foreign(name) || !module(c) && World.standard(c))
    )

  /** The name of a final class of cats the model reads: its receiver is its value, with no member a
    * subclass supplies.
    */
  def valued(c: ClassSymbol): Option[String] = library(c).filter(_ => Shapes.isFinal(c))

  /** A library trait that only has effects (`ExecutionContext`, `Runnable`, `AutoCloseable`): each
    * member gives `Unit`, or the trait again (`prepare`, `andThen`). Effects are outside the model,
    * so every value of it is one, whatever it is applied to and whatever overrides its members.
    */
  object Effects {

    def unapply(tpe: Type): Boolean = condOpt(tpe) {
      case World.Named(ref, _) => ref.optSymbol
    }.flatten
      .exists(symbol => cond(symbol) { case c: ClassSymbol => only(c) })

    // A marker, which has no member to supply, is left to the standard model.
    private val only = new Memo[ClassSymbol, Boolean](c =>
      World.standard(c) && c.isTrait && c.openLevel != Modifiers.OpenLevel.Sealed && {
        val line = c :: World.ancestors(c)
        val members = World.members(c).collect {
          case m: TermSymbol if !m.isPrivate && !World.isConstructor(m) => m
        }
        members.exists(_.isAbstractMember) && members.forall(World.gives(_, line)) &&
        // Only the class file of a Java interface says it is sealed.
        (c.sourceLanguage != SourceLanguage.Java || dependencies.of(c).isRight)
      }
    )

  }

  /** Whether a template is never built (register D26): it, or a template of the module it extends,
    * evaluates something that always throws. The measured member's own initializer, `site`'s, is
    * the choice being counted, and is not read.
    */
  def unbuilt(c: ClassSymbol, site: Option[Symbol] = None): Boolean = {
    // Only a `val`'s initializer runs when the class is built.
    val initializer = site.flatMap(_.tree).collect { case v: ValDef => v }
    def read = templates(c).exists(Bodies.alwaysThrows(_, initializer))
    if (initializer.isEmpty) unbuiltOf.getOrElseUpdate(c, read) else read
  }

  private val unbuiltOf = mutable.Map.empty[ClassSymbol, Boolean]

  /** The templates of the module a class's construction runs: its own and its ancestors'. */
  def templates(c: ClassSymbol): List[ClassDef] = c.linearization.filter(ofModule).flatMap(_.tree)

  /** Whether a class of the program extends `c`, or the classes that do are not all known. */
  def extended(c: ClassSymbol): Boolean = closed.subclasses(c) != ClosedProgram.Subclasses.Empty

  /** Whether a class is concrete and no class of the program extends it: written `final` or not. */
  def closedClass(c: ClassSymbol): Boolean = !c.isAbstractClass && !extended(c)

  /** Whether a type is the singleton of a static object that is built: one value, whatever the
    * object holds.
    */
  def oneObject(tpe: Type, site: Symbol): Boolean = tpe.dealias match {
    case path: TermRef =>
      path.optSymbol
        .collect { case term: TermSymbol if World.inObjects(term) => term }
        .flatMap(_.moduleClass)
        .exists(World.owners(_).forall {
          case c: ClassSymbol => !unbuilt(c, Some(site))
          case _              => true
        })
    case _ => false
  }

  /** Whether no instance of `c` is ever built: there is at least one concrete class among `c` and
    * the classes of the program that extend it, and each is never built (D26), so a member `c`
    * declares never runs. Not where those classes are not all known, nor where there is none (a
    * trait nothing extends stays one a new body may implement). The measured member's own
    * initializer, `site`'s, is the choice being counted, and is not read.
    */
  def idle(c: ClassSymbol, site: Symbol): Boolean =
    idleness.getOrElseUpdate(
      (c, site),
      below(c).exists { ks =>
        val concrete = (c :: ks).filter(World.concrete)
        concrete.nonEmpty && concrete.forall(unbuilt(_, Some(site)))
      }
    )

  private val idleness = mutable.Map.empty[(ClassSymbol, Symbol), Boolean]

  /** Whether a class of the program that extends `c` is never built, its own initializers read. */
  val unbuiltBelow = new Memo[ClassSymbol, Boolean](below(_).exists(_.exists(unbuilt(_))))

  /** The classes of the program that extend `c`, where they are all known and read. */
  def below(c: ClassSymbol): Option[List[ClassSymbol]] = {
    val below = closed.subclasses(c)
    Option.when(below.complete && below.unnamed.isEmpty)(below.found)
  }

  /** Whether a class is read by its declaration: one of the module, or of a dependency with TASTy,
    * whose declarations are the program's and whose bodies are not read. The standard library and
    * the JDK are read by the standard model or not at all.
    */
  def readByDeclaration(c: ClassSymbol): Boolean =
    ofModule(c) || (c.tree.nonEmpty && !World.standard(c))

  /** Whether a type of `symbol` is read by its shape: the module's, or a dependency's outside the
    * standard library and the JDK (a class by its declaration or its symbols, an opaque type as one
    * value).
    */
  def shaped(symbol: Symbol): Boolean = ofModule(symbol) || !World.standard(symbol)

  /** What a dependency's class without TASTy is (`DependencyClasses`). */
  export dependencies.of as withoutTasty

  /** What extends a class, overrides a member or shares an instance (`ClosedProgram`). */
  export closed.{finalClass, mixes, overriders, overriding, traversed}

  /** The values of an intersection, each part one no other lies below (AGENTS.md, the closed
    * world). Where some part is closed (final or sealed, as is every class below it, all of them
    * known), they are the types of the classes whose instances they are: none where two parts share
    * no instance (`mixes`), otherwise the concrete classes among that part and those below it that
    * extend every part's class, are ever built (D26) and lie below every part as written (its
    * arguments and refinements), each an object or a final class, its own type that of all its
    * instances. Where every part is an open template (a trait or an abstract class, not sealed, its
    * subclasses all read), the counted body may implement them all at once: a value is any tuple of
    * the members of all the parts (`Met.Record`, read by `OpenRecords`; owner ruling 2026-12-21,
    * register D44), unless the parts' superclasses are unrelated (two abstract classes no class
    * extends both of), which leaves none. A part that names no class, a sealed part with an open
    * class below it, an open part with subclasses not all read, a concrete class something extends
    * beside an open template, two parts reaching one class with other arguments, and a concrete
    * class that extends every part's class but is extended, generic, not nested in objects alone or
    * not proven below every part as written are a `Left`.
    */
  def meet(parts: List[Type]): Either[String, World.Met] = {
    val classes = parts.flatMap(World.instanceClass)
    lazy val shown = parts.map(_.showBasic).mkString(" & ")
    lazy val closedBelow = classes
      .filterNot(open)
      .flatMap(k => below(k).filterNot(_.exists(open)).map(k :: _))
      .headOption
    if (classes.sizeIs < parts.size) Left(s"an intersection with a part that is no class: $shown")
    else closedBelow.fold(openMeet(parts, classes, shown))(closedMeet(parts, classes, _, shown))
  }

  private def open(k: ClassSymbol): Boolean =
    !finalClass(k) && k.openLevel != Modifiers.OpenLevel.Sealed

  // The meet where one part is closed: `listed` is its class and every class below it.
  private def closedMeet(
      parts: List[Type],
      classes: List[ClassSymbol],
      listed: List[ClassSymbol],
      shown: => String
  ): Either[String, World.Met] =
    if (classes.combinations(2).exists(pair => !mixes(pair.head, pair.last)))
      Right(World.Met.Classes(Nil))
    else
      Traversals
        .sequence(
          listed
            .filter(k => World.concrete(k) && classes.forall(k.isSubClass))
            .map(own(_, parts, shown))
        )
        .map(t => World.Met.Classes(t.flatten))

  // The meet where no part is closed.
  private def openMeet(
      parts: List[Type],
      classes: List[ClassSymbol],
      shown: => String
  ): Either[String, World.Met] =
    if (!classes.forall(open))
      Left(s"an intersection of a sealed class with an open class below it: $shown")
    else if (!classes.forall(below(_).nonEmpty))
      Left(s"an intersection of classes whose subclasses are not all read: $shown")
    else if (classes.exists(World.concrete))
      Left(s"an intersection of a class something extends and an open template: $shown")
    else if (World.unrelated(classes)) Right(World.Met.Classes(Nil))
    else if (World.reachedApart(parts, classes))
      Left(s"an intersection reaching one class with other arguments: $shown")
    else Right(World.Met.Record(classes))

  // The type of a concrete class's instances in the meet of `parts`, none if it is never built.
  private def own(
      k: ClassSymbol,
      parts: List[Type],
      shown: => String
  ): Either[String, Option[Type]] = {
    val tpe = if (k.isModuleClass) k.moduleValue.map(_.staticRef) else Some(k.staticRef)
    if (!finalClass(k)) Left(s"an intersection whose instances are of an extended class: $shown")
    else if (World.genericOrInner(k) || tpe.isEmpty)
      Left(s"an intersection whose instances are of a generic or inner class: $shown")
    else if (unbuilt(k)) Right(None)
    // Its class extends every part's: a part its type is not proven below (an argument or a
    // refinement, a type parameter in it among them) leaves the meet undecided.
    else
      tpe
        .filter(t => parts.forall(t.isSubType))
        .map(Some(_))
        .toRight(s"an intersection whose instances' types are not proven below every part: $shown")
  }

}

private[compiled] object World {

  /** The values of an intersection (`World.meet`): the types of the classes whose instances they
    * are, or any tuple of the members of its parts, each an open template (`OpenRecords`).
    */
  enum Met {
    case Classes(types: List[Type])
    case Record(parts: List[ClassSymbol])
  }

  // `isAbstractClass` holds of a trait too.
  private def concrete(k: ClassSymbol): Boolean = !k.isAbstractClass

  // Whether two superclasses of the classes (a trait's is the first class it extends) are
  // unrelated: no class extends both.
  private def unrelated(classes: List[ClassSymbol])(using Context): Boolean =
    classes
      .flatMap(_.linearization.find(!_.isTrait))
      .combinations(2)
      .exists(pair => !pair.head.isSubClass(pair.last) && !pair.last.isSubClass(pair.head))

  // Whether two parts reach one class (a part itself, or a class both extend) with other type
  // arguments, or through types that are not compared.
  private def reachedApart(parts: List[Type], classes: List[ClassSymbol])(using Context) =
    parts.zip(classes).combinations(2).exists { pair =>
      val List((l, lc), (r, rc)) = pair: @unchecked
      lc.linearization.filter(rc.linearization.contains).filterNot(universal).exists { k =>
        !scala.util.Try(l.baseType(k).zip(r.baseType(k)).exists(_.isSameType(_))).getOrElse(false)
      }
    }

  /** Whether `this` is of the class's own type: its self type, if any, is a supertype of the class
    * (an untyped alias `self =>` records the class's own). A self type that cannot be compared is
    * not the class's own.
    */
  def ownSelf(c: ClassSymbol)(using Context): Boolean =
    c.givenSelfType.forall { self =>
      scala.util.Try(c.appliedRefInsideThis.isSubType(self)).getOrElse(false)
    }

  /** Whether a class is one whose members every value has (`Any`, `Matchable`, `AnyVal` and the
    * compiler's parents of a case class), which call nothing back.
    */
  def universal(owner: Symbol): Boolean = Universal.contains(owner)

  /** Whether a symbol is declared in the standard library or the JDK's `java` packages, which the
    * standard model reads: the `scala` package and the subpackages the standard library declares (a
    * library's own namespace beside them is a dependency like any other). Another JDK namespace
    * (`javax`) is read like a Java dependency.
    */
  def standard(symbol: Symbol): Boolean =
    owners(symbol).collectFirst {
      case p: PackageSymbol => p.displayFullName.split('.').toList
    } match {
      case Some("java" :: _)                => true
      case Some("scala" :: Nil)             => true
      case Some("scala" :: subpackage :: _) => ScalaPackages.contains(subpackage)
      case _                                => false
    }

  // The `scala` package's subpackages: the `scala/*/` directories of scala-library 3.9.0 and
  // scala3-library 3.9.0.
  private val ScalaPackages: Set[String] = Set(
    "annotation",
    "beans",
    "caps",
    "collection",
    "compat",
    "compiletime",
    "concurrent",
    "deriving",
    "io",
    "jdk",
    "math",
    "quoted",
    "ref",
    "reflect",
    "runtime",
    "sys",
    "util"
  )

  /** A symbol and everything around it, innermost first. */
  def owners(symbol: Symbol): List[Symbol] =
    if (symbol == null) Nil else symbol :: owners(symbol.owner)

  /** Whether a symbol is one of the classes `tops`, or inside one. */
  def inside(symbol: Symbol, tops: Set[ClassSymbol]): Boolean =
    owners(symbol).exists(cond(_) { case c: ClassSymbol => tops(c) })

  /** Whether a class is an enum, not the class of one of its cases, which carries the flag too. */
  def isEnumClass(c: ClassSymbol): Boolean = c.isEnum && !c.isCaseClass

  /** Whether a class is nested only in objects and packages: one nested in a class or a body is a
    * class per enclosing instance or evaluation.
    */
  def inObjects(symbol: Symbol): Boolean = owners(symbol.owner).forall {
    case c: ClassSymbol => c.isModuleClass
    case other          => other.isPackage
  }

  /** Whether a class is generic or not nested in objects alone. */
  private def genericOrInner(c: ClassSymbol): Boolean = c.typeParams.nonEmpty || !inObjects(c)

  /** The parents that declare no member a count reads (v1.md §2), the compiler's own for a case
    * class among them.
    */
  val Memberless: Set[String] =
    Set("java.lang.Object", "scala.Product", "scala.Equals", "java.io.Serializable")

  private val Universal = new Names(
    Memberless ++ Set("scala.Any", "scala.Matchable", "scala.AnyVal")
  )

  /** Fully qualified names, a symbol's simple name read first: its full one is built each time. */
  final class Names(full: Set[String]) {
    private val simple = full.map(_.split('.').last)

    def contains(symbol: Symbol): Boolean =
      simple(symbol.name.toString) && full(symbol.displayFullName)

  }

  /** The classes a class inherits members from: `Any`, `Object`, `AnyVal` and the compiler's own
    * parents of a case class declare none a count reads.
    */
  def ancestors(c: ClassSymbol)(using Context): List[ClassSymbol] =
    c.linearization.drop(1).filterNot(universal)

  /** What a class and its ancestors declare. */
  def members(c: ClassSymbol)(using Context): List[TermOrTypeSymbol] =
    (c :: ancestors(c)).flatMap(_.declarations)

  /** Whether a class, or one it extends, reaches one parent through two of its parents with other
    * type arguments, or through parents that do not read. Reached again with the same ones, it is
    * one parent (a class linearizes it once).
    */
  def reachesTwice(c: ClassSymbol)(using Context): Boolean = {
    val above = ancestors(c)
    scala.util
      .Try((c :: above).exists { k =>
        val parents = k.parents
        // One parent (beside `Object`, in every class) gives each ancestor one type.
        parents.sizeIs > 1 && above.exists { ancestor =>
          val bases = parents.flatMap(_.baseType(ancestor))
          bases.exists(!_.isSameType(bases.head))
        }
      })
      .getOrElse(true)
  }

  /** Whether a symbol is declared under the package `root`, or under a package inside it. */
  def under(symbol: Symbol, root: String): Boolean = owners(symbol).exists { around =>
    around.isPackage &&
    (around.displayFullName == root || around.displayFullName.startsWith(root + "."))
  }

  /** Whether the site may call a definition, as rule B reads a constructor's or a factory's
    * modifiers: an unrestricted one; a `private[p]` one inside `p`; a `private` or `protected` one
    * inside its class, and a `private` one in its companion.
    */
  def callable(symbol: TermOrTypeSymbol, site: Symbol)(using Context): Boolean = {
    val around = owners(site).toSet
    def companion = cond(symbol.owner) { case k: ClassSymbol => k.companionClass.exists(around) }
    symbol.visibility match {
      case Visibility.Public                 => true
      case Visibility.Private                => around(symbol.owner) || companion
      case Visibility.ScopedPrivate(scope)   => around(scope)
      case Visibility.ScopedProtected(scope) => around(scope) || around(symbol.owner)
      case _                                 => around(symbol.owner)
    }
  }

  /** Whether the site may select a member on a value it is given: callable there, and not selected
    * on `this` alone: a `protected[this]` member, or a term private to the instance. The compiler
    * marks a `private` member it finds read on `this` alone private to the instance too, which a
    * new body may still select on another value, and TASTy does not tell it from an explicit
    * `private[this]` one: neither is taken as selectable, so a value observed through one is not
    * read (a capability record refuses it) rather than counted with a field it may not see.
    */
  def selectable(symbol: TermOrTypeSymbol, site: Symbol)(using Context): Boolean =
    callable(symbol, site) && (symbol.visibility match {
      case Visibility.ProtectedThis => false
      case Visibility.PrivateThis   => !symbol.isTerm
      case _                        => true
    })

  /** Whether the site observes a field: it may select it, or it is a case class's field the site
    * reads through the `_1`, `_2`, … the compiler gives the first parameter clause, which its
    * extractor selects too. A synthetic `_N` is public whatever the field's own modifier, so a
    * private case field is read wherever the class is; a field of a later clause has no `_N`, and a
    * class that declares its own `_N` has no synthetic one (its body is read as any member's).
    */
  def observable(field: TermSymbol, site: Symbol)(using Context): Boolean =
    selectable(field, site) || productRead(field, site)

  private def productRead(field: TermSymbol, site: Symbol)(using Context): Boolean =
    field.owner match {
      case c: ClassSymbol if c.isCaseClass && field.isParamAccessor =>
        tree(c).toOption
          .flatMap(_.rhs.constr.paramLists.collectFirst { case Left(first) => first })
          .exists { first =>
            val i = first.indexWhere(_.name.toString == field.name.toString)
            i >= 0 && c
              .getDecl(termName(s"_${i + 1}"))
              .exists(m => m.isSynthetic && callable(m, site))
          }
      case _ => false
    }

  /** Whether a member restates one every value has (`Any`'s `toString`, `hashCode`,
    * `equals(that: Any)`, and those of the compiler's parents of a case class: `canEqual`,
    * `productArity`, …), which the model excludes. An overload of such a name counts.
    */
  def restates(member: TermSymbol)(using Context): Boolean =
    member.allOverriddenSymbols.exists(overridden => universal(overridden.owner))

  /** A method's or a `val`'s body, where the tree holds one. */
  def rhs(definition: ValOrDefDef): Option[TermTree] = definition match {
    case d: DefDef => d.rhs
    case v: ValDef => v.rhs
  }

  /** A term's body, where its tree holds one (a pattern's variable has none). */
  def body(term: TermSymbol): Option[TermTree] =
    term.tree.collect { case definition: ValOrDefDef => definition }.flatMap(rhs)

  /** The field of `c` that a constructor parameter of that name is, if any. */
  def field(c: ClassSymbol, name: Name)(using Context): Option[TermSymbol] =
    c.declarations.collectFirst {
      case field: TermSymbol if field.isParamAccessor && field.name == name => field
    }

  /** A method's or a `val`'s declared result. */
  def declared(definition: ValOrDefDef): Type = definition match {
    case d: DefDef => d.resultTpt.toType
    case v: ValDef => v.tpt.toType
  }

  /** The term a reference names; none where it does not resolve, which may be anything. */
  def named(tree: Tree)(using Context): Option[TermSymbol] = tree match {
    case reference: TermReferenceTree =>
      scala.util.Try(reference.symbol).toOption.collect { case t: TermSymbol => t }
    case _ => None
  }

  /** Whether a type is a function's (`FunctionN`, `ContextFunctionN`). */
  def functional(tpe: TypeOrMethodic)(using Context): Boolean = tpe match {
    case t: Type =>
      classNamed(t).exists(_.displayFullName.matches("scala\\.(Context)?Function\\d+"))
    case _ => false
  }

  // Whether a member gives `Unit` or a value of one of `classes`, whatever it takes.
  private def gives(member: TermSymbol, classes: List[ClassSymbol])(using Context): Boolean = {
    def result(tpe: TypeOrMethodic): Boolean = tpe match {
      case method: MethodType => result(method.resultType)
      case self: ThisType     => classes.contains(self.cls)
      case value: Type        =>
        cond(value.dealias) {
          case Named(ref, _) =>
            ref.optSymbol.exists((defn.UnitClass :: classes).contains)
        }
      case _ => false
    }
    result(member.declaredType)
  }

  // A class applied to type arguments, by its full name.
  object Applied {

    def unapply(tpe: Type)(using Context): Option[(String, List[Type])] = tpe match {
      case Named(ref, arguments) =>
        for {
          c <- ref.optSymbol.collect { case c: ClassSymbol => c }
          types <- proper(arguments).toOption
        } yield c.displayFullName -> types
      case _ => None
    }

  }

  /** A concrete class, no enum or family, none of whose constructor's fields holds a by-name or
    * function type at any depth.
    */
  def strict(c: ClassSymbol)(using Context): Boolean =
    !isEnumClass(c) && !Shapes.isFamily(c) &&
      c.tree.exists(t => !Shapes.parameters(t.rhs.constr).exists(p => deferred(p.tpt.toType)))

  /** Whether a type is by-name or holds a function type at any depth (a context function's too); an
    * opaque alias, whose representation may hold one, is taken to.
    */
  def deferred(tpe: Type)(using Context): Boolean = tpe.dealias match {
    case _: ByNameType                                 => true
    case Named(ref, _) if ref.optSymbol.exists(opaque) => true
    case applied @ Applied(_, parts) => functional(applied) || parts.exists(deferred)
    case _                           => false
  }

  /** Whether a symbol is an opaque type alias. */
  def opaque(symbol: Symbol): Boolean =
    cond(symbol) { case alias: TypeMemberSymbol => alias.isOpaqueTypeAlias }

  /** Whether a method is a constructor, primary or secondary. */
  def isConstructor(symbol: Symbol): Boolean = symbol.name == nme.Constructor

  /** Every class a tree declares, itself included, at any depth. */
  def classes(tree: Tree): List[ClassDef] = collected(tree) { case c: ClassDef => c }

  /** What `read` gives each tree inside a tree, itself included, in order. */
  def collected[A](tree: Tree)(read: PartialFunction[Tree, A]): List[A] = {
    val found = List.newBuilder[A]
    Reentry.search(tree) { inner => found ++= read.lift(inner); None }: Unit
    found.result()
  }

  /** A class's tree; a class the module compiled from Java has none. */
  def tree(c: ClassSymbol): Either[String, ClassDef] =
    c.tree.toRight(s"a class without TASTy: ${c.displayFullName}")

  /** A term's type where it is a value's, no method's or package's. */
  def valued(tpe: TermType): Option[Type] = Some(tpe).collect { case value: Type => value }

  /** Type arguments that are types: a wildcard is not read. */
  def proper(arguments: List[TypeOrWildcard]): Either[String, List[Type]] =
    arguments.traverse {
      case tpe: Type => Right(tpe)
      case _         => Left("a wildcard type argument")
    }

  /** The first symbol a type as it is written names that passes `test`: through its prefix (a
    * path's values included, and the class of a `this` or `super`), its arguments and a wildcard's
    * bounds, an annotation, a refinement of a type or a value and its parent (a recursive one's
    * too), a union or an intersection, a type lambda's body and bounds, a match type's parts; an
    * alias is not followed.
    */
  def mentioned(tpe: TypeOrWildcard, test: Symbol => Boolean)(using Context): Option[Symbol] = {
    def first(types: TypeOrWildcard*) = types.iterator.flatMap(mentioned(_, test)).nextOption()
    tpe match {
      case ref: NamedType =>
        ref.optSymbol
          .filter(test)
          .orElse(ref.prefix match {
            case prefix: Type => mentioned(prefix, test)
            case _            => None
          })
      case self: ThisType            => Some(self.cls).filter(test)
      case sup: SuperType            => first(sup.thistpe)
      case applied: AppliedType      => first(applied.tycon :: applied.args*)
      case wildcard: WildcardTypeArg => first(wildcard.bounds.low, wildcard.bounds.high)
      case annotated: AnnotatedType  => first(annotated.typ)
      // A refined method's signature is not walked: its parent and a value's type are.
      case refined: TermRefinement =>
        first(refined.parent :: List(refined.refinedType).collect { case value: Type => value }*)
      case refined: TypeRefinement =>
        first(refined.parent, refined.refinedBounds.low, refined.refinedBounds.high)
      case rec: RecType           => first(rec.parent)
      case by: ByNameType         => first(by.resultType)
      case repeated: RepeatedType => first(repeated.elemType)
      case and: AndType           => first(and.first, and.second)
      case or: OrType             => first(or.first, or.second)
      case lambda: TypeLambda     =>
        first(lambda.resultType :: lambda.paramTypeBounds.flatMap(b => List(b.low, b.high))*)
      case matched: MatchType =>
        first(
          matched.bound :: matched.scrutinee :: matched.cases.flatMap(c =>
            c.pattern :: c.result :: c.paramTypeBounds.flatMap(b => List(b.low, b.high))
          )*
        )
      case _ => None
    }
  }

  /** Whether a type as it is written names one of `symbols` (`mentioned`). */
  def mentions(tpe: TypeOrWildcard, symbols: Set[Symbol])(using Context): Boolean =
    mentioned(tpe, symbols).nonEmpty

  /** A named type as it is applied: `C` with no argument, or `C[args]`. */
  object Named {

    def unapply(tpe: Type): Option[(TypeRef, List[TypeOrWildcard])] = tpe match {
      case ref: TypeRef         => Some(ref -> Nil)
      case applied: AppliedType =>
        condOpt(applied.tycon) { case ref: TypeRef => ref -> applied.args }
      case _ => None
    }

  }

  /** The class of a type's instances: an object's for its singleton, else the class it names. */
  def instanceClass(tpe: Type)(using Context): Option[ClassSymbol] = tpe.dealias match {
    case path: TermRef =>
      path.optSymbol.collect { case s: TermSymbol => s }.flatMap(_.moduleClass)
    case other => classNamed(other)
  }

  /** The class a type names, its aliases followed and its arguments left aside. */
  def classNamed(tpe: Type)(using Context): Option[ClassSymbol] = tpe.dealias match {
    case ref: TypeRef         => ref.optSymbol.collect { case c: ClassSymbol => c }
    case applied: AppliedType => classNamed(applied.tycon)
    case refined: RefinedType => classNamed(refined.parent)
    case _                    => None
  }

}
