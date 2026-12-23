package cardinality.compiled

import scala.util.Try

import cardinality.analysis.{Estimates, StdlibModel}
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Symbols.{ClassSymbol, Symbol, TermSymbol}
import tastyquery.Trees.{ClassDef, DefDef, Import, Tree, ValDef, ValOrDefDef}
import tastyquery.Types.{AppliedType, Type, TypeLambda, TypeRef}

/** The anonymous contextual parameters implicit search finds for a definition (`Readings`): a
  * method's, a constructor's, a receiver's, each told apart from the candidates it competes with.
  */
final private[compiled] class Evidence(using Context) {
  import Unread.Uncovered

  // An anonymous contextual parameter (of `evidence`) is found by implicit search alone. A body is
  // counted, not searched, and what one declares tells nothing of the others; what encloses its
  // method is shallower and loses (implicit search prefers the nearer scope). So its competitors
  // are the contextual parameters at its method or deeper (`competitors`) and the binders the
  // measured definition's context-function result puts around every body (`wrapping`, None where
  // they are not read), each of which must be told apart from it (`apart`).
  def searched(
      evidence: List[ValDef],
      competitors: List[ValDef],
      wrapping: Option[List[Type]]
  ): Either[Unread, Unit] = {
    val anonymous = evidence.filter(Readings.anonymous)
    if (anonymous.isEmpty) Right(())
    else
      wrapping
        .toRight(Uncovered("an anonymous contextual parameter beside a context-function result"))
        .flatMap(apart(anonymous, competitors, _))
  }

  /** Whether search tells an anonymous parameter apart from a given of type `other`. */
  def apartFrom(parameter: ValDef, other: Type): Boolean =
    Evidence.seen(parameter).exists(told(_, other))

  def functionResult(result: Type) = World.classNamed(result).exists(Readings.function)

  // The binders a context-function result puts around the measured definition's body, clause after
  // clause: the parameters of the function literals at the head of its body, which the compiler
  // made from the result as it reads it; for a declaration without a body, the result's own
  // clauses, None where a context function is named but not read as one.
  def binders(tree: ValOrDefDef, result: Type): Option[List[Type]] = {
    def literals(body: Tree): List[Type] = body match {
      case Targets.Scope.Lambda(made) if Shapes.parameters(made).forall(_.symbol.isGivenOrUsing) =>
        Shapes.parameters(made).map(_.tpt.toType) ++ made.rhs.toList.flatMap(literals)
      case _ => Nil
    }
    def clauses(tpe: Type): Option[List[Type]] = tpe.dealias match {
      case applied: AppliedType if functionResult(applied) =>
        val types = applied.args.collect { case t: Type => t }
        Option
          .when(types.sizeIs == applied.args.size)(types)
          .flatMap(ts => clauses(ts.last).map(ts.init ++ _))
      case other => Option.unless(functionResult(other))(Nil)
    }
    val body = tree match {
      case d: DefDef => d.rhs
      case v: ValDef => v.rhs
    }
    body.map(literals).filter(_.nonEmpty).orElse(clauses(result))
  }

  // Whether search tells each anonymous parameter apart from every other contextual candidate it
  // competes with: one of its very type at its own site makes it ambiguous (refused); each other
  // one must be unrelated to it by subtyping (`told`). Tops, bottoms and `Singleton` relate to
  // every parameter, and a context function also answers searches for its result: not told apart. A
  // binder is declared by no site, so it is never ambiguous. Otherwise it is not read yet. A refusal of the model is reported first,
  // ahead of any verdict not read yet.
  private def apart(
      evidence: List[ValDef],
      parameters: List[ValDef],
      binders: List[Type]
  ): Either[Unread, Unit] = {
    val contextual = parameters.filter(p => Readings.contextual(p.symbol))
    val verdicts = for {
      p <- evidence.filterNot(staged)
      mine = Evidence.seen(p)
      (theirs, site) <-
        contextual.filter(_ ne p).map(q => Evidence.seen(q) -> (q.symbol.owner == p.symbol.owner))
          ++ binders.map(Some(_) -> false)
    } yield verdict(p, mine, theirs, site)
    verdicts
      .collectFirst { case refused @ Left(_: Unread.Refused) => refused }
      .orElse(verdicts.find(_.isLeft))
      .getOrElse(Right(()))
  }

  // Estimate: a `Type[T]` or `Quotes` carries nothing (`StdlibModel.Staged`), so which one search
  // finds is not observed.
  private def staged(p: ValDef): Boolean =
    Evidence
      .seen(p)
      .flatMap(World.classNamed)
      .exists(c => Evidence.Staged(c.displayFullName)) && !Estimates.refuses(StdlibModel.Staged)

  private def verdict(
      p: ValDef,
      mine: Option[Type],
      theirs: Option[Type],
      site: Boolean
  ): Either[Unread, Unit] = (mine, theirs) match {
    case (Some(m), Some(t)) if site && m.isSameType(t) =>
      Left(Unread.Refused(s"ambiguous anonymous evidence: ${m.showBasic}"))
    case (Some(m), Some(t)) if told(m, t) => Right(())
    case _                                =>
      Left(Uncovered(s"an anonymous contextual parameter search may not tell apart: ${p.name}"))
  }

  // Whether neither of two types conforms to the other in any body: distinct rigid parameters, or
  // one applied to arguments told apart; one and a class type; class types neither of whose classes extends the other; or, where one does,
  // both seen as the wider class with arguments told apart at some place, whatever its variance. A
  // type lambda is what it gives its own parameters, which are of no class. A type of no class
  // read here (a bounded parameter, a path) is not told apart, nor
  // is a class whose parents are not all known.
  private def told(mine: Type, theirs: Type): Boolean =
    unrelated(Evidence.applied(mine), Evidence.applied(theirs))

  private def unrelated(mine: Type, theirs: Type): Boolean =
    (World.classNamed(mine), World.classNamed(theirs)) match {
      case (Some(a), Some(b)) =>
        Evidence.nominal(a) && Evidence.nominal(b) && Try(classes(mine -> a, theirs -> b))
          .getOrElse(false)
      case (Some(c), None) => Evidence.nominal(c) && Evidence.rigid(theirs).nonEmpty
      case (None, Some(c)) => Evidence.nominal(c) && Evidence.rigid(mine).nonEmpty
      case (None, None)    =>
        Evidence.rigid(mine).zip(Evidence.rigid(theirs)).exists(_ != _ || arguments(mine, theirs))
    }

  private def classes(mine: (Type, ClassSymbol), theirs: (Type, ClassSymbol)): Boolean = {
    val ((m, a), (t, b)) = (mine, theirs)
    if (a.isSubClass(b)) m.baseType(b).exists(arguments(_, t))
    else if (b.isSubClass(a)) t.baseType(a).exists(arguments(m, _))
    else true
  }

  private def arguments(left: Type, right: Type): Boolean = (left.dealias, right.dealias) match {
    case (l: AppliedType, r: AppliedType) =>
      l.args.lazyZip(r.args).exists {
        case (x: Type, y: Type) => told(x, y)
        case _                  => false
      }
    case _ => false
  }

  // Whether a class's body leaves its constructor's contextual parameters alone in a search from
  // inside it, as a member reads its receiver's (a constructor's own row searches no body):
  // written without parents or a self type, importing nothing and declaring nothing contextual but
  // its parameters (the template's candidates are what search finds there).
  private def quiet(owner: ClassSymbol): Boolean =
    owner.tree.exists { cls =>
      Shapes.parentless(cls) && World.ownSelf(owner) && cls.rhs.body.forall {
        case _: Import           => false
        case member: ValOrDefDef =>
          member.symbol.isParamAccessor || !Readings.contextual(member.symbol)
        case _ => true
      }
    }

  // The receivers whose anonymous contextual parameters (a context bound's evidence) search from
  // the measured definition finds: each such parameter competes with every contextual parameter at
  // its class or deeper, those of the classes inside it and the definition's own (`deeper`), by
  // implicit search's scoping (a shallower one loses), and every template from its class
  // down to the definition, objects included, is `quiet`. Any other receiver is left to
  // `Readings.plainInputs`, which leaves the row uncovered.
  def receiverSearch(
      around: List[ClassDef],
      measured: Symbol,
      deeper: List[ValDef]
  ): Either[Unread, Set[Symbol]] = {
    def inside(c: ClassSymbol) =
      World.owners(measured).collect { case t: ClassSymbol => t }.takeWhile(_ != c) :+ c
    val found = around.tails.collect {
      case c :: below
          if Shapes.parameters(c.rhs.constr).exists(Readings.anonymous) &&
            inside(c.symbol).forall(quiet) =>
        val parameters = Shapes.parameters(c.rhs.constr)
        val competitors =
          parameters ++ below.flatMap(k => Shapes.parameters(k.rhs.constr)) ++ deeper
        apart(parameters.filter(Readings.anonymous), competitors, Nil).map(_ => c.symbol)
    }.toList
    Traversals.sequence(found).map(_.toSet)
  }

}

private object Evidence {

  // The staged types that carry nothing under the estimate `StdlibModel.Staged`.
  val Staged: Set[String] = Set("scala.quoted.Type", "scala.quoted.Quotes")

  // The classes every unbounded type parameter may relate to: the tops, `Null` and `Nothing` below
  // them, and `Singleton`, a marker every singleton type parameter may relate to. `nominal` also
  // excludes a context function's class, which answers searches for its result.
  private val Unordered = Set(
    "scala.Any",
    "java.lang.Object",
    "scala.Matchable",
    "scala.Null",
    "scala.Nothing",
    "scala.Singleton"
  )

  private def nominal(c: ClassSymbol): Boolean =
    !Unordered(c.displayFullName) && !Readings.function(c)

  // A parameter's type as its class's members see it: a primary constructor's parameter names the
  // constructor's copies of the class's type parameters, its field the class's own; none without
  // a field. A secondary constructor's parameters have no fields, and are compared among
  // themselves.
  private def seen(parameter: ValDef)(using Context): Option[Type] = {
    val owner = parameter.symbol.owner
    if (!Readings.primary(owner)) Some(parameter.tpt.toType)
    else
      owner.owner.asClass
        .getDecl(parameter.name)
        .collect { case field: TermSymbol if field.isParamAccessor => field.declaredType }
        .collect { case tpe: Type => tpe }
  }

  // A type lambda's result: two constructors are related only where what they give is.
  private def applied(tpe: Type)(using Context): Type = tpe.dealias match {
    case lambda: TypeLambda => lambda.resultType
    case _                  => tpe
  }

  // The type parameter a type names or applies (`A`, `F[A]`), held rigid in a body: one its bounds
  // say nothing of.
  private def rigid(tpe: Type)(using Context): Option[Symbol] = tpe.dealias match {
    case ref: TypeRef =>
      Shapes
        .heldParameter(ref)
        .filter(p => Shapes.unbounded(p.declaredBounds) || Shapes.rigidBounds(p.declaredBounds))
    case applied: AppliedType => rigid(applied.tycon)
    case _                    => None
  }

}
