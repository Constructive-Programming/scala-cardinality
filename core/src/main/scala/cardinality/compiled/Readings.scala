package cardinality.compiled

import scala.PartialFunction.cond

import cardinality.analysis.inhabitation.Inhabitation
import cardinality.analysis.inhabitation.Inhabitation.{Binding, Count, Shape}
import cardinality.analysis.resolution.TopTypes
import cardinality.analysis.{AnalysisWork, Estimates}
import cardinality.types.Traversals
import tastyquery.Contexts.*
import tastyquery.Symbols.*
import tastyquery.Trees.*
import tastyquery.Types.{Type, TypeRef}

/** What the compiled front end measures so far, read from symbols and types
  * (docs/plans/compiled-own-types.md, "Front end: design and status", lists the slices): a `Left`
  * names what a row needs that no slice reads yet, and is never a count. A type the counting model
  * refuses is the row's `?` with the model's reason (`Unread.Refused`).
  *
  * Method rows: a method or value whose environment is its own parameters, those of the methods a
  * local definition is written in (`local` says which of them it cannot read), and what the classes
  * around it hold (`Receivers`; a concrete member around it computes from what the environment
  * already holds, and an object holds nothing), over the types `Shapes` reads and the type
  * parameters as `Shapes.binder` reads them.
  *
  * An inline method counts as a method unless an expansion of it is decided at a call site, which
  * `Inlines` says: its refusal is the row's reason, the model's own.
  *
  * A class's row is its primary constructor's, read by `Constructors` where the class is declared:
  * a class in a class is built on an instance of each class around it, whose captures the row
  * lists. Definition rows are measured by `Stored`.
  */
final private[compiled] class Readings(world: World, stored: Stored, inlines: Inlines)(using
    Context
) {
  import Unread.Uncovered

  // A capability record is read as what its template supplies as a receiver: `Shapes` asks
  // `Receivers`, which reads types with `Shapes`.
  private val shapes: Shapes = new Shapes(world, receivers)
  private val bounds = new Bounds(shapes)
  private lazy val receivers: Receivers = new Receivers(world, shapes)
  private lazy val including = new Receivers(world, shapes, Some(Estimates.Direction.Up))
  private lazy val excluding = new Receivers(world, shapes, Some(Estimates.Direction.Down))
  private val constructors = new Constructors(shapes, stored, receivers)
  private val evidence = new Evidence
  private val scopes = new Scopes(world, shapes)
  private val spaces = new Spaces(world)
  private val Clauses = "a value a case clause around leaves not read"

  // ---- method rows --------------------------------------------------------------------------

  /** The count of a method row, and its captures: the names of what the methods and classes around
    * it supply. A class's row measures its primary constructor.
    */
  def method(tree: ValOrDefDef): Either[String, (Count, List[String])] =
    measured(tree).left.flatMap { why =>
      // Its captures: what the classes and methods around it supply, as for any member row.
      lazy val around = World
        .owners(tree.symbol.owner)
        .collect { case c: ClassSymbol if !c.isModuleClass => c.tree }
        .flatten
        .reverse
      lazy val methods = enclosing(tree.symbol.owner, tree.symbol).fold(_ => Nil, _._1)
      def at = Readings.Row(tree, around, methods)
      Either.cond(singleGoal(tree), Count.Finite(1) -> captures(at), why)
    }

  // The fallback where `measured` leaves a row for any reason: a member whose goal has one value
  // has one implementation whatever its receivers, scopes or the methods around it hold, as
  // `counted` reads it first. Read only for a result that names no type parameter of the member
  // or of a definition around it, and no type member of a class around it (or of what that class
  // extends), whose meaning only the reading left gives. A constructor, a row `Readings.later`
  // leaves and a `transparent` result (rule X, `inlines.narrowed`) keep their reason.
  private def singleGoal(tree: ValOrDefDef): Boolean =
    !World.isConstructor(tree.symbol) && Readings.later(tree.symbol).isRight &&
      inlines.narrowed(tree.symbol).isEmpty && {
        val scoped = World.owners(tree.symbol).flatMap {
          case c: ClassSymbol =>
            (c :: World.ancestors(c)).flatMap { k =>
              k.typeParams ++ k.declarations.collect { case t: TypeMemberSymbol => t }
            }
          case term: TermSymbol =>
            term.tree.toList.collect { case d: DefDef => Shapes.typeParameters(d) }.flatten
          case _ => Nil
        }
        val result = World.declared(tree)
        !World.mentions(result, scoped.toSet) &&
        terminal(result, Shapes.Env.of(Nil, tree.symbol)).contains(true)
      }

  // Whether a result type has one value.
  private def terminal(result: Type, env: Shapes.Env): Either[Unread, Boolean] =
    shapes.of(result, env).map(goal => TopTypes.terminalGoal(TopTypes.polarized(goal, true)))

  private def measured(tree: ValOrDefDef): Either[String, (Count, List[String])] = {
    // A constructor, primary or secondary, runs where its class is declared: the instance it
    // builds does not exist yet.
    val constructs = World.isConstructor(tree.symbol)
    val owner = if (constructs) tree.symbol.owner.owner else tree.symbol.owner
    for {
      _ <- if (constructs) Right(()) else Readings.later(tree.symbol)
      // A constructor row reads the classes around its class; a member reads its receivers.
      // A local definition, or a class written in a body, reads the methods it is written in,
      // then the classes around them.
      (methods, top) <- enclosing(owner, tree.symbol)
      scope <- scopes.local(tree, methods)
      around <- aroundOf(tree, owner, top)
      at = Readings.Row(tree, around, methods, scope)
      count <-
        // A constructor builds its instance: its row reads its parameters only.
        if (
          constructs || built(
            top,
            // The member of `top` the definition is: itself or the method it is written in.
            (methods :+ tree).find(_.symbol.owner == top).getOrElse(tree).symbol,
            inlined = (tree :: methods).exists(of => inlines.inlineMethod(of.symbol))
          )
        ) Readings.estimated(row(at))
        // No call of a member of a template that is never built returns: one implementation.
        else Right(Count.Finite(1) -> captures(at))
    } yield count
  }

  // The classes around a row that hold its environment.
  private def aroundOf(
      tree: ValOrDefDef,
      owner: Symbol,
      top: Symbol
  ): Either[String, List[ClassDef]] =
    if (!World.isConstructor(tree.symbol)) receivers.around(top)
    // A class in a class is built on an instance of the class around it, whose state its
    // constructor's positions may take; an object holds no such state.
    else if (World.inObjects(tree.symbol.owner)) Right(Nil)
    else receivers.around(owner)

  // The count of a row whose templates are built, and its captures.
  private def row(at: Readings.Row): Either[String, (Count, List[String])] =
    (at.tree match {
      case constructor: DefDef if World.isConstructor(constructor.symbol) =>
        constructed(constructor, at)
      case _ => bounded(counted(at, _))
    }).map(_ -> captures(at)).left.flatMap {
      // A row the model refuses (`?`) lists no captures: it has no count to attribute
      // them to.
      case Unread.Refused(reason)       => Right(Count.Unresolved(List(reason)) -> Nil)
      case Unread.Guessed(reason, _, _) => Right(Count.Unresolved(List(reason)) -> Nil)
      case Uncovered(what)              => Left(what)
    }

  // A constructor's count. Its body is the class's, which another implementation need not share,
  // and no instance exists yet whose members or parents could offer a given.
  private def constructed(constructor: DefDef, at: Readings.Row): Either[Unread, Count] = {
    import at.{around, methods, parameters, scope}
    val owner = constructor.symbol.owner.owner
    for {
      _ <- evidence.searched(parameters, parameters, Some(Nil))
      // A class written in a body captures the parameters of the methods around it; a
      // secondary constructor's self-invocation sees other scopes: not read yet.
      _ <- Either.cond(
        methods.isEmpty || Readings.primary(constructor.symbol),
        (),
        Uncovered(s"a secondary constructor of a class written in a body: ${owner.name}")
      )
      _ <- Scopes.left(scope).map(Uncovered(_)).toLeft(())
      env <- environment(at)
      taken <- captured(at, env, Some(Nil))
      count <- constructors.count(constructor, around, typeBinders(methods), taken)
    } yield count
  }

  // Estimate for a `transparent inline` result (rule X): the declared result, which holds every
  // expansion's, an upper bound (docs/plans/estimates.md).
  private def declaredBound(why: String): Boolean = !Estimates.refuses(
    "an upper bound, a transparent inline method read at its declared result: " +
      why.split("declared ").last
  )

  // A `transparent inline` result is refused first (rule X: callers see the expansion's type).
  // A goal with one value has one implementation whatever the environment holds (v1.md §2), so
  // the result is read next, before what an inline body does (a one-valued goal settles it);
  // else the count is the solver's over the parameters and what the receivers hold.
  private def counted(at: Readings.Row, receivers: Receivers): Either[Unread, Count] = {
    import at.{around, parameters, tree}
    val declared = World.declared(tree)
    // The count over what the receivers `kept` hold.
    def solved(env: Shapes.Env, result: Shape, kept: List[ClassDef]) =
      for {
        // After the one-valued result: such a result needs nothing of the environment.
        _ <- Scopes.left(at.scope).map(Uncovered(_)).toLeft(())
        _ <- inlines
          .refusal(tree.symbol, !Estimates.refuses(_))
          .filterNot(why => inlines.narrowed(tree.symbol).contains(why) && declaredBound(why))
          .map(Unread.Refused(_))
          .toLeft(())
        wrapping = evidence.binders(tree, declared)
        _ <- evidence.searched(parameters, parameters, wrapping)
        found <- receiverEvidence(at)
        held <- receivers.bindings(kept, tree.symbol, env, found)
        taken <- captured(at, env, wrapping)
        inputs <- Traversals.sequence(parameters.map { p =>
          // A proof that fixes a type parameter is the identity's, one value (`Reflexive`).
          if (proofs(at).proofs(p.symbol)) Right(Shape.Product(Nil))
          else shapes.of(p.tpt.toType, env)
        })
        // Under the proofs of the bounds of the parameters the result or a value mentions.
        count <- bounds.count(
          held ++ taken ++ summons(tree, env) ++ parameters
            .lazyZip(inputs)
            .map(Readings.bound(tree)),
          result,
          env
        )
      } yield count
    for {
      // Estimate: the declared result, which holds every expansion's, an upper bound
      // (docs/plans/estimates.md).
      _ <- inlines.narrowed(tree.symbol).filterNot(declaredBound).map(Unread.Refused(_)).toLeft(())
      plain <- environment(at, ranged = false)
      // A type bound a clause around adds is read, each way, only where the result is not one value.
      count <- building(declared, tree.symbol)(terminal(declared, plain)) { one =>
        if (one) Right(Count.Finite(1))
        else
          // A sum receiver not read is refused: its cases multiply a goal's choices
          // (omega-polynomials.md), so no bound on the rest stands for the whole.
          environment(at).flatMap(env =>
            building(declared, tree.symbol)(shapes.of(declared, env))(solved(env, _, around))
          )
      }
    } yield count
  }

  // `count` over a `goal`, whose estimates mark the row. A goal that is a class with parameters that
  // are no public field, read as public ones, is counted from above (`Fallbacks.Shown`). That is the
  // count where it gives one implementation, since the class's constructor, which the site may call,
  // builds it, and where the class is a value class, which is its field (`wrapper`). Either holds
  // only of a class the method builds: one it is also given, whose parameters it cannot read, logs
  // the estimate where the input is read.
  private def building[A](declared: Type, site: Symbol)(goal: => Either[Unread, A])(
      count: A => Either[Unread, Count]
  ): Either[Unread, Count] = {
    val (read, logged) = Estimates.recording(goal)
    val counted = read.flatMap(count)
    val settled = concealing(declared, logged.map(_._1)).exists(c =>
      counted.contains(Count.Finite(1)) || shapes.classes.wrapper(c, site)
    )
    if (!settled) Estimates.replay(logged)
    counted
  }

  // The class of a result, which its type arguments do not name, where `logged` is only that it has
  // parameters that are no public field.
  private def concealing(declared: Type, logged: List[String]): Option[ClassSymbol] =
    World.classNamed(declared).filter { c =>
      logged == List(Fallbacks.Shown + c.displayFullName) &&
      cond(declared.dealias) {
        case World.Named(_, arguments) =>
          !arguments.exists(World.mentions(_, Set(c)))
      }
    }

  // The givens an inline body summons, as its contextual inputs where their types read (the
  // estimate `Inlines.Summoned`; one that does not read is left out, as the other summons are).
  private def summons(tree: ValOrDefDef, env: Shapes.Env): List[Binding] =
    inlines.summoned(tree.symbol).zipWithIndex.flatMap { (tpe, index) =>
      val id = s"${tree.symbol.displayFullName}.<summon#$index>"
      shapes.of(tpe, env).toOption.map(Binding(id, _, Some(s"<summon#$index>")))
    }

  // For a receiver's evidence, code between a local definition and its class (a method, a
  // value's initializer, a class-body statement) may declare givens or import, and a
  // context-function result's binders are not compared with it: not read yet.
  private def receiverEvidence(at: Readings.Row): Either[Unread, Set[Symbol]] =
    if (
      !World.owners(at.tree.symbol.owner).takeWhile(!_.isClass).exists(_.isTerm) &&
      !evidence.functionResult(World.declared(at.tree))
    )
      evidence.receiverSearch(at.around, at.tree.symbol, at.parameters)
    else Right(Set.empty[Symbol])

  // The parameters of the methods a local definition is written in that it may name, as values of
  // its environment. Their anonymous ones compete with the contextual parameters of the methods
  // inside them and the definition's own (under a result's `wrapping` binders);
  // `Scopes.local` has read the scopes between. A function literal's `_` the source writes
  // (`(_: A) ?=> …`) is keyed by a literal the report names otherwise: not read yet.
  private def captured(
      at: Readings.Row,
      env: Shapes.Env,
      wrapping: Option[List[Type]]
  ): Either[Unread, List[Binding]] =
    Traversals
      .sequence(at.methods.tails.collect {
        case method :: inner =>
          val taken = Readings.taken(method).filterNot(p => at.scope.hidden(p.symbol))
          val deeper = (method :: inner).flatMap(Shapes.parameters) ++ at.parameters
          val spelled =
            if (!Readings.literal(method.symbol)) Nil
            else taken.filter(p => Readings.anonymous(p) && !p.pos.isZeroExtent)
          Readings
            .plainInputs(spelled)
            .flatMap(_ => evidence.searched(taken, deeper, wrapping))
            // A method around the definition took them before its receiver was built (a by-name
            // type is read past its arrow, as nothing preceding); an inline one is evaluated where
            // it is read, and may be the receiver.
            .flatMap(_ =>
              Traversals.sequence(taken.map { parameter =>
                val before = env.copy(preceding = !parameter.symbol.isInline)
                // A case clause around the definition may bind it at a narrower type, or its fields.
                // A case class rule B reads by its builders is not read by its fields: where the
                // clause takes all its values, it is the parameter's type; elsewhere it is not read.
                val declared = parameter.tpt.toType
                at.scope.narrowed.get(parameter.symbol) match {
                  case Some(space) if spaces.fieldwise(space, before.site) =>
                    spaces.shape(space, shapes.of(_, before), Uncovered(Clauses))
                  case Some(space) if !spaces.whole(space, declared) => Left(Uncovered(Clauses))
                  case _                                             => shapes.of(declared, before)
                }
              })
            )
            .map(taken.lazyZip(_).map(Readings.bound(method)))
      }.toList)
      .map(_.flatten)
      .flatMap(values => clauseBinders(at.scope, env).map(values ++ _))

  // The binders of the case clauses around a local definition that are read as values beside
  // those they are taken from (`Scopes.Binders`).
  private def clauseBinders(scope: Scopes.Local, env: Shapes.Env) =
    Traversals.sequence(scope.binders.map { binder =>
      val id = s"${binder.owner.displayFullName}.<case>.${binder.name}"
      World
        .valued(binder.declaredType)
        .toRight(Uncovered(Clauses))
        .flatMap(shapes.of(_, env))
        .map(Binding(id, _, Some(binder.name.toString)))
    })

  // Members of a receiver that may call the measured one leave the row. Taken for free capabilities
  // they bound the count from above (register D31): a count of 0 then is the count. Any other is
  // the estimate (docs/plans/estimates.md, slice 2), and the count where leaving them out, a lower
  // bound, gives the same.
  private def bounded(count: Receivers => Either[Unread, Count]): Either[Unread, Count] =
    count(receivers).left.flatMap {
      case unread @ Uncovered(why) if why.startsWith(Receivers.Reenters) =>
        lazy val upper = count(including).toOption
        val name = why.stripPrefix(Receivers.Reenters).dropWhile(c => c == ' ' || c == ':')
        upper
          .filter(_.isZero)
          .orElse(Receivers.viewed(name)(upper, count(excluding).toOption).flatten)
          .toRight(unread)
      case unread => Left(unread)
    }

  // The type parameters of the measured method and of the methods around it (`Shapes.binder`),
  // beside its receivers', and the method as the site rule F reads an opaque type from.
  // A type parameter a case clause around equates with a type is that type; one it bounds is read
  // each way (`Scopes.Bounded`) where estimates are on, else refused (`Scopes.Local`).
  private def environment(at: Readings.Row, ranged: Boolean = true): Either[Unread, Shapes.Env] = {
    import at.{around, methods, tree}
    val scope = at.scope.refinements
    for {
      receiving <- receivers.atoms(around)
      env = Shapes.Env.of(receiving ++ typeBinders(methods :+ tree), tree.symbol)
      up <-
        if (!ranged || scope.lowered.isEmpty && scope.raised.isEmpty) Right(false)
        else
          Estimates
            .ranged(Scopes.Bounded, true, Scopes.Refined.estimate, false)
            .toRight(Uncovered(Scopes.Refined.refusal))
    } yield {
      val read = (tpe: Type) => shapes.of(tpe, env.copy(tagged = tagged(at, env)))
      val bounded =
        if (!up) Map.empty
        else
          scope.lowered.map((b, tpe) =>
            b -> read(tpe).flatMap(t => env.binding(b).map(own => Shape.Sum(List(own, t))))
          ) ++
            scope.raised.map((b, tpe) => b -> read(tpe))
      val proven = proofs(at).equal
      val fixed = (scope.equal ++ proven).map((b, tpe) => b -> read(tpe)) ++ bounded
      env.copy(
        tagged = tagged(at, env),
        // A proof's parameter, as a type, is the type the proof gives it.
        written = env.written ++ proven.map((b, tpe) => b -> (tpe, env)),
        binders = env.binders ++ fixed.collect { case (b, Right(shape)) => b -> shape },
        unread = env.unread ++ fixed.collect { case (b, Left(why)) => b -> why }
      )
    }
  }

  // The equality proofs on type parameters a definition takes (`Reflexive`).
  private def proofs(at: Readings.Row): Reflexive.Proofs =
    Reflexive.of(at.parameters, typeBinders(at.methods :+ at.tree).map(_._1).toSet[Symbol])

  // The elements whose runtime class the definition holds: an array of one among its parameters or
  // its captures (`Shapes.standard`).
  private def tagged(at: Readings.Row, env: Shapes.Env): Set[Shape] = {
    val held = at.parameters ++ at.methods.flatMap(Readings.taken)
    // A type the classpath does not hold is no array: what reads it refuses on its own.
    held
      .flatMap(p => scala.util.Try(p.tpt.toType.dealias).toOption)
      .filter(t => scala.util.Try(World.classNamed(t)).isSuccess)
      .collect { case World.Applied("scala.Array", List(element)) => shapes.of(element, env) }
      .collect { case Right(shape) => shape }
      .toSet
  }

  // The type parameters of definitions (`Shapes.binder`).
  private def typeBinders(of: List[ValOrDefDef]) = for {
    case definition: DefDef <- of
    case binder: TypeParamSymbol <- Shapes.typeParameters(definition)
  } yield binder -> Shapes.binder(definition.symbol, binder)

  // The methods a definition is written in, outermost first, at whatever depth (a member of a
  // class in a body, or of a template inside such a class, is written in them too), and the
  // innermost owner that is none: a class, an object or a package. A value a definition is
  // written in adds nothing: its right-hand side runs before the value exists.
  private def enclosing(
      owner: Symbol,
      measured: Symbol
  ): Either[String, (List[DefDef], Symbol)] = {
    val owners = World.owners(owner)
    val innermost = owners.find(!_.isTerm).getOrElse(owner)
    Traversals
      .sequence(owners.collect { case term: TermSymbol => term }.map { term =>
        term.tree match {
          // A class-body statement is the primary constructor's: a definition in one reads the
          // instance as a member does, its constructor parameters among what the class holds (it
          // runs inside the template). The parents' arguments, which the primary
          // constructor owns too, are evaluated before the instance exists. A secondary
          // constructor's body reads the instance its first call built, whose fields that call's
          // arguments fix: not read yet.
          case Some(_: DefDef) if Readings.primary(term) && term.owner.tree.exists {
                case template: ClassDef =>
                  !template.rhs.parents.exists(Readings.declares(_, measured))
                case _ => false
              } =>
            Right(None)
          case Some(constructor: DefDef) if World.isConstructor(constructor.symbol) =>
            Left("a definition in a constructor's body")
          case Some(method: DefDef) => Right(Some(method))
          // A member value's initializer runs while its template is built: where that always
          // throws, whether the definition was called first is the body reading's to say.
          case Some(_: ValDef) if term.owner.tree.exists {
                case template: ClassDef => Bodies.alwaysThrows(template)
                case _                  => false
              } =>
            Left("a definition in the initializer of a template that is never built")
          case Some(_: ValDef) => Right(None)
          case _               => Left(s"an enclosing definition: ${term.name}")
        }
      })
      .map(found => found.flatten.reverse -> innermost)
  }

  // A row's captures, as the report lists them: the names its receivers supply, the parameters
  // of the methods a local definition is written in (one a nearer scope hides among them: the
  // report names what the code around it binds), and for an extension method the parameters of
  // its `extension` clause, written before the method.
  private def captures(at: Readings.Row): List[String] = {
    val group = at.tree match {
      case method: DefDef if method.symbol.isExtensionMethod && !method.pos.isUnknown =>
        Shapes
          .parameters(method)
          .filter(p => !p.pos.isUnknown && p.pos.startOffset < method.pos.startOffset)
          .map(_.name.toString)
      case _ => Nil
    }
    val taken = at.methods.flatMap(method => Readings.taken(method).map(captureName(method, _)))
    (receivers.names(at.around, at.tree.symbol) ++ taken ++ group).distinct.sorted
  }

  // A parameter of a method around a definition by the name the report gives it: an anonymous one
  // by its owner and position (`<using#i@method>`); one of a function literal the compiler
  // made around a context-function body by the definition whose result that is
  // (`<context#i@owner>`), counted over such literals from it inward.
  private def captureName(method: DefDef, parameter: ValDef): String = {
    def made(symbol: Symbol) = Readings.literal(symbol) && symbol.tree.exists {
      case function: DefDef => Targets.Scope.contextual(function)
      case _                => false
    }
    def index = Shapes.parameters(method).indexOf(parameter)
    if (!Readings.anonymous(parameter)) parameter.name.toString
    else if (!made(method.symbol)) s"<using#$index@${Targets.pathOf(method.symbol)}>"
    else {
      // `made` holds of the method itself, so `literals` is never empty, nor `owner` (a package).
      val (literals, owner) = World.owners(method.symbol).span(made)
      val outer = literals.tail.flatMap(_.tree).collect { case d: DefDef => Shapes.parameters(d) }
      s"<context#${outer.flatten.size + index}@${Targets.pathOf(owner.head)}>"
    }
  }

  // Whether every template a member runs in is ever built (register D26: code of a template
  // never built runs in no program): its own and each one its instances carry, an inner
  // class its outer instance, an anonymous class the receiver of the code it is made in, a member
  // object the instance it belongs to; a template a static object encloses is built without the
  // object. A template whose construction, or an ancestor's of the module, always throws, the
  // measured member's own initializer aside, leaves no instance. An inline member is expanded
  // where it is called, which builds no static object: such an owner does not stop the call.
  private def built(owner: Symbol, measured: Symbol, inlined: Boolean): Boolean = {
    def static(c: ClassSymbol) = c.isModuleClass && World.inObjects(c)
    // A static object holds a template written as its member without building it; a method of
    // it that the template is made in runs only once the object is built.
    def carried(c: ClassSymbol): List[ClassSymbol] =
      c :: World
        .owners(c.owner)
        .collectFirst { case o: ClassSymbol => o }
        .filterNot(o => static(o) && (inlined || c.owner == o))
        .toList
        .flatMap(carried)
    owner match {
      case c: ClassSymbol if !(inlined && static(c)) =>
        !carried(c).exists(world.unbuilt(_, Some(measured)))
      case _ => true
    }
  }

}

private[compiled] object Readings {

  /** The reason a `~1` from an estimate of no implementation carries. */
  val Accepted =
    "a guess, one implementation accepted: what the reading left out is provided elsewhere and unknown"

  /** A parameter's package opened at its own path: each type member witness is the atom `p.X` names
    * (`PathTypes.member`), so a signature's `p.X` is what `p`'s members hold.
    */
  def opened(id: String, shape: Shape): Shape = shape match {
    case Shape.Existential(witnesses, body) =>
      // A record's type member witness (`Owner#X`); a wildcard's keeps its package.
      val atoms = witnesses
        .filter(_.contains('#'))
        .map(w => w -> s"path:$id#${w.substring(w.lastIndexOf('#') + 1)}")
        .toMap
      val rest = witnesses.filterNot(atoms.contains)
      val body1 = cardinality.analysis.inhabitation.ExistentialInputs.mapAtoms(body)(atom =>
        atoms.get(atom.id).fold(atom)(Shape.Atom(_))
      )
      if (rest.isEmpty) body1 else Shape.Existential(rest, body1)
    case _ => shape
  }

  /** A row's reading with estimates on, marked where one applied. An estimate of no implementation
    * from upper bounds alone is the count, and so are an upper and a lower bound that agree.
    * Otherwise a 0 would say no implementation exists, which what the reading left out may supply:
    * the row is `~1`, one implementation accepted, as a developer reasoning about code that is
    * provided elsewhere and unknown here does.
    */
  def estimated[A](read: => Either[String, (Count, A)]): Either[String, (Count, A)] = {
    val (first, reasons, site) = Estimates.collected(read)
    val high = Option.when(bounding(Estimates.Upper)(reasons))(first -> reasons)
    val low = lower(first -> reasons, high.map(_._1), site)(Estimates.collecting(read))
    val (shown, logged) = high.orElse(low).getOrElse(first -> reasons)
    val (up, down) = (high.flatMap(_._1.toOption), low.flatMap(_._1.toOption))
    contradiction(up, down) match {
      case Some(why)               => shown.map((_, a) => (Count.Unresolved(List(why)), a))
      case None if agree(up, down) => shown
      case None                    => shown.map((count, a) => (accepted(count, logged), a))
    }
  }

  private def bounding(prefix: String)(logged: List[String]) = logged.forall(_.startsWith(prefix))

  // A row's lower bound: its `first` reading, up, where that is one, or it read `again`, each two-way
  // site down, where one applied. A site whose lower bound only confirms is read down where there is
  // an upper bound, `high`, to confirm.
  private def lower[A](
      first: (Either[String, (Count, A)], List[String]),
      high: Option[Either[String, (Count, A)]],
      site: Estimates.Site
  )(again: => (Either[String, (Count, A)], List[String])) = {
    val twice = site match {
      case Estimates.Site.Single    => false
      case Estimates.Site.Confirmed => high.exists(_.exists(!_._1.isZero))
      case Estimates.Site.Ranged    => true
    }
    if (bounding(Estimates.Lower)(first._2)) Some(first)
    else if (twice) Some(Estimates.downward(again)).filter(r => bounding(Estimates.Lower)(r._2))
    else None
  }

  // An estimate of no implementation from upper bounds alone is the count; any other is one accepted.
  private def accepted(count: Count, logged: List[String]): Count =
    if (logged.isEmpty || !count.isZero) marked(count, logged)
    else if (bounding(Estimates.Upper)(logged)) count
    else Count.Estimate(Count.Finite(1), logged :+ Accepted)

  /** A row's lower bound above its upper bound: two fallback readings contradict, which is a bug in
    * one of them.
    */
  def contradiction(high: Option[(Count, ?)], low: Option[(Count, ?)]): Option[String] =
    high.zip(low).collect {
      case ((up, _), (down, _)) if Count.above(down, up) =>
        s"estimates contradict: a lower bound ${down.render} above an upper bound ${up.render}"
    }

  // Whether a row's upper and lower bounds are one count: the row's own. A capacity (`≤2^64`) is a
  // bound itself, and two that are equal say no more.
  private def agree(high: Option[(Count, ?)], low: Option[(Count, ?)]): Boolean =
    high.map(_._1) == low.map(_._1) && high.exists(!_._1.isInstanceOf[Count.Bounded])

  def marked(count: Count, estimated: List[String]): Count = count match {
    case _ if estimated.isEmpty => count
    case _: Count.Unresolved    => count
    case _                      => Count.Estimate(count, estimated)
  }

  // A definition read: the classes around it that hold its environment, the methods it is written
  // in, outermost first, and what their scopes leave of them (`Scopes.local`).
  final private case class Row(
      tree: ValOrDefDef,
      around: List[ClassDef],
      methods: List[DefDef],
      scope: Scopes.Local = Scopes.Local.Plain
  ) {

    // The definition's value parameters.
    val parameters: List[ValDef] = tree match {
      case _: ValDef => Nil
      case d: DefDef => Shapes.parameters(d)
    }

  }

  // A value of the environment: a parameter of a definition, of the measured one or of a method it
  // is written in.
  private def bound(of: ValOrDefDef)(parameter: ValDef, shape: Shape) = {
    val id = s"${of.symbol.displayFullName}.${parameter.name}"
    Binding(id, Readings.opened(id, shape), Some(parameter.name.toString))
  }

  /** Whether a class is a context function's, which also answers searches for its result. */
  def function(c: ClassSymbol): Boolean = c.displayFullName.startsWith("scala.ContextFunction")

  /** Whether a method is one the compiler made of a function literal. */
  def literal(symbol: Symbol): Boolean = symbol.name.toString.startsWith("$anonfun")

  /** The unbounded type parameter held rigid in a body that a type is, if it is one. */
  def rigid(tpe: Type)(using Context): Option[TypeParamSymbol] = tpe.dealias match {
    case ref: TypeRef => Shapes.rigidParameter(ref)
    case _            => None
  }

  /** Whether a symbol is its class's primary constructor. */
  def primary(symbol: Symbol): Boolean =
    cond(symbol.owner) { case c: ClassSymbol => c.tree.exists(_.rhs.constr.symbol == symbol) }

  /** Whether a tree declares `symbol`, at any depth. */
  def declares(tree: Tree, symbol: Symbol): Boolean = Reentry.search(tree) {
    case d: ValOrDefDef if d.symbol == symbol => Some(true)
    case _                                    => None
  }

  /** Parameters the reading takes as inputs. A contextual one with a name is a value like any other
    * (slice S5): only implicit search tells it apart, and a body is counted, not searched. One
    * without a name (`anonymous`) is found by search alone, among whatever else is in scope: read
    * where `searched` tells it apart from its competitors; here, a receiver's that search was not
    * shown to find, and a function literal's `_` the source writes, are not read yet.
    */
  def plainInputs(parameters: List[ValDef]): Either[Unread, Unit] =
    parameters
      .find(anonymous)
      // Estimate: read as an ordinary input, the value search would find among others
      // (docs/plans/estimates.md).
      .filter(p =>
        Estimates.refuses(s"an anonymous contextual parameter read as an ordinary input: ${p.name}")
      )
      .map(p => Unread.Uncovered(s"an anonymous contextual parameter: ${p.name}"))
      .toLeft(())

  def contextual(symbol: TermSymbol): Boolean = symbol.isGivenOrUsing || symbol.isImplicit

  /** The parameters of a method, or of a function literal, that a body inside it may name: a
    * function literal's wildcard parameter (`_ => …`, a `{ case … }`'s own) is no value it can, and
    * an anonymous contextual one is a value where implicit search finds it (`searched`).
    */
  def taken(method: DefDef): List[ValDef] =
    Shapes.parameters(method).filter(p => contextual(p.symbol) || !p.name.toString.contains("$"))

  /** A contextual parameter without a name (`using T`, a context bound's evidence): the compiler
    * names it `x$N` or `evidence$N`, and a constructor's is not flagged synthetic.
    */
  def anonymous(parameter: ValDef): Boolean =
    contextual(parameter.symbol) && parameter.name.toString.contains("$")

  /** What a member's kind leaves to slices not read yet. A given alias, an implicit definition and
    * an extension method count as the methods they are (S5); a given instance is a class.
    */
  def later(symbol: TermSymbol)(using Context): Either[String, Unit] =
    Either.cond(!(contextual(symbol) && instance(symbol)), (), "a given instance")

  // A given instance's value or method: it builds the class the compiler names like it.
  private def instance(symbol: TermSymbol)(using Context): Boolean =
    symbol.isModuleVal || symbol.tree.exists {
      case member: ValOrDefDef =>
        World
          .classNamed(World.declared(member))
          .exists { c =>
            // Made with the given, at its own place (`Targets.instances`): a class written apart
            // that the given shares its name with is an alias's type.
            c.owner == symbol.owner && c.name.toString == symbol.name.toString &&
            c.tree.forall { made =>
              made.pos.isUnknown || member.pos.isUnknown ||
              made.pos.startOffset == member.pos.startOffset
            }
          }
      case _ => false
    }

  /** The solver's depth budget, the same for every row; its state budget is its own default. */
  val Depth = 64

  /** The solver's step budget for one row; with none, a few rows run for many minutes. A row that
    * spends it reads "target budget exhausted at …".
    */
  val Work = 3000000L

  /** The solver over a row's bindings within `Work` steps: a row that spends them is refused with
    * the budget named. `values` gives the values of a type met as a type argument
    * (`Shapes.values`).
    */
  def count(
      bindings: List[Binding],
      result: Shape,
      values: Shape => Option[Shape] = _ => None
  ): Count = {
    val work = new AnalysisWork(Work)
    try Inhabitation.count(bindings, result, inspect = work.step, maxDepth = Depth, values = values)
    catch { case stop: AnalysisWork.Exhausted => Count.Unresolved(List(stop.getMessage)) }
  }

}
