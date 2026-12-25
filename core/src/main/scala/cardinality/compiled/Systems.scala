package cardinality.compiled

import cardinality.analysis.Estimates
import cardinality.capacity.{Fixpoint, NothingSize, Size}
import cardinality.types.Traversals
import cats.syntax.foldable.toFoldableOps
import tastyquery.Contexts.Context
import tastyquery.Symbols.*
import tastyquery.Types.*

/** The recursion of the stored side. A reading that reaches a class it is inside of is read again
  * as a system of equations, one per class of the module it names (`Equations.variable`), and
  * solved as a least fixed point (`Fixpoint`; docs/site/arithmetic/counting-data.md §8): least,
  * widened to its tier where a cycle keeps growing, and completed coinductively through the fields
  * a constructor does not demand.
  *
  * A cycle through a function's domain has no count (estimate: the class that takes the function
  * reads the one in its domain as one value, a guess), nor has one a lazy field leaves incomplete,
  * one whose widened value its own equation does not reach again (an intersection's bound, a factor
  * of 0, an instantiation it does not settle), or a class read with ever new type arguments.
  *
  * Each class and type is read by `stored`.
  */
final private[compiled] class Systems(stored: Stored)(using Context) {
  import Equations.{given, *}
  import Stored.Env
  import stored.{built, cases, each, expand, fields, of}

  /** What `reading` reads in `env`, as a system where it reaches a class it is inside of. The
    * reasons are those of every class read; a definition's own row (`self`) is its value in the
    * system.
    */
  def solved(env: Env, self: Option[Instance] = None)(
      reading: Env => Either[String, Held]
  ): Either[String, Held] =
    reading(env) match {
      case Left(Stored.Reaches()) => system(env, self, reading)
      case read                   => read
    }

  private def system(
      env: Env,
      self: Option[Instance],
      reading: Env => Either[String, Held],
      cut: Set[(Instance, Instance)] = Set.empty
  ): Either[String, Held] = {
    val like = env.copy(system = Some(Values(cut = cut)))
    for {
      root <- reading(like)
      found <- discover(like, root)
      reached = Reached(found)
      negative =
        for {
          k <- ordered(found.keys)
          to <- ordered(found(k).domains)
          if to == k || reached.reaches(to)(k)
        } yield k -> to
      _ <- negative
        .map(_._1.cls.displayFullName)
        .distinct
        .find(name =>
          Estimates.refuses(
            s"a class in the domain of a function it takes read as one value: $name"
          )
        )
        .map(name => s"recursion through a function's domain: $name")
        .toLeft(())
      read <-
        if (negative.isEmpty) solution(like, self, reading, reached)
        else system(env, self, reading, cut ++ negative)
    } yield read
  }

  // The classes a system reads, each over empty values, and which of them each leads to.
  final private class Reached(val found: Map[Instance, Held]) {

    val reaches: Map[Instance, Set[Instance]] =
      Fixpoint.reaches(found.view.mapValues(_.refs).toMap)

  }

  // The value of `reading` over the least fixed point of the system it reaches.
  private def solution(
      env: Env,
      self: Option[Instance],
      reading: Env => Either[String, Held],
      reached: Reached
  ): Either[String, Held] = {
    val key = (reached.found.keySet, env.isValue, env.observer, blank(env).cut, Estimates.mode)
    val (fixed, entries) = fixpoints
      .getOrElseUpdate(key, Estimates.recording(fixpoint(env, reached)))
    Estimates.replay(entries)
    for {
      (values, all) <- fixed
      read <- reading(env.copy(system = Some(values)))
    } yield read
      .copy(size = self.filter(reached.found.contains).fold(read.size)(values.value))
      .joined(all)
  }

  // The fixed points solved, each with what it logs: many rows reach one system. Its classes and
  // how each is read settle it, whichever row reaches it.
  private val fixpoints = scala.collection.mutable.Map.empty[Key, Solved]

  private type Key =
    (Set[Instance], Boolean, Option[Symbol], Set[(Instance, Instance)], Option[Estimates.Direction])

  private type Solved = (Either[String, (Values, List[Held])], List[Estimates.Entry])

  // The least fixed point of a system, and each of its equations read over it.
  private def fixpoint(
      env: Env,
      reached: Reached
  ): Either[String, (Values, List[Held])] = {
    val keys = ordered(reached.found.keys)
    for {
      nu <- lazily(reached.found, env)
      eqs = keys.map(k =>
        k -> ((values: Values) => settled(equation(env)(values)(k), NothingSize)(_.size))
      )
      values = Fixpoint.solve(eqs, blank(env), nu, reached.reaches)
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
    } yield values -> all.map(_._2)
  }

  // A system's empty values, as every reading of it starts.
  private def blank(like: Env): Values = Values(cut = like.system.fold(Set.empty)(_.cut))

  type Found = Either[String, Map[Instance, Held]]

  // A class's equation, read as the system's reading (`like`) is: for a value row (`isValue`) or a
  // definition's, for an observer or not.
  private def equation(like: Env)(values: Values)(k: Instance): Either[String, Held] = {
    val own = Some(values.copy(reader = Some(k)))
    expand(
      k.cls,
      k.arguments,
      Env(Map.empty, k.cls, isValue = like.isValue, observer = like.observer, system = own)
    )
  }

  // The classes a system reads from what `root` reads.
  def discover(like: Env, root: Held, found: Map[Instance, Held] = Map.empty): Found =
    ordered(root.refs).foldLeftM(found)((sofar, k) => discovered(like)(k, sofar))

  // The classes a system reads from `k` on, each with its equation read over empty values. A class
  // read with ever new type arguments (`N[A](n: Option[N[(A, A)]])`) would not end: one read with
  // more argument lists than `Equations.Instantiations` is refused, whatever order meets them.
  private def discovered(like: Env)(k: Instance, found: Map[Instance, Held]): Found =
    if (found.contains(k)) Right(found)
    else if (found.keys.count(_.cls == k.cls) >= Equations.Instantiations)
      Left(s"a class a system reads with ever new type arguments: ${k.cls.displayFullName}")
    else
      equation(like)(blank(like))(k)
        .flatMap(held => discover(like, held, found.updated(k, held)))

  // What the ν completion reads of a system (`Fixpoint.Lazy`): each concrete class's and enum's
  // constructors and a family's subtypes.
  private def lazily(
      found: Map[Instance, Held],
      like: Env
  ): Either[String, Fixpoint.Lazy[Instance, Values]] =
    Traversals.sequence(found.keys.toList.map(k => constructors(k, like).map(k -> _))).map {
      owned =>
        val arms = owned.collect { case (k, Some(arms)) => k -> arms }.toMap
        Fixpoint.Lazy(
          // A class its equation reads as one value continues no cycle there.
          arms = arms.map((k, fields) =>
            k -> fields.map(arm(found.keySet.filterNot(to => blank(like).cut(k -> to))))
          ),
          parents = found.collect { case (k, held) if !arms.contains(k) => k -> held.refs.toList }
        )
    }

  // A class's constructors as the ν completion reads them: an enum's cases (a value case has no
  // field) or a concrete class's own; a family has none, nor a class its builders build.
  private def constructors(
      k: Instance,
      like: Env
  ): Either[String, Option[List[(List[Type], Env)]]] =
    World.tree(k.cls).flatMap { tree =>
      val inside = Env(
        k.cls.typeParams.zip(k.arguments).toMap,
        k.cls,
        observer = like.observer,
        system = Some(blank(like).copy(reader = Some(k)))
      )
      if (World.isEnumClass(k.cls))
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

  private def sized(types: List[Type], env: Env)(values: Values): Size = {
    val own = values.copy(reader = env.system.flatMap(_.reader))
    settled(each(types, env.copy(system = Some(own))), NothingSize)(Algebra.product(_).size)
  }

  private def names(tpe: Type, env: Env): Set[Instance] =
    settled(of(tpe, env), Set.empty[Instance])(_.refs)

}
