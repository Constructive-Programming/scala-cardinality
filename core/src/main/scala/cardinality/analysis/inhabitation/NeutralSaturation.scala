package cardinality.analysis.inhabitation

import scala.PartialFunction.cond

import cardinality.types.Graphs
import cats.syntax.all.*

import ArgumentSpaces.{Refusal, Space, Terms}
import Inhabitation.Shape
import Shape.*

/** Elimination of supplied callables with a sum, sequence or ground result (capabilities C10).
  *
  * A goal whose environment holds `p : P̄ → Σᵢ Yᵢ` may case on `p(t̄)` for any arguments `t̄` it
  * can build. In a pure, total calculus a case commutes with everything around it, and casing twice
  * on one scrutinee is redundant (β and η for sums), so every term equals one that cases on each
  * such neutral exactly once, as soon as its arguments exist — the saturation discipline of focused
  * proof search. The solver therefore adds every new neutral `p(t̄)` to the environment as a value
  * of its sum, once per argument tuple and path (an eliminated neutral leaves a marker), and its
  * split counts the branches independently; answering with `p(t̄)` itself is the η-case of that
  * split and needs no rule of its own. A ground result is a closed sum of literals, eliminated the
  * same way by the uniform closed split.
  *
  * The arguments are the terms in constructor form (`ArgumentSpaces`): variables, applications of
  * producers that are not eliminated themselves, and what is built from them. Distinct neutral
  * terms are distinct values for some supply of the free producers, so their branches combine
  * freely; an absurd branch is collapsed by the solver's per-node absurd rule, as for any split.
  *
  * Infinitely many arguments are one more closed value the callable is read at: `p` stands for a
  * function from ω indices to its result, a closed value over a closed result, and otherwise split
  * by the cases some of its calls take (`Family`), as a sequence is by its length.
  */
private[cardinality] object NeutralSaturation {

  /** One producer path of a supplied value: the value's path and the path's index among its own. */
  final case class Callee(value: List[String], index: Int)

  /** A neutral term, by structure: two distinct terms never share an identity, whatever the names
    * of the values they read. `Every` is each value of a closed type in turn, and `Family` the
    * infinitely many calls of a callable, with the values of a function's own that they may read.
    */
  enum Neutral {
    case Variable(path: List[String])
    case Constant(id: String)
    case Every(shape: Shape)
    case Tuple(parts: List[Neutral])
    case Case(index: Int, value: Neutral)
    case Call(callee: Callee, arguments: List[Neutral])
    case Family(callee: Callee, bound: Set[List[String]])
  }

  /** One producer path of a supplied callable: who it is, the name a reason gives it, its type. */
  final case class Path(callee: Callee, name: String, parameters: List[Shape], output: Shape)

  /** The neutrals a goal may eliminate and has not yet (each with its result), and why each
    * eliminable path that is not saturated here keeps a reason.
    */
  final case class Plan(neutrals: List[(Neutral, Shape)], refused: Map[Callee, String])

  object Plan {
    val empty: Plan = Plan(Nil, Map.empty)
  }

  /** A result the goal eliminates by cases: a nonempty sum, a sequence or a ground value. */
  def eliminable(output: Shape): Boolean = output match {
    case Sum(alternatives)                    => alternatives.nonEmpty
    case _: Ground | _: Repeated | _: Entries => true
    case _                                    => false
  }

  /** Whether a callable takes nothing and gives one value to split. */
  def isOneCall(shape: Shape): Boolean = cond(shape) {
    case Function(parameters, result) =>
      parameters.forall(_ == Product(Nil)) && eliminable(result)
  }

  // The reason an eliminable callable keeps where its arguments are higher-order or packages.
  private def opaque(output: Shape): String = output match {
    case _: Ground => "Elimination of an opaque callable's transparent ground result is unsupported"
    case _         => "Elimination of an opaque sum-producing callable is unsupported"
  }

  private def reason(refusal: Refusal, path: Path): String = refusal match {
    case Refusal.HigherOrder  => opaque(path.output)
    case Refusal.Unbounded    => s"sum elimination over an unbounded argument space: ${path.name}"
    case Refusal.Unenumerated =>
      s"sum elimination over an argument space not enumerated: ${path.name}"
  }

  /** The planning one goal does. `lowers` gives the structural types a goal of a type may also be
    * built as, and `polymorphic` whether a polymorphic input may build a type: neither is a neutral
    * this enumerates. `views` gives the types a value of a type may be read as, and `unprovable`
    * whether a proof has no value.
    */
  final class Planner(
      lowers: Shape => List[Shape],
      views: Shape => List[Shape],
      unprovable: Shape => Boolean,
      polymorphic: Shape => Boolean
  ) {

    /** Every neutral the first-order `values` and the callables' `paths` make available that is not
      * among the ones `cased` on already, and the refusals.
      */
    def plan(
        values: List[(List[String], Shape)],
        supplied: List[Path],
        cased: Set[Neutral]
    ): Plan = {
      val built = (shape: Shape) => lowers(shape).nonEmpty || polymorphic(shape)
      val paths = callable(values, supplied, built)
      val terms = new Terms(values, paths.filterNot(p => eliminable(p.output)), built, unprovable)
      val graph = new Graph(values, paths, views)
      val read = paths
        .filter(p => eliminable(p.output))
        .map(path => path -> fresh(path, terms, graph, cased))
      // A first call that may lead to more, of a callable whose cases lead back to its arguments.
      def leading(path: Path, calls: List[(Neutral, Shape)]) =
        calls.filter((call, _) => call.isInstanceOf[Neutral.Call] && graph.unbounded(path))
      val many =
        read.flatMap((path, calls) => calls.foldMap(leading(path, _))).sizeIs > MaxLeading
      val (refused, found) = read.partitionMap {
        case (path, Right(calls)) if !many || leading(path, calls).isEmpty => Right(calls)
        case (path, calls)                                                 =>
          Left(path.callee -> reason(calls.left.getOrElse(Refusal.Unbounded), path))
      }
      Plan(found.flatten, refused.toMap)
    }

    // A callable cased on infinitely often is done with, unless a function's own value gives it
    // arguments it had not. One whose cases lead back to its arguments is cased on once: where that
    // does not make its arguments infinitely many, the calls go on without end.
    private def fresh(
        path: Path,
        terms: Terms,
        graph: Graph,
        cased: Set[Neutral]
    ): Either[Refusal, List[(Neutral, Shape)]] = {
      val family = Neutral.Family(path.callee, graph.bound(path))
      def before(known: Neutral) = cond(known) {
        case Neutral.Call(path.callee, _) => true
      }
      if (cased(family)) Right(Nil)
      else if (cased.exists(cond(_) { case Neutral.Family(path.callee, _) => true }))
        Left(Refusal.Unbounded)
      else
        calls(path, family, terms.arguments(path))
          .map(_.filterNot((call, _) => cased(call)))
          .filterOrElse(
            calls =>
              calls.isEmpty || !graph.unbounded(path) || !cased.exists(before) ||
                calls.exists(_._1 == family),
            Refusal.Unbounded
          )
    }

  }

  private val MaxCalls = 4

  // More such first calls at once are not split: each doubles the contexts, at the least.
  private val MaxLeading = 2

  // The calls of a path at each of its arguments. A closed result is a closed value for each choice
  // of the closed parts of the arguments; an open one is a call for each value of them.
  private def calls(
      path: Path,
      family: Neutral,
      arguments: Either[Refusal, Space]
  ): Either[Refusal, List[(Neutral, Shape)]] = {
    val closed = ClosedSpaces.closed(path.output)
    lazy val endless =
      if (closed) Right(List(family -> Function(List(Family.Endless), path.output)))
      else
        Either.cond(
          Family.of(path.output).all.sizeIs <= Family.MaxCases,
          List(family -> path.output),
          Refusal.Unenumerated
        )
    def call(argument: Neutral) = Neutral.Call(path.callee, List(argument))
    arguments.flatMap {
      case Space.Infinite                => endless
      case Space.Finite(terms) if closed =>
        Right(terms.map { term =>
          call(term.neutral) -> (if (term.every.isEmpty) path.output
                                 else Function(term.every, path.output))
        })
      case Space.Finite(terms) =>
        val sizes = terms.map(term => ClosedSpaces.space(Product(term.every)))
        if (sizes.exists(_.hasInfinite)) endless
        else
          terms.zip(sizes).flatTraverse { (term, size) =>
            (1 to MaxCalls)
              .find(Card.exact(_) == size)
              .toRight(Refusal.Unenumerated)
              .map(count =>
                List.tabulate(count)(i => call(Neutral.Case(i, term.neutral)) -> path.output)
              )
          }
    }
  }

  // The paths whose arguments may exist: a path that needs an atom nothing here builds is never
  // applied, so it leads nowhere. A goal that supplies the atom plans anew.
  private def callable(
      values: List[(List[String], Shape)],
      paths: List[Path],
      built: Shape => Boolean
  ): List[Path] = {
    def among(known: Set[String]) =
      paths.filter(
        _.parameters
          .flatMap(Shape.dataAtoms.get(_).getOrElse(Nil))
          .forall(atom => known(atom.id) || built(atom))
      )
    among(Graphs.fixpoint(values.flatMap(_._2.free).toSet) { known =>
      known ++ among(known).flatMap(_.output.free)
    })
  }

  // Which first-order types a path's arguments lead to: its result, or what an eliminated result's
  // cases bind; a callable it returns or binds leads to its own result.
  final private class Graph(
      values: List[(List[String], Shape)],
      paths: List[Path],
      views: Shape => List[Shape]
  ) {

    private val leads = Graphs
      .fromEdges(paths.flatMap { path =>
        val targets = results(path.output)
        path.parameters.flatMap(reached).flatMap(source => targets.map(source -> _))
      })
      .withDefaultValue(Set.empty)

    // A path is unbounded when what its cases bind leads back to its own argument types.
    def unbounded(path: Path): Boolean = feeds(path.output, path)

    // The values a function the goal builds binds that lead to the path's arguments.
    def bound(path: Path): Set[List[String]] =
      (values ++ paths.map(p => p.callee.value -> p.output)).collect {
        case (value @ ("bound" :: _), shape) if feeds(shape, path) => value
      }.toSet

    private def feeds(shape: Shape, path: Path): Boolean =
      Graphs.reachable(leads, results(shape).toSet).exists(path.parameters.flatMap(reached).toSet)

    private def results(shape: Shape): List[Shape] = reached(shape).flatMap(views)

    private def reached(shape: Shape): List[Shape] = shape match {
      case _: Atom | _: Applied                           => List(shape)
      case Function(_, result)                            => reached(result)
      case Existential(_, body)                           => reached(body)
      case _: Product | _: Sum | _: Repeated | _: Entries => Shape.children(shape).flatMap(reached)
      case _                                              => Nil
    }

  }

}
