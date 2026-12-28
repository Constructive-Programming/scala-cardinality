package cardinality.analysis.inhabitation

import scala.PartialFunction.{cond, condOpt}

import cardinality.types.Graphs
import dev.constructive.eo.optics.Plated

import GoalSolver.{producerPaths, Producer, Recorded, Value}
import Inhabitation.{Binder, Head, Shape}
import MappingMembers.{marked, Mapped}
import Shape.*

/** The laws of a monad, or of an applicative (capabilities PB7), assumed of the members a context
  * gives for a rigid constructor `F` (register D57).
  *
  * By the monad laws a value of `F` is `pure` of a value, or a source run first, what it gives
  * bound for the rest. By the applicative laws the rest runs without reading it. The other members
  * both have by definition (`map2`, `flatten`) are recognized by type and add nothing.
  *
  * A source may run again and again, so a goal with one is built in no way or in infinitely many.
  * Each type is then bound once: more values of it change no goal from unbuilt to built, nor from
  * finitely to infinitely many terms.
  */
final private[inhabitation] case class Sequencing(head: String, binds: Boolean) {

  /** Whether the laws define the member from the others. */
  def defines(value: Value): Boolean =
    laws.exists(_.shape == value.typed) || Sequencing.inside(head, value.typed)

  private lazy val laws = Sequencing.members(head).filter(binds || !_.binds)

  def isPure(value: Value): Boolean = value.typed == Sequencing.pure(head)

  /** A member `∀A. P → F[A]`, `A` nowhere in `P` (`raiseError`, `empty`), as the source it is, one
    * that gives nothing: by naturality its value at `A` is that at the empty type, mapped.
    */
  def ended(shape: Shape): Shape = shape match {
    case Poly(List(binder), body) =>
      Shape.uncurried.get(body) match {
        case (parameters, Applied(Head.Rigid(`head`), List(Atom(binder.id))))
            if !parameters.exists(_.atoms(binder.id)) =>
          val source = rigid(head, List(Sum(Nil)))
          if (parameters.isEmpty) source else Function(parameters, source)
        case _ => shape
      }
    case _ => shape
  }

  /** The action: a source, then what its value is mapped to. */
  val run: Value = Value(
    List(Mapped, head, if (binds) Sequencing.Bind else Sequencing.Zip),
    Poly(
      Sequencing.binders,
      Function(
        List(rigid(marked(head), List(Sequencing.a)), Function(List(Sequencing.a), Sequencing.b)),
        rigid(head, List(Sequencing.b))
      )
    ),
    GoalSolver.Reading.Read
  )

  def runs(value: Value): Boolean = Sequencing.mode(value).contains(head)

  /** Whether a member gives values of the constructor, and does not only read them. */
  def gives(value: Value): Boolean = value.shape match {
    case Poly(_, body) => producerPaths(body).forall(path => Shape.mentions(path.output, Set(head)))
    case _             => false
  }

  /** The estimate that leaves a member out. */
  def absent(value: Value): String = {
    val name = condOpt(value.shape) { case Poly(binder :: _, _) => s": ${binder.member}" }
    s"a guess, ${Sequencing.Lawless} read as absent${name.getOrElse("")}"
  }

}

private[inhabitation] object Sequencing {

  val Lawless = "a member the laws of its monad or applicative do not define"

  val Unsettled =
    "a source run again and again beside a call or a sequence of infinitely many values"

  private val Bind = "bind"
  private val Zip = "zip"
  private val Lift = "pure"

  private val binders = List("source", "result").map(Binder("run", _))
  private val List(a, b) = binders.map(binder => Atom(binder.id)): @unchecked
  // A member's own binders, numbered as they are met.
  private val List(x, y, z) = List.tabulate(3)(n => Atom(n.toString)): @unchecked

  // A member the laws define: whether only a monad has it, whether it maps beside a `pure`, and
  // whether the others can be built from it, so that a context that has it has the laws.
  final private case class Defined(
      shape: Shape,
      binds: Boolean = false,
      maps: Boolean = false,
      tells: Boolean = true
  )

  private def pure(head: String): Shape = Function(List(x), rigid(head, List(x)))

  /** Whether a member is `void`, `F[X] → F[Unit]`: beside a mapping, the map to the unit. */
  def voids(head: String, value: Value): Boolean =
    value.typed == Function(List(rigid(head, List(x))), unit(head))

  private def unit(head: String): Shape =
    rigid(head, List(Applied(Head.Nominal("scala.Unit"), Nil)))

  // Whether a member is `map2` inside the data its second source and its result are in, as cats'
  // `map2Eval` is inside an `Eval`.
  private def inside(head: String, typed: Shape): Boolean = {
    val held = rigid(head, List(y))
    // What the data can be mapped at without another capability: nothing under a constructor.
    def carries(data: Shape): Boolean = data match {
      case `held`                       => true
      case Product(parts)               => parts.forall(carries)
      case Sum(cases)                   => cases.forall(carries)
      case Function(parameters, result) => !parameters.exists(_.atoms("1")) && carries(result)
      case other                        => !other.atoms("1")
    }
    cond(typed) {
      case Function(List(source, data, Function(List(`x`, `y`), `z`)), out) =>
        source == rigid(head, List(x)) && data.atoms("1") && carries(data) &&
        out == ExistentialInputs.mapAtoms(data)(atom => if (atom == y) z else atom)
    }
  }

  private def members(head: String): List[Defined] = {
    def f(key: Shape) = rigid(head, List(key))
    def nominal(name: String)(keys: Shape*) = Applied(Head.Nominal(s"scala.$name"), keys.toList)
    val pair = nominal("Tuple2")(x, y)
    val next = Function(List(x), f(y))
    val flag = Sum(List(Product(Nil), Product(Nil)))
    def member(in: Shape*)(out: Shape) = Defined(Function(in.toList, out))
    List(
      member(f(x), f(y))(f(pair)),
      member(f(nominal("Function1")(x, y)), f(x))(f(y)).copy(maps = true),
      member(f(x), f(y), Function(List(x, y), z))(f(z)).copy(maps = true),
      member(f(nominal("Function2")(x, y, z)), f(x), f(y))(f(z)).copy(maps = true),
      member(f(x), next)(f(y)).copy(binds = true, maps = true),
      member(f(x), next)(f(pair)).copy(binds = true),
      member(f(f(x)))(f(x)).copy(binds = true),
      // `productL`, `productR` and `flatTap` lose what one source gives; `void`; `ifA` and `ifM`;
      // `whenA` and `unlessA`.
      member(f(x), f(y))(f(x)).copy(tells = false),
      member(f(x), f(y))(f(y)).copy(tells = false),
      member(f(x), next)(f(x)).copy(binds = true, tells = false),
      member(f(x))(unit(head)).copy(tells = false),
      member(f(nominal("Boolean")()), f(x), f(x))(f(x)).copy(tells = false),
      member(flag, f(x))(unit(head)).copy(tells = false)
    )
  }

  /** A polymorphic member's type with its binders numbered as they are met. */
  def typed(shape: Shape): Shape = shape match {
    case Poly(binders, body) =>
      val (parameters, out) = Shape.uncurried.get(body)
      val type_ = Function(parameters, out)
      val own = binders.map(_.id).toSet
      val met = Plated.universe(type_).collect { case Atom(id) if own(id) => id }.distinct
      ExistentialInputs.mapAtoms(type_)(atom =>
        met.indexOf(atom.id) match {
          case -1 => atom
          case at => Atom(at.toString)
        }
      )
    case other => other
  }

  /** The constructor a member's laws are those of, where it is one of a monad or an applicative. */
  def head(value: Value): Option[String] = value.shape match {
    case Poly(_, body) =>
      condOpt(Shape.uncurried.get(body)._2) {
        case Applied(Head.Rigid(name), List(_))
            if members(name).exists(member => member.tells && member.shape == value.typed) =>
          name
      }
    case _ => None
  }

  // The constructor an action already read runs.
  private def mode(value: Value): Option[String] = condOpt(value.path) {
    case Mapped :: head :: (Bind | Zip) :: Nil => head
  }

  def lifted(value: Value): Value = value.copy(path = Mapped :: Lift :: value.path)

  /** Whether a mapped value is an action of these laws, or their `pure`. */
  def reads(value: Value): Boolean = lifts(value) || cond(value.path) {
    case _ :: _ :: (Bind | Zip) :: _ => true
  }

  def lifts(value: Value): Boolean = value.path.startsWith(List(Mapped, Lift))

  def binds(value: Value): Boolean = value.path.lift(2).contains(Bind)

  /** The laws a context has for `head`, where it can map too. */
  def of(env: List[Value], head: String, maps: Boolean): Option[Sequencing] = {
    val shapes = env.map(_.typed)
    val defined = members(head).filter(member => member.tells && shapes.contains(member.shape))
    val before = env.filter(mode(_).contains(head))
    val lifts = maps || shapes.contains(pure(head)) && defined.exists(_.maps)
    Option.when(before.nonEmpty || defined.nonEmpty && lifts)(
      Sequencing(head, defined.exists(_.binds) || before.exists(_.path.contains(Bind)))
    )
  }

}

/** The rules of a goal `F[Y]`: those that end its runs, those that run its sources and leave the
  * same goal with more values bound (`steps`), and one more run of each source (`again`).
  */
final private[inhabitation] case class Sequenced(
    leaves: List[Rule],
    steps: List[Rule],
    again: List[Int => Rule]
) {
  def rules: List[Rule] = leaves ++ steps
}

private[inhabitation] object Sequenced {

  /** The rules that count a goal, once it is known to be built. The goals its steps lead to differ
    * only in what is bound, so all are one equation: a run ends as any of them ends, or goes on.
    */
  def counted(nodes: Int => List[Rule], runs: Int => Option[Sequenced], absurd: Int => Boolean)(
      id: Int
  ): List[Rule] =
    runs(id).fold(nodes(id)) { _ =>
      def next(at: Int) =
        runs(at).fold(nodes(at).flatMap(_.children))(_.steps.flatMap(_.children.lastOption)).toSet
      val states = for {
        at <- Graphs.reachable(next, Set(id)).toList.sorted
        state <- runs(at) if !absurd(at)
      } yield nodes(at).diff(state.steps) ++ state.again.map(_(id))
      states.foldLeft(List.empty[Rule])((all, own) => all ++ own.diff(all))
    }

}

/** The rules of a goal `F[Y]` whose values a monad's or an applicative's laws sequence (PB7).
  * `standing` says whether a goal read before is built.
  */
final private[inhabitation] class SequencingRules(
    recorded: Recorded,
    goal: (List[Value], Shape) => Int,
    standing: Int => Standing
) {
  import PolymorphicMembers.Offer
  import recorded.{env, reads, target}

  // A source to run: its goal, the values its result is, and what it is mapped to.
  final private case class Source(at: Int, gives: List[Value], result: Shape) {
    val impossible: Boolean = gives.exists(_.shape == Sum(Nil))
  }

  def rules(offers: List[(Value, Offer)]): Sequenced = {
    val refused = offers.collect { case (_, Offer.Refused(reason)) => Rule(Nil, Some(reason)) }
    val pure = offers.collect {
      case (value, Offer.Instantiated(Producer(parameters, _), _)) if Sequencing.lifts(value) =>
        Rule(parameters.map(goal(env, _)))
    }
    val sources = offers.collect {
      case (
            run,
            Offer.Instantiated(Producer(List(source, Function(gives, result)), _), _)
          ) if Sequencing.reads(run) && !Sequencing.lifts(run) =>
        val values =
          gives.zipWithIndex.map((shape, at) => Value(List("run", s"$source", s"$at"), shape))
        Source(goal(env, source), values, result)
    }
    val unsettled = Option.when(
      sources.nonEmpty && (reads.shapes ++ sources.flatMap(_.gives.map(_.shape))).exists(unbounded)
    )(Rule(Nil, Some(Sequencing.Unsettled)))
    val leaves = refused ++ pure ++ unsettled
    if (offers.exists((value, _) => Sequencing.binds(value))) bound(sources, leaves)
    else zipped(sources, leaves)
  }

  // A monad's: the built sources all run, and the rest is the same goal with what they give. The
  // last run of one that gives something is mapped, and one that gives nothing is the last.
  private def bound(sources: List[Source], leaves: List[Rule]): Sequenced = {
    val (impossible, possible) = sources.partition(_.impossible)
    Sequenced(
      leaves ++ impossible.map(last => Rule(List(last.at))) ++
        possible.map(last => Rule(List(last.at, goal(env ++ last.gives, last.result)))),
      together(possible, _ => target),
      possible.map(again)
    )
  }

  // An applicative's: the built sources all run and are mapped, and any runs again.
  private def zipped(sources: List[Source], leaves: List[Rule]): Sequenced =
    Sequenced(
      leaves ++ together(sources, _.head.result),
      Nil,
      sources.map(again)
    )

  // One more run of a source: the rest is chosen for each value it gives.
  private def again(source: Source): Int => Rule = {
    val many =
      source.gives.exists(value => Shape.exists(value.shape) { case part if large(part) => true })
    rest => Rule(List(source.at, rest), exponent = if (many) Card.Omega else Card.one)
  }

  // A run of the sources built, all at once, and one of those with each that a goal still being read
  // may build, before the rest of the goal.
  private def together(sources: List[Source], rest: List[Source] => Shape): List[Rule] = {
    val found = sources.groupBy(source => standing(source.at))
    val built = found.getOrElse(Standing.Proved, Nil)
    val runs = List(built).filter(_.nonEmpty) ++
      found.getOrElse(Standing.Optimistic, Nil).map(_ :: built)
    runs.map(run => Rule(run.map(_.at) :+ goal(env ++ run.flatMap(_.gives), rest(run))))
  }

  // Whether more values of a type bound once could change the tier of a count: a sequence, or a call
  // of infinitely many values or of none.
  private def unbounded(shape: Shape): Boolean = {
    shape match {
      case _: Function | _: Poly =>
        val body = cond(shape) { case Poly(_, _) => true }
        val paths =
          if (body) Shape.children(shape).flatMap(producerPaths(_)) else producerPaths(shape)
        paths.map(_.output).exists {
          case _: Applied => false
          case output     =>
            Shape.exists(output) { case part if large(part) || part == Sum(Nil) => true }
        }
      case other => Shape.exists(other) { case _: Repeated => true }
    }
  }

  private def large(part: Shape): Boolean = cond(part) {
    case _: Repeated                           => true
    case closed if ClosedSpaces.closed(closed) => ClosedSpaces.space(closed).hasInfinite
  }

}
