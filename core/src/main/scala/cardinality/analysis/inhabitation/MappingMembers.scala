package cardinality.analysis.inhabitation

import scala.PartialFunction.cond

import cardinality.analysis.Estimates
import cardinality.types.Traversals

import GoalSolver.{producerPaths, Producer, Reading, Value}
import Inhabitation.{Binder, Head, Shape}
import Shape.*

/** Members with the type of `map` (capabilities PB6): `∀X Y. F[X] → (X → Y) → F[Y]`, or
  * `contramap`, `dimap`, `bimap` and the like, each moving some arguments of a rigid constructor by
  * a function.
  *
  * Assumed lawful (register D56): mapped by the identity, a value is itself. Parametricity then
  * gives the rest. All such members of one constructor are one action, `map(map(e)(h))(k)` is
  * `map(e)(k ∘ h)`, and a member that takes `F[X]` and is natural in `X` gives of `map(e)(h)` what
  * it gives of `e`. So a value the context builds is one some other member or value gives, a
  * source, mapped once: sources get a constructor of their own (`marked`), the action goes from it
  * to `F`, and nothing takes a mapped value again. Where a member is not natural, the context is
  * left as it is, and the member that may call the other without end keeps its reason (PB5).
  */
private[inhabitation] object MappingMembers {

  // The arguments of a constructor an action moves, each covariantly or not.
  private type Action = Map[Int, Boolean]

  // The arguments a member's functions move, each forwards, backwards or both.
  private type Ways = Map[Int, Set[Boolean]]

  // How a member reads beside an action: its type with its sources marked, whether it takes a
  // source at a type of its own binders, and whether it gives a value at any type (`pure`).
  final private case class Member(shape: Shape, takes: Boolean = false, gives: Boolean = false)

  val Mapped = "mapped"

  def marked(head: String): String = s"$head$Mark"

  /** Whether a type is that of a source: only the context gives a value of it. */
  def isSource(shape: Shape): Boolean = cond(shape) {
    case Applied(Head.Rigid(head), _) =>
      head.endsWith(Mark)
  }

  private val Mark = "°"

  /** The context with the sources of each constructor it maps marked, one it traverses read first
    * (`Traversing`). A context marked before that a later value fits no longer is refused.
    */
  def read(all: List[Value], values: Shape => Option[Shape]): List[Value] = {
    val env = Traversing.read(all, values)
    val folds = env.flatMap(Folding.of)
    (env.flatMap(actionOf) ++ folds)
      .map(_._1)
      .appendedAll(env.flatMap(_.lawful))
      .distinct
      .foldLeft(env)(acting(_, _, values))
  }

  /** Whether a member maps `head` forwards, or gives the units in place of what it holds. */
  def maps(head: String, value: Value): Boolean =
    actionOf(value).exists((of, ways) => of == head && ways.get(0).exists(_(true))) ||
      Sequencing.voids(head, value)

  // One value's action: its constructor, and the arguments it moves.
  private def actionOf(value: Value): Option[(String, Ways)] =
    value.shape match {
      case Poly(binders, body) if value.reading != Reading.Spent =>
        producerPaths(body) match {
          case List(producer) => action(binders.map(_.id).toSet, producer)
          case _              => None
        }
      case _ => None
    }

  private def action(bound: Set[String], producer: Producer): Option[(String, Ways)] = {
    val (sources, arrows) = producer.parameters.partitionMap {
      case source: Applied => Left(source)
      case other           => Right(other)
    }
    (sources, producer.output) match {
      case (List(Applied(Head.Rigid(from), before)), Applied(Head.Rigid(to), after))
          if from == to || from == marked(to) =>
        moved(bound, before.zip(after), arrows).map(to -> _)
      case _ => None
    }
  }

  // The arguments the arrows move, where each goes from one binder to another met nowhere else.
  private def moved(
      bound: Set[String],
      keys: List[(Shape, Shape)],
      arrows: List[Shape]
  ): Option[Ways] = {
    val ends = keys.flatMap((x, y) => List(x, y))
    def once(key: Shape) = cond(key) {
      case Atom(id) =>
        bound(id) && ends.count(_.atoms(id)) == 1
    }
    val ways = keys.zipWithIndex.collect {
      case ((x, y), at) if x != y =>
        val both = List(true -> Function(List(x), y), false -> Function(List(y), x))
        Option.when(once(x) && once(y))(
          at -> both.filter((_, arrow) => arrows.contains(arrow)).map(_._1).toSet
        )
    }
    Traversals
      .defined(ways)
      .filter(ways => ways.nonEmpty && ways.forall(_._2.nonEmpty))
      .filter(_.map(_._2.size).sum == arrows.size)
      .map(_.toMap)
  }

  private def acting(
      env: List[Value],
      head: String,
      values: Shape => Option[Shape]
  ): List[Value] = {
    val (maps, ways) = env.flatMap(v => actionOf(v).filter(_._1 == head).map(v -> _._2)).unzip
    val single = ways.flatten.collect { case (at, way) if way.sizeIs == 1 => at -> way.head }
    val action = single.toMap
    // Beside a `map`, an `imap` is that map: the way back adds nothing.
    val acts =
      maps.zip(ways).collect { case (map, way) if way.keySet.subsetOf(action.keySet) => map }
    val agree = single.distinct.sizeCompare(action.size) == 0
    val forwards = acts.nonEmpty && action == Map(0 -> true)
    // Beside a `map`, `void` is the map to the unit.
    val all = if (forwards) env.filterNot(Sequencing.voids(head, _)) else env
    Holds.of(head, all).flatMap(holding(all, head, _, acts)(values)).getOrElse {
      val own = Traversing.without(head, all)
      Sequencing
        .of(own, head, maps = forwards)
        .flatMap(sequenced(own, _, acts))
        .orElse(if (forwards || maps.isEmpty) folded(own, head, acts, values) else None)
        .orElse(
          Option
            .when(acts.nonEmpty && agree)(canonical(head, action, acts))
            .flatMap(mapped(own, new Members(head, action), acts, _))
        )
        .getOrElse(own)
    }
  }

  // The context of a monad or an applicative whose values a fold or a traversal reads (PB10): each
  // source is run, and tells what it holds.
  private def holding(env: List[Value], head: String, holds: Holds, acts: List[Value])(
      values: Shape => Option[Shape]
  ): Option[List[Value]] = for {
    laws <- Sequencing.of(env, head, maps = acts.nonEmpty || holds.refills)
    read <- sequenced(env, laws.copy(holds = Some(holds)), acts)
    told <- Traversals.defined(read.map(holds.of(head, values)))
  } yield read ++ told.flatten.filterNot(value => read.exists(_.path == value.path))

  // The context of a constructor it folds (PB9), and maps where `acts` do: each source is what it
  // holds, then itself.
  private def folded(
      env: List[Value],
      head: String,
      acts: List[Value],
      values: Shape => Option[Shape]
  ): Option[List[Value]] = {
    val folds = env.filter(Folding.of(_).exists(_._1 == head))
    // Sources marked before a fold joined them are not opened.
    val before = folds.exists(isMapped)
    Option
      .when(folds.nonEmpty && (before || !env.exists(v => holds(v.shape, marked(head)))))(
        folds.flatMap(Folding.of).map(_._2).max
      )
      .flatMap { least =>
        val action = if (acts.isEmpty) Map.empty[Int, Boolean] else Map(0 -> true)
        val reading = new Members(head, action, Some(Folding.contents(head, least, values)))
        mapped(env, reading, (folds ++ acts).distinct, Folding.action(head, least, acts.nonEmpty))
      }
  }

  // The context of a mapping alone, `act` in place of its members, where every other member fits.
  private def mapped(
      env: List[Value],
      reading: Members,
      acts: List[Value],
      act: Value
  ): Option[List[Value]] = {
    import reading.head
    val members = env.map(value =>
      if (settled(value) || acts.contains(value))
        Some(value -> Member(value.shape))
      else reading.member(value.shape).map(value -> _)
    )
    val natural = Traversals
      .defined(members)
      .filterNot(read => read.exists(_._2.takes) && read.exists(_._2.gives))
    // Estimate: once sources are marked, a member that does not fit is left out.
    val left = members.flatten.filterNot(_._2.gives)
    natural
      .orElse(Option.when(env.exists(v => holds(v.shape, marked(head))))(refused(left)))
      .map(_.flatMap {
        case (value, _) if acts.contains(value) => Option.when(value == acts.head)(act)
        case (value, member)                    => Some(value.copy(shape = member.shape))
      })
  }

  // The context of a monad or an applicative (PB7): one action, and `pure` apart. The members their
  // laws define from those add nothing. `None` where any other does not fit. Estimate: one that
  // gives values of the constructor is left out; once the context is read so, any is, or refused.
  private def sequenced(
      env: List[Value],
      laws: Sequencing,
      acts: List[Value]
  ): Option[List[Value]] = {
    val reading = new Members(laws.head, Map(0 -> true))
    val (read, others) = env
      .filterNot(value => acts.contains(value) || laws.covers(value))
      .partition(settled)
    val rest = others.map(value => value -> placed(laws, reading)(value))
    val absent = rest.collect { case (value, None) => value }
    val before = env.exists(laws.runs)
    val left = (before || absent.forall(laws.gives)) &&
      !absent.map(laws.absent).exists(Estimates.refuses)
    if (before && !left) throw new Inhabitation.Unsupported(Sequencing.Lawless)
    Option.when(left)(laws.run :: read ++ rest.flatMap(_._2).flatten.distinct)
  }

  private def placed(laws: Sequencing, reading: Members)(value: Value): Option[List[Value]] =
    if (laws.isPure(value)) Some(laws.lifted(value))
    else reading.whole(laws.ended(value.shape)).map(shape => List(value.copy(shape = shape)))

  private def holds(shape: Shape, head: String): Boolean = mentions(shape, Set(head))

  private def refused[A](left: => A): A =
    if (Estimates.refuses(s"a guess, $Unnatural read as absent"))
      throw new Inhabitation.Unsupported(Unnatural)
    else left

  /** The values that map, apart from the others. */
  def split(values: List[Value]): (List[Value], List[Value]) = values.partition(isMapped)

  // One a call was spent on, or an action read before.
  private def settled(value: Value): Boolean =
    value.reading == Reading.Spent || isMapped(value) || Traversing.refills(value.shape)

  private def isMapped(value: Value): Boolean = value.path.head == Mapped

  /** A source of `target` itself, where no value that maps to it can be applied. */
  def source(target: Shape): Option[Shape] = Option(target).collect {
    case Applied(Head.Rigid(head), keys) => rigid(marked(head), keys)
  }

  // Every action of the constructor at once, from its sources.
  private def canonical(head: String, action: Action, acts: List[Value]): Value =
    acts.head match {
      case act @ Value(Mapped :: _, _, _) if acts.sizeIs == 1 => act
      case Value(_, Poly(binders, body), _)                   =>
        val size = producerPaths(body).map(_.output).collectFirst {
          case Applied(_, args) =>
            args.size
        }
        val sides = List("from", "to").map(side =>
          List.tabulate(size.getOrElse(0))(at =>
            Binder(binders.head.member, if (action.contains(at)) s"$at:$side" else s"$at")
          )
        )
        val List(from, to) = sides.map(_.map(binder => Atom(binder.id))): @unchecked
        val arrows = action.toList.sorted.map((at, forwards) =>
          if (forwards) Function(List(from(at)), to(at)) else Function(List(to(at)), from(at))
        )
        Value(
          List(Mapped, head),
          Poly(
            sides.flatten.distinct,
            Function(rigid(marked(head), from) :: arrows, rigid(head, to))
          ),
          Reading.Read
        )
      case other => other
    }

  val Unnatural =
    "a member that takes a mapped value at a type it does not keep, beside one already mapped"

  /** The values of a context that hold sources of `head`, each read as `source` says. */
  sealed class Sides(val head: String, source: List[Shape] => Option[Shape]) {

    protected def held(shape: Shape): Boolean = mentions(shape, Set(head))

    /** A value the context gives, its sources read, or one a member takes, where a value built
      * does. A key names a type, so it is left as it is.
      */
    def side(fromContext: Boolean)(shape: Shape): Option[Shape] = {
      def all(kids: List[Shape])(way: Shape => Option[Shape]) = Traversals.defined(kids.map(way))
      shape match {
        case _ if !held(shape) || Traversing.refills(shape) => Some(shape)
        // A value it bounds has been read as the bound, whose members are in the context.
        case Evidence(_: Atom, _: Product | _: Poly, false) if fromContext => Some(shape)
        case Applied(Head.Rigid(`head`), keys) if fromContext              => source(keys)
        case Applied(Shape.Meet, _)                                        => None
        case _: Applied                                                    => Some(shape)
        case Function(parameters, result)                                  =>
          all(parameters)(side(!fromContext)).flatMap(in =>
            side(fromContext)(result).map(out => Function(in, out))
          )
        case _: Product | _: Sum | _: Repeated | _: Entries =>
          all(children(shape))(side(fromContext)).map(rebuild(shape, _)(identity))
        case Existential(witnesses, body) if fromContext =>
          side(fromContext)(body).map(Existential(witnesses, _))
        case _ => None
      }
    }

  }

  // The members of a context beside an action of `head`, its sources read as `opened` says.
  final private class Members(
      of: String,
      action: Action,
      opened: Option[List[Shape] => Option[Shape]] = None
  ) extends Sides(of, opened.getOrElse(keys => Some(rigid(marked(of), keys)))) {

    def member(shape: Shape): Option[Member] = shape match {
      case Poly(binders, body) if held(shape) =>
        producerPaths(body) match {
          case List(producer) => natural(binders, producer)
          case _              => None
        }
      case _ => side(true)(shape).map(Member(_))
    }

    /** A value of a monad's or an applicative's context: it takes and gives `head` at fixed types.
      */
    def whole(shape: Shape): Option[Shape] =
      if (cond(shape) { case _: Poly => held(shape) }) None else side(true)(shape)

    // A member's own binders: one a source is taken at stands elsewhere only where a function of
    // the action moves it (`foldMap`), or in what it gives, moved the same way.
    private def natural(binders: List[Binder], producer: Producer): Option[Member] = {
      val ids = binders.map(_.id).toSet
      def own(shape: Shape) = shape.atoms.exists(ids)
      val (sources, others) = producer.parameters.partition(p =>
        cond(p) { case Applied(Head.Rigid(`head`), keys) => keys.exists(own) }
      )
      def read(parameter: Shape) =
        if (sources.contains(parameter)) Some(rigid(marked(head), children(parameter)))
        // Where nothing maps them, a source in another's key is a type's name.
        else
          Option
            .when(action.isEmpty || !own(parameter) || !held(parameter))(parameter)
            .flatMap(side(false))
      for {
        taken <- takes(ids, sources)
        _ <- Option.when(taken.forall((id, way) => others.forall(moves(_, id, !way))))(())
        parameters <- Traversals.defined(producer.parameters.map(read))
        (out, gives) <- output(ids, taken, others, producer.output)
        if known(ids -- sources.flatMap(_.atoms), producer.output)
      } yield Member(
        Poly(binders, if (parameters.isEmpty) out else Function(parameters, out)),
        takes = parameters.exists(holds(_, marked(head))),
        gives = gives
      )
    }

    // What a value holds of a type no source is taken at, one of `fresh`, is not known.
    private def known(fresh: Set[String], out: Shape): Boolean =
      opened.isEmpty || !held(out) || !out.atoms.exists(fresh)

    // The binders the sources are taken at where the action moves them, each bare in one place.
    private def takes(ids: Set[String], sources: List[Shape]): Option[Map[String, Boolean]] = {
      val places = sources.flatMap(children(_).zipWithIndex)
      Traversals
        .defined(places.collect {
          case (key, at) if action.contains(at) =>
            Option(key).collect {
              case Atom(id) if ids(id) && places.count(_._1.atoms(id)) == 1 => id -> action(at)
            }
        })
        .map(_.toMap)
    }

    private def moves(shape: Shape, id: String, forwards: Boolean): Boolean =
      PolymorphicMembers.polarities(shape, id, true).exists(_.forall(_ == forwards))

    // What a member gives, and whether at any type.
    private def output(
        ids: Set[String],
        taken: Map[String, Boolean],
        others: List[Shape],
        out: Shape
    ): Option[(Shape, Boolean)] = out match {
      case Applied(Head.Rigid(`head`), keys)                   => applied(ids, taken, others, keys)
      case _ if held(out) && out.atoms.exists(ids)             => None
      case _ if taken.forall((id, way) => moves(out, id, way)) => side(true)(out).map(_ -> false)
      case _                                                   => None
    }

    // A source where its types are taken with one or no binder's, and a value at any type where
    // each argument the action moves is a binder it moves throughout.
    private def applied(
        ids: Set[String],
        taken: Map[String, Boolean],
        others: List[Shape],
        keys: List[Shape]
    ): Option[(Shape, Boolean)] = {
      val (moved, still) = keys.zipWithIndex.partition((_, at) => action.contains(at))
      val free = moved.flatMap(_._1.atoms).filter(ids)
      def sourced(key: Shape, at: Int) = key match {
        case Atom(id) if ids(id) => taken.get(id).contains(action(at))
        case _                   => !key.atoms.exists(ids)
      }
      def chosen(key: Shape, at: Int) = cond(key) {
        case Atom(id) if ids(id) && !taken.contains(id) => others.forall(moves(_, id, action(at)))
      }
      if (still.exists((key, _) => free.exists(key.atoms))) None
      else if (moved.forall(sourced)) side(true)(rigid(head, keys)).map(_ -> false)
      else
        Option.when(moved.forall(chosen) && free.distinct.sizeCompare(free) == 0)(
          rigid(head, keys) -> true
        )
    }

  }

}
