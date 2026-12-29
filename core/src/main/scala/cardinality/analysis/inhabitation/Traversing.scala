package cardinality.analysis.inhabitation

import scala.PartialFunction.{cond, condOpt}

import cardinality.analysis.Estimates
import dev.constructive.eo.optics.Plated

import GoalSolver.{Reading, Value}
import Inhabitation.{Binder, Head, Shape}
import Shape.*

/** The laws of a traversal (capabilities PB8), assumed of a member `∀G A B. F[A] → (A → G[B]) →
  * G[F[B]]`, `G` any applicative and `F` a rigid constructor (register D61).
  *
  * By them `F[A]` is a finite container (Jaskelioff and O'Connor, "A representation theorem for
  * second-order functionals"): `F[A] ≅ Σₙ Aⁿ × (∀B. Bⁿ → F[B])`, its elements in order and what
  * puts as many others in their places. So the member is read as that type, `traversal`, and each
  * value of `F` the context gives as the sequence it is, whose end is the way back (`refill`);
  * `Sequences` splits it by its length. What maps or folds `F` says nothing more.
  */
private[cardinality] object Traversing {

  val Met = "a value or a law beside a traversal of its constructor, not read with it"

  val Unbuilt = "a traversal is not built"

  private val Refill = "refill"

  /** A member's type, where it is a traversal: what it gives of an `F[A]`. */
  def of(binders: List[Binder], shape: Shape): Option[Shape] = {
    val own = binders.map(binder => binder.id -> binder).toMap
    val (parameters, output) = Shape.uncurried.get(shape)
    condOpt(output) {
      case Applied(Head.Rigid(g), List(Applied(Head.Rigid(f), List(b: Atom))))
          if own.contains(g) && own.contains(b.id) && !own.contains(f) =>
        for {
          a <- parameters.collectFirst {
            case Function(List(a: Atom), Applied(Head.Rigid(`g`), List(`b`)))
                if own.contains(a.id) && a != b =>
              a
          }
          rest = parameters.diff(List(Function(List(a), rigid(g, List(b))), rigid(f, List(a))))
          least <- condOpt(rest) { case List(Product(laws)) => applicative(g, laws) }.flatten
          if rest.sizeIs == parameters.size - 2
        } yield Poly(
          List(own(a.id), own(g)),
          Function(List(rigid(f, List(a))), contents(f, least)(a))
        )
    }.flatten
  }

  // The fewest elements a traversal by `g` may have, where its evidence is an applicative's and no
  // more: none with a `pure`, one without. Its `unit` is `pure(())`.
  private def applicative(g: String, laws: List[Shape]): Option[Int] = {
    val read = MappingMembers.read(
      laws.zipWithIndex.map((law, index) => Value(List("law", s"$index"), law)),
      _ => None
    )
    val unit = rigid(MappingMembers.marked(g), List(Applied(Head.Nominal("scala.Unit"), Nil)))
    val (known, others) = read.partition(Sequencing.reads)
    Option.when(
      known.exists(Sequencing.running(_).contains(Sequencing.Mode.Zip)) &&
        others.forall(value => Shape.uncurried.get(value.shape) == (Nil, unit))
    )(if (known.exists(Sequencing.lifts)) 0 else 1)
  }

  // The values of `f` over `element`: at least so many of them, then the way back.
  private[inhabitation] def contents(f: String, least: Int)(element: Shape): Shape = {
    val b = Binder(Refill, "B")
    val others = Repeated(Atom(b.id))
    val taken = if (least == 0) others else Product(List(Atom(b.id), others))
    Repeated(element, Poly(List(b), Function(List(taken), rigid(f, List(Atom(b.id))))))
  }

  /** What puts others in the place of a sequence's elements, by their number, and the fewest there
    * are, where that is its end.
    */
  def refill(end: Shape): Option[(Int, Int => Shape)] = condOpt(end) {
    case Poly(binders @ List(b @ Binder(Refill, _)), Function(List(taken), out)) =>
      val least = if (taken.isInstanceOf[Repeated]) 0 else 1
      least -> (n => Poly(binders, if (n == 0) out else Function(List.fill(n)(Atom(b.id)), out)))
  }

  /** Whether a value puts elements back in a constructor it traverses: it is no source. */
  def refills(shape: Shape): Boolean = cond(shape) { case Poly(List(Binder(Refill, _)), _) => true }

  // A traversal: its member, its constructor and the fewest elements.
  private def traversal(shape: Shape): Option[(Binder, String, Int)] = shape match {
    case Poly(List(_, g), Function(List(Applied(Head.Rigid(f), _)), Repeated(_, end))) =>
      refill(end).map((least, _) => (g, f, least))
    case _ => None
  }

  def is(shape: Shape): Boolean = traversal(shape).nonEmpty

  /** The fewest elements a value says a value of `f` has, where it traverses it. */
  def least(f: String, value: Value): Option[Int] =
    if (value.reading == Reading.Spent) None
    else traversal(value.shape).collect { case (_, `f`, least) => least }

  /** The context without the traversals of `f`. Estimate: they are left out. */
  def without(f: String, env: List[Value]): List[Value] = {
    val (own, others) = env.partition(least(f, _).nonEmpty)
    leave(own.flatMap(value => absent(value.shape)), Met)
    others
  }

  // The estimate that leaves a traversal out, where it is one.
  private def absent(shape: Shape): Option[String] = traversal(shape).map((g, _, _) =>
    PolymorphicMembers.absent(g.member.split('.').last, PolymorphicMembers.byResult(g))
  )

  /** A shape with each value of a constructor it traverses as what it holds, where there is one. */
  def opened(shape: Shape, values: Shape => Option[Shape]): Option[Shape] = {
    val parts = Plated.universe(shape)
    val least = parts.flatMap(traversal).map((_, f, least) => f -> least).toMap
    val folds = parts.map(part => Value(Nil, part)).flatMap(Folding.of).toMap
    Option.when(least.nonEmpty || folds.nonEmpty)(Plated.transform[Shape] {
      case source @ Applied(Head.Rigid(f), List(key)) if least.contains(f) =>
        held(key, values).fold(source)(contents(f, least(f)))
      case source @ Applied(Head.Rigid(f), keys) if folds.contains(f) =>
        Folding.contents(f, folds(f), values)(keys).getOrElse(source)
      case other => other
    }(shape))
  }

  /** The context with the values of each constructor it traverses read as what they hold; `values`
    * are those of a declared type's key.
    */
  private[inhabitation] def read(env: List[Value], values: Shape => Option[Shape]): List[Value] =
    env.flatMap(value => traversal(value.shape)).map(_._2).distinct.foldLeft(env) { (env, f) =>
      val (traversals, others) = env.partition(value => traversal(value.shape).exists(_._2 == f))
      // One that says there is an element says more.
      val own = traversals.sortBy(value => -traversal(value.shape).fold(0)(_._3))
      val least = own.flatMap(value => traversal(value.shape)).map(_._3).max
      val sides = new MappingMembers.Sides(
        f,
        keys =>
          condOpt(keys) { case List(key) => held(key, values).map(contents(f, least)) }.flatten
      )
      // The laws of a monad or an applicative read what it holds with them (`Holds`).
      if (own.forall(_.reading != Reading.Spent) && Sequencing.of(others, f, maps = true).nonEmpty)
        env
      else traversed(f, own, others)(sides)
    }

  // The context with the values of `f` read, its traversals (`own`) kept as a mark. Estimate: a
  // traversal beside a member that does not read so is left out; once the context is read so, that
  // member is, or the laws of a monad or an applicative.
  private def traversed(f: String, own: List[Value], others: List[Value])(
      sides: MappingMembers.Sides
  ): List[Value] = {
    val (unread, read) = others
      .filterNot(says(f, own.head))
      .partitionMap(value =>
        contained(value, sides).map(shape => value.copy(shape = shape)).toRight(value)
      )
    val maps = others.exists(MappingMembers.maps(f, _))
    val fits = unread.isEmpty && Sequencing.of(others, f, maps).isEmpty &&
      !others.exists(value => Shape.mentions(value.shape, Set(MappingMembers.marked(f))))
    val before = own.exists(_.reading == Reading.Spent)
    if (!fits) leave(if (before) List(s"a guess, $Met") else own.flatMap(v => absent(v.shape)), Met)
    if (fits || before) own.head.copy(reading = Reading.Spent) :: read else others
  }

  // Whether a traversal of `f` says all a member does: it maps, or it folds no fewer elements.
  private def says(f: String, own: Value)(value: Value): Boolean =
    MappingMembers.maps(f, value) || Folding
      .of(value)
      .exists((of, no) => traversal(own.shape).exists((_, _, least) => of == f && no <= least))

  private def contained(value: Value, sides: MappingMembers.Sides): Option[Shape] =
    value.shape match {
      case shape if value.reading == Reading.Spent || refills(shape) => Some(shape)
      case Poly(binders, body) => sides.side(true)(body).map(Poly(binders, _))
      case shape               => sides.side(true)(shape)
    }

  // Refuses, unless a row estimates each of `estimates`.
  private def leave(estimates: List[String], refusal: String): Unit =
    if (estimates.exists(Estimates.refuses)) throw new Inhabitation.Unsupported(refusal)

  /** What a goal builds. Estimate: a traversal is left out of its record. */
  def goal(target: Shape): Shape = absent(target).fold(target) { estimate =>
    leave(List(estimate), Unbuilt)
    Product(Nil)
  }

  /** What a value of a sequence always has: its end, and an element where it is never empty. */
  def needs(sequence: Repeated): List[Shape] =
    sequence.end :: refill(sequence.end).filter(_._1 > 0).map(_ => sequence.element).toList

  // The values of the type a key names.
  private[inhabitation] def held(key: Shape, values: Shape => Option[Shape]): Option[Shape] =
    if (Shape.declared(key)) values(key) else Some(key)

}
