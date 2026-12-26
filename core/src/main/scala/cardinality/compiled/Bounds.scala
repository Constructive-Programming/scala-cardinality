package cardinality.compiled

import cardinality.analysis.inhabitation.EvidenceAnalysis
import cardinality.analysis.inhabitation.Inhabitation.{Binding, Count, Shape}
import cardinality.analysis.resolution.{StuckProjections, TopTypes}
import cardinality.types.{Graphs, Traversals}
import dev.constructive.eo.optics.Plated
import tastyquery.Contexts.*
import tastyquery.Modifiers.OpenLevel
import tastyquery.Symbols.*
import tastyquery.Types.*

/** The bounds of a proper type parameter or abstract type member, read from its symbol (hkt R5): a
  * subtype bound is an ambient proof, never a value. `A <: U` is `A <:< U` and `A >: L` is
  * `L <:< A`; `A <: Any` and `A >: Nothing` say nothing, and `AnyRef` (`Object`), `Matchable` or
  * `AnyVal` above says nothing of the values. Only a bound that is another type parameter, a rigid
  * application (an endpoint) or a closed type is a proof; a trait or class of the module is closed
  * where its shape reads (a capability record's values are read through its members). A bound to a
  * structural type that is none of them needs coercion analysis: the model's refusal. A bound is
  * read only for a parameter the shapes mention, and for the parameters its bounds mention in turn.
  *
  * A bound that names its parameter again (`A <: Comparable[A]`) is no view the solver could read
  * to its end. To an open trait or abstract class it is the functions its members are, each taking
  * the value first (`(A, A) => Int`): any type with such functions is a type below it.
  *
  * A class bound (`Object`, `AnyVal`) admits no type unless every structural lower bound below it
  * is an instance of that class (`[A >: Flag <: AnyVal]`: Scala rejects every call, E057). Which
  * parameter lies below which is not read: where each structural lower bound is a subtype of every
  * class bound of the environment, the class bounds are no-ops (`[A >: Flag <: AnyRef]`), as
  * `Matchable` always is; otherwise the row is not read yet.
  */
final private[compiled] class Bounds(shapes: Shapes)(using Context) {
  import Unread.{Refused, Uncovered}

  /** The count of a method from `values` to `result` under the proofs of the bounds they mention,
    * refused where stuck projections of one parameter no single instantiation reduces.
    */
  def count(values: List[Binding], result: Shape, env: Shapes.Env): Either[Unread, Count] =
    for {
      proofs <- proofs(result :: values.map(_.shape), env)
      _ <- StuckProjections
        .refusal(result :: values.map(_.shape), proofs.map(_.shape))
        .map(Refused(_))
        .toLeft(())
    } yield Readings.count(values ++ proofs, result, shapes.values(env.site))

  /** The proofs of the bounds of the bounded proper parameters and abstract type members the shapes
    * mention, as values.
    */
  def proofs(mentioned: List[Shape], env: Shapes.Env): Either[Unread, List[Binding]] = {
    val bounded = env.binders.toList
      .flatMap {
        case (parameter: TypeParamSymbol, atom: Shape.Atom) =>
          Some((atom, (parameter.declaredBounds, parameter.name.toString)))
        case (member: TypeMemberSymbol, atom: Shape.Atom) =>
          Shapes.bounds(member).map(bounds => (atom, (bounds, member.name.toString)))
        case _ => None
      }
      .filter { case (_, (bounds, _)) => !Shapes.unbounded(bounds) }
      .toMap
    def atoms(shape: Shape): List[Shape.Atom] =
      Plated.universe(shape).collect { case atom: Shape.Atom if bounded.contains(atom) => atom }
    // Each parameter's proofs, read for the parameters mentioned and, in turn, for those their
    // bounds mention.
    def reach(
        pending: List[Shape.Atom],
        done: Map[Shape.Atom, List[Shape]]
    ): Either[Unread, Map[Shape.Atom, List[Shape]]] = pending match {
      case Nil                                 => Right(done)
      case atom :: rest if done.contains(atom) => reach(rest, done)
      case atom :: rest                        =>
        read(atom, bounded(atom)._1, bounded(atom)._2, env).flatMap(found =>
          reach(rest ++ found.flatMap(atoms), done + (atom -> found))
        )
    }
    reach(mentioned.flatMap(atoms), Map.empty).flatMap { found =>
      val proofs = found.toList.sortBy(_._1.id).flatMap(_._2)
      // An upper bound whose values hold its parameter again (`A <: P[A]`), directly or through
      // other upper bounds, describes a type by a fixpoint: of a final or sealed `P`, whether any
      // value exists is not read (`Bounds.opened`).
      val recursive = Graphs.cyclic(found.map {
        case (atom, proofs) =>
          atom.id -> proofs
            .collect {
              case Shape.Evidence(`atom`, bound, _) => EvidenceAnalysis.valueAtoms(bound)
            }
            .flatten
            .collect { case Shape.Atom(held) => held }
            .toSet
      })
      // A structural lower bound that is no instance of a class bound (the class doc).
      val classes = bounded.values.map(_._1).filter(Bounds.restricting).map(_.high)
      val lowerBesideClass = proofs.exists {
        case Shape.Evidence(lower, atom: Shape.Atom, _) if !EvidenceAnalysis.endpoint(lower) =>
          classes.exists(!bounded(atom)._1.low.isSubType(_))
        case _ => false
      }
      if (lowerBesideClass) Left(Uncovered("a structural lower bound beside a class bound"))
      else
        (if (recursive.isEmpty) Right(proofs)
         else Bounds.opened(proofs, recursive, mentioned)(bounded(_)._1))
          .map(_.zipWithIndex.map((proof, index) => Binding(s"<bound#$index>", proof)))
    }
  }

  /** The proofs of the bounds of a package's witness, a wildcard's or an abstract type member's,
    * held beside each of the package's values.
    */
  def witness(atom: Shape, bounds: TypeBounds, env: Shapes.Env): Either[Unread, List[Shape]] =
    if (Bounds.restricting(bounds) && !bounds.low.isSubType(bounds.high))
      Left(Uncovered("a structural lower bound beside a class bound"))
    else read(atom, bounds, "?", env)

  // A parameter's proofs.
  private def read(
      atom: Shape,
      bounds: TypeBounds,
      name: String,
      env: Shapes.Env
  ): Either[Unread, List[Shape]] = {
    val upper =
      Option.when(!bounds.high.isSameType(defn.AnyType) && Bounds.classBound(bounds).isEmpty)(
        structural(bounds.high, name, env).map(Shape.Evidence(atom, _, false))
      )
    val lower = Option.when(!bounds.low.isSameType(defn.NothingType))(
      structural(bounds.low, name, env).map(Shape.Evidence(_, atom, false))
    )
    Traversals.sequence(upper.toList ++ lower.toList)
  }

  // A bound's shape where it is a proof. A top inside a bound is read by the place the bound puts
  // it, which a proof does not carry: not read yet.
  private def structural(
      bound: Type,
      name: String,
      env: Shapes.Env
  ): Either[Unread, Shape] =
    shapes.of(bound, env).flatMap {
      case shape if TopTypes.holds(shape) =>
        Left(Uncovered(s"a bound that holds a top type: $name"))
      case shape if EvidenceAnalysis.endpoint(shape) || EvidenceAnalysis.closed(shape) =>
        Right(shape)
      case _ =>
        Left(Refused(s"bound to a structural type requires coercion analysis: $name"))
    }

}

private object Bounds {

  // The upper bounds that say nothing of the values (`AnyRef` is an alias of `Object`).
  private val ClassBounds = Set("java.lang.Object", "scala.Matchable", "scala.AnyVal")

  /** The class of an upper bound that says nothing of the values. */
  private def classBound(bounds: TypeBounds)(using Context): Option[Symbol] =
    bounds.high.dealias match {
      case ref: TypeRef => ref.optSymbol.filter(s => ClassBounds(s.displayFullName))
      case _            => None
    }

  /** The proofs of a clause whose parameters `recursive` have bounds that lead back to them, each
    * structural one of those read as what it gives (`members`). Refused where one is not open,
    * beside a structural lower bound, whose values the program knows, and where the signature asks
    * for a proof, which the functions are not.
    */
  private def opened(proofs: List[Shape], recursive: Set[String], mentioned: List[Shape])(
      bounds: Shape.Atom => TypeBounds
  )(using Context): Either[Unread, List[Shape]] = {
    val read = proofs.map {
      case Shape.Evidence(atom: Shape.Atom, bound, _)
          if recursive(atom.id) && !EvidenceAnalysis.endpoint(bound) =>
        Option.when(open(bounds(atom)))(members(atom, bound))
      case proof @ Shape.Evidence(lower, _, _) =>
        Option.when(EvidenceAnalysis.endpoint(lower))(List(proof))
      case proof => Some(List(proof))
    }
    Traversals
      .defined(read)
      .filterNot(_ => mentioned.exists(_.holdsEvidence))
      .map(_.flatten)
      .toRight(
        Unread.Refused(s"recursive bound not read: ${recursive.toList.sorted.mkString(", ")}")
      )
  }

  // Whether an upper bound is a trait or an abstract class anything may extend: a type below it is
  // any type with functions to what its members give. A type below a final or a sealed class has
  // values of that class alone, or none.
  private def open(bounds: TypeBounds)(using Context): Boolean =
    World
      .classNamed(bounds.high)
      .exists(c => (c.isTrait || c.isAbstractClass) && c.openLevel != OpenLevel.Sealed)

  // What the values of an atom give through a bound, each a function of the value.
  private def members(atom: Shape, bound: Shape): List[Shape] = bound match {
    case Shape.Product(parts)               => parts.flatMap(members(atom, _))
    case Shape.Function(parameters, result) => List(Shape.Function(atom :: parameters, result))
    case value                              => List(Shape.Function(List(atom), value))
  }

  /** Whether the upper bound is a class not every type is an instance of: `Object` or `AnyVal`
    * (every class is `Matchable`).
    */
  private def restricting(bounds: TypeBounds)(using Context): Boolean =
    classBound(bounds).exists(_ != defn.MatchableClass)

}
