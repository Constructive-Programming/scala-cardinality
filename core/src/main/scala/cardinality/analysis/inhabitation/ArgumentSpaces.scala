package cardinality.analysis.inhabitation

import scala.collection.mutable

import cats.syntax.all.*

import Inhabitation.Shape
import NeutralSaturation.{Neutral, Path}
import Shape.*

/** The terms a context builds of a type a callable takes, in constructor form: a case commutes with
  * everything around it, so an argument of a sum type is one of its cases, never a case analysis. A
  * closed part is every value of its type, counted and not listed.
  */
private[inhabitation] object ArgumentSpaces {

  // Why an argument space is not enumerated.
  enum Refusal {
    case HigherOrder, Unbounded, Unenumerated
  }

  /** A term, and the closed types it holds every value of. */
  final case class Term(neutral: Neutral, every: List[Shape] = Nil)

  /** The terms of a type: the ones listed, or infinitely many. */
  enum Space {
    case Finite(terms: List[Term])
    case Infinite

    def isEmpty: Boolean = this == Space.Empty

    def map(f: Term => Term): Space = this match {
      case Finite(terms) => Finite(terms.map(f))
      case Infinite      => Infinite
    }

  }

  object Space {
    val Empty: Space = Finite(Nil)
    def one(neutral: Neutral, every: Shape*): Space = Finite(List(Term(neutral, every.toList)))
  }

  type Read = Either[Refusal, Space]

  // No tuple where a part has no term, whatever the others are.
  private def product(parts: List[Read]): Read =
    if (parts.contains(Right(Space.Empty))) Right(Space.Empty)
    else
      parts.sequence.map { spaces =>
        spaces
          .traverse {
            case Space.Finite(terms) => Some(terms)
            case Space.Infinite      => None
          }
          .fold(Space.Infinite)(listed =>
            Space.Finite(
              listed.sequence
                .map(terms => Term(Neutral.Tuple(terms.map(_.neutral)), terms.flatMap(_.every)))
            )
          )
      }

  // Infinitely many where a part has as many, whatever the others are.
  private def union(parts: List[Read]): Read =
    if (parts.contains(Right(Space.Infinite))) Right(Space.Infinite)
    else
      parts.sequence.map(spaces =>
        Space.Finite(spaces.collect { case Space.Finite(terms) => terms }.flatten)
      )

  /** The terms the first-order `values` and the `producers` build; `built` tells the types built in
    * some way that is not listed, and `unprovable` the proofs with no value.
    */
  final class Terms(
      values: List[(List[String], Shape)],
      producers: List[Path],
      built: Shape => Boolean,
      unprovable: Shape => Boolean
  ) {
    private val known = mutable.Map.empty[Shape, Read]

    /** The tuples of arguments a path may be called with. */
    def arguments(path: Path): Read = tuples(path, Map.empty)

    private def tuples(path: Path, open: Map[Shape, Space]): Read =
      product(path.parameters.map(of(_, open)))

    // `open`: the types being read, and what each is taken to hold meanwhile.
    private def of(shape: Shape, open: Map[Shape, Space]): Read = shape match {
      case _ if ClosedSpaces.closed(shape) => closed(shape)
      case Product(fields)                 => product(fields.map(of(_, open)))
      case Sum(alternatives)               =>
        union(
          alternatives.zipWithIndex.map((part, index) =>
            of(part, open).map(
              _.map(term => term.copy(neutral = Neutral.Case(index, term.neutral)))
            )
          )
        )
      // The elements one term gives make a sequence of every length.
      case Repeated(element, end) =>
        of(element, open).flatMap(elements =>
          if (elements.isEmpty) of(end, open)
          else of(end, open).map(ends => if (ends.isEmpty) ends else Space.Infinite)
        )
      case map: Entries         => entries(map, open)
      case Singleton(id, _)     => Right(Space.one(Neutral.Constant(id)))
      case _: Atom | _: Applied =>
        open.get(shape).map(Right(_)).getOrElse(known.getOrElse(shape, atomic(shape, open)))
      case _: Function | _: Existential | _: Poly => Left(Refusal.HigherOrder)
      case proof: Evidence if unprovable(proof)   => Right(Space.Empty)
      case _                                      => Left(Refusal.Unenumerated)
    }

    // The empty map alone, or others, not listed: a callable is split at each argument, which
    // spends the state budget. Infinitely many are at most as many as they may be (`several`).
    private def entries(map: Entries, open: Map[Shape, Space]): Read =
      (of(map.key, open), of(map.value, open)).flatMapN((keys, values) =>
        if (keys.isEmpty || values.isEmpty)
          Right(if (map.filled) Space.Empty else Space.one(Neutral.Tuple(Nil)))
        else Either.cond(map.several, Space.Infinite, Refusal.Unenumerated)
      )

    private def closed(shape: Shape): Read =
      shape.space.toRight(Refusal.Unenumerated).map { size =>
        if (size.isZero) Space.Empty
        else if (size == Card.one) Space.one(Neutral.Every(shape))
        else Space.one(Neutral.Every(shape), shape)
      }

    // A type with a term that some producer takes to another term of it, itself through others or
    // not, has infinitely many. Only a reading made outside every other is final.
    private def atomic(shape: Shape, open: Map[Shape, Space]): Read = {
      val variables = values.collect { case (path, `shape`) => Term(Neutral.Variable(path)) }
      val into = producers.filter(_.output == shape)
      def applied(own: Space) = into.map(path =>
        tuples(path, open.updated(shape, own)).map(
          _.map(term => term.copy(neutral = Neutral.Call(path.callee, List(term.neutral))))
        )
      )
      val base = applied(Space.Empty)
      val inhabited = variables.nonEmpty || base.exists(_.exists(!_.isEmpty))
      val nests = inhabited && applied(Space.one(Neutral.Constant("<term>"))).zip(base).exists {
        case (Right(more), least) => !least.contains(more)
        case _                    => false
      }
      val found =
        if (nests) Right(Space.Infinite)
        else
          union(
            Right(Space.Finite(variables)) ::
              Option.when(built(shape))(Left(Refusal.Unenumerated)).toList ++ base
          )
      if (open.isEmpty) known.update(shape, found)
      found
    }

  }

}
