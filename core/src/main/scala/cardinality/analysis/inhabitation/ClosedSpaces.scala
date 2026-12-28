package cardinality.analysis.inhabitation

import cardinality.analysis.resolution.{LiteralTypes, TopTypes}
import cardinality.capacity.{Coefficients, FinitePart, Size, Tier, Tiered, Tiers}
import dev.constructive.eo.optics.Plated

import Inhabitation.Shape
import Shape.*

/** Closed shapes hold no atom (a rigid application is one), evidence, existential or singleton
  * other than a literal type's. A closed value only yields closed values, each a literal the empty
  * environment builds, so eliminating one is a uniform split: one branch without the value, raised
  * to its value space. A literal type is one point, like `Unit` (its constant is a literal,
  * `1 => B` carries what `Unit => B` does), and a union of literals the sum of its constants.
  * Products multiply, sums add, a function space is its codomain raised to its domain, a sequence
  * is ω, 1 if its element is empty and ε₀ if it is infinite (`sequences`). Infinite operands follow
  * `Card`'s four tiers, nothing rounded: a finite base over an infinite exponent is a factor ω for
  * each ω of it (`Tiered.pow`: `2^ω` is ω, `2^(ω + ω)` is ωⁿ, `2^(ω·ω)` is ε₀), and an infinite
  * base over an infinite exponent is ε₀ (`ω → ω`).
  */
private[cardinality] object ClosedSpaces {

  def closed(shape: Shape): Boolean =
    !shape.kinds.exists(Open) && !(shape.kinds(classOf[Singleton]) && Shape.exists(shape) {
      case Singleton(id, None) => !LiteralTypes.literal(id)
      case other               => other.isInstanceOf[Singleton]
    })

  private val Atomic: Set[Class[?]] = Set(classOf[Atom], classOf[Applied], classOf[Constructor])
  private val Open = Atomic ++ Set(classOf[Evidence], classOf[Existential], classOf[Poly])

  private val Choice: Set[Class[?]] =
    Set(classOf[Ground], classOf[Sum], classOf[Function], classOf[Repeated], classOf[Entries])

  /** The method-side value space of a closed shape. Callers test `closed` first: an open shape has
    * no value space, only a choice of supplied values.
    */
  def space(shape: Shape): Card = exact.get(shape)

  /** A closed shape's value space, or why its arithmetic exceeds what is computed. */
  def counted(shape: Shape): Either[String, Card] = Natural.attempt(space(shape))

  /** A shape's value space, when it is closed and its arithmetic is computed (`Shape.space`). */
  def count(shape: Shape): Option[Card] =
    Option.when(closed(shape))(counted(shape).toOption).flatten

  /** The size algebra's reading of a closed shape — the tier the stored-value estimate gives the
    * same type when it can read it, finite counts as the capacities it keeps (`count` is exact);
    * `ω^ω` is `ε₀` in both. Used only where the estimate could not read the position itself.
    */
  def estimate(shape: Shape): Size = sized(shape, _ => None)

  /** `estimate` with some ground types' sizes given by name. */
  def sized(shape: Shape, sizes: String => Option[Size]): Size =
    reading[FinitePart](ground => sizes(ground.name).getOrElse(Card.size(ground.size))).get(shape)

  /** The value space of a shape whose only open nodes are singleton types, each a stable path's one
    * value; None for any other open shape. A constructor position read on the method side alone
    * (one holding a top type) is such a value space.
    */
  def pointed(shape: Shape): Option[Shape] = {
    val read = Plated.transform[Shape] {
      case literal @ Singleton(id, None) if LiteralTypes.literal(id) => literal
      case _: Singleton                                              => Product(Nil)
      case other                                                     => other
    }(shape)
    Option.when(closed(read))(read)
  }

  /** A shape with each value the caller supplies, an atom or an application of one, as one value.
    */
  def alone(shape: Shape): Shape = shape match {
    case _: Atom | _: Applied => Product(Nil)
    case other                => Shape.descend(other)(alone)
  }

  /** Atoms beside ground values: neither a value space nor a choice of supplied values. */
  def mixed(shape: Shape): Boolean =
    !closed(shape) && shape.kinds(classOf[Ground]) && shape.kinds.exists(Atomic)

  /** No atom, but a singleton, evidence or existential beside a node with a choice of values: a
    * value space this algebra does not read, whose functions differ from its values.
    */
  def valued(shape: Shape): Boolean =
    !closed(shape) && !shape.kinds.exists(Atomic) && shape.kinds.exists(Choice)

  /** The sequences of values of a space before an `end`, `Σₙ Xⁿ·end`: the end alone where the space
    * is empty, one unit of the tier above the end's where it is finite, ω for a finite end, and ε₀
    * where it is not, the degree growing with the length.
    */
  def sequences[C: Coefficients](element: Tiered[C], end: Tiered[C]): Tiered[C] =
    if (element.isZero || end.isZero) end
    else Tiers.unit(if (element.hasInfinite) Tier.Epsilon else Tiers.above(end.top))

  // The two readings share one structure — products multiply, sums add, a function space is its
  // codomain raised to its domain, a sequence the sum of its lengths' — and differ only in
  // algebra and in how a ground leaf enters it; the constructor reading compares them, so they must
  // not drift apart.
  private def reading[C: Coefficients](ground: Ground => Tiered[C]) =
    Shape.cata[Tiered[C]] { (node, kids) =>
      def one = Tiers.one[C]
      def product(factors: Iterable[Tiered[C]]) = factors.foldLeft(one)(_ * _)
      node match {
        case leaf: Ground                                    => ground(leaf)
        case Singleton(id, None) if LiteralTypes.literal(id) => one
        case Product(_)                                      => product(kids)
        case Sum(_)                                          => kids.foldLeft(Tiers.zero[C])(_ + _)
        case Function(_, _)                                  => kids.last.pow(product(kids.init))
        case Repeated(_, _)                                  => sequences(kids.head, kids.last)
        case map: Entries                                    =>
          val all = (one + kids.last).pow(kids.head)
          if (map.filled) all.less else all
        case open => unclosed(open)
      }
    }

  private val exact = reading[Natural](_.size)

  /** Whether a stored-size estimate of a position agrees with its finite value space: the size
    * algebra reads the method side's type as the estimate reads its own, the same count up to 127,
    * where both are exact, and the same capacity width above it, where both round alike. A literal
    * merely within the estimate's capacity is not enough: a position the method side reads through
    * another declaration can hold fewer values than the type the estimate names. A symbolic value
    * is at least 2^65536, so it fits only a capacity that wide, or an infinite estimate, which may
    * saturate a power that large.
    */
  def agrees(value: Natural, shape: Shape, size: Size): Boolean = value match {
    case Natural.Lit(_) =>
      val image = estimate(shape)
      !size.hasInfinite && !image.hasInfinite && sameWidth(image.finite, size.finite)
    case _ => size.hasInfinite || size.finite.bits >= Natural.MaxLiteralBits
  }

  private def sameWidth(image: FinitePart, estimate: FinitePart): Boolean =
    (image, estimate) match {
      case (FinitePart.Exact(a), FinitePart.Exact(b))          => a == b
      case (_: FinitePart.Exact, _) | (_, _: FinitePart.Exact) => false
      case _                                                   => image.bits == estimate.bits
    }

  /** A closed shape read under the stored-value side's conventions where the two sides differ on
    * purpose (v1.md §2): a top is ω, not the one value an input reads it as, and a function from an
    * empty domain is 0 (counting-data.md §3), not the method side's one absurd function. A
    * constructor position compares the estimate against this reading, so a disagreement those two
    * constructs fully explain does not refuse it; any other still does.
    */
  def stored(shape: Shape): Shape = shape match {
    case Ground(name, _) if TopTypes.top(name) => Ground(name, Card.Omega)
    case Function(parameters, _) if exact.get(Product(parameters)).isZero => Sum(Nil)
    case other => Shape.descend(other)(stored)
  }

  /** Whether a closed shape holds a construct the two sides read differently on purpose (`stored`).
    */
  def divergent(shape: Shape): Boolean = stored(shape) != shape

  /** Why a position's two readings disagree. A finite estimate above 127 is a capacity, and
    * readings are compared by its width (`agrees`), so the reason names the width: `≤2^32` would
    * read as agreeing with a value space of 2.
    */
  def disagreement(name: String, space: Card, size: Size): String = {
    val estimate = size.finite match {
      case FinitePart.Capacity(bits) if !size.hasInfinite => s"a capacity of width $bits bits"
      case _                                              => size.render
    }
    s"constructor position readings disagree: $name (value space " +
      s"${Inhabitation.Count.of(space).render}, estimate $estimate)"
  }

  // Invariant guard: `closed` rules these nodes out before either reading is asked for.
  private def unclosed(node: Shape): Nothing =
    throw new IllegalArgumentException(s"a closed space was asked of an open shape: $node")

}
