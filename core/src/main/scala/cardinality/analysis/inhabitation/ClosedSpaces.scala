package cardinality.analysis.inhabitation

import cardinality.analysis.resolution.{LiteralTypes, TopTypes}
import cardinality.capacity.{EffectiveOmega, FinitePart, NothingSize, Size, UnitSize}

import Inhabitation.Shape
import Shape.*

/** Closed shapes hold no atom (a rigid application is one), evidence, existential or singleton
  * other than a literal type's. A closed value only yields closed values, each a literal the empty
  * environment builds, so eliminating one is a uniform split: one branch without the value, raised
  * to its value space. A literal type is one point, like `Unit` (its constant is a literal,
  * `1 => B` carries what `Unit => B` does), and a union of literals the sum of its constants.
  * Products multiply, sums add, a function space is its codomain raised to its domain, a sequence
  * is ω (1 if its element is empty). Infinite operands follow `Card`'s four tiers, nothing rounded:
  * a finite base over an infinite exponent takes the exponent's tier (`Tiers.overInfinite`: `2^ω`
  * is ω, `2^(ω + ω)` is ωⁿ), and an infinite base over an infinite exponent is ε₀ (`ω → ω`).
  */
private[cardinality] object ClosedSpaces {

  def closed(shape: Shape): Boolean =
    !Shape.exists(shape) {
      case Singleton(id, None) if LiteralTypes.literal(id)       => false
      case _: Singleton | _: Evidence | _: Existential | _: Poly => true
      case other                                                 => atomic(other)
    }

  /** The method-side value space of a closed shape. Callers test `closed` first: an open shape has
    * no value space, only a choice of supplied values.
    */
  def space(shape: Shape): Card = exact.get(shape)

  /** A closed shape's value space, or why its arithmetic exceeds what is computed. */
  def counted(shape: Shape): Either[String, Card] = Natural.attempt(space(shape))

  /** A shape's value space, when it is closed and its arithmetic is computed. */
  def count(shape: Shape): Option[Card] =
    Option.when(closed(shape))(counted(shape).toOption).flatten

  /** The size algebra's reading of a closed shape — the tier the stored-value estimate gives the
    * same type when it can read it, finite counts as the capacities it keeps (`count` is exact);
    * `ω^ω` is `ε₀` in both. Used only where the estimate could not read the position itself.
    */
  def estimate(shape: Shape): Size = tiers.get(shape)

  /** The value space of a shape whose only open nodes are singleton types, each a stable path's one
    * value; None for any other open shape. A constructor position read on the method side alone
    * (one holding a top type) is such a value space.
    */
  def pointed(shape: Shape): Option[Shape] = {
    val read = Shape
      .cata[Shape] { (node, kids) =>
        node match {
          case Singleton(id, None) if LiteralTypes.literal(id) => node
          case _: Singleton                                    => Product(Nil)
          case _ => Shape.rebuild(node, kids)(identity)
        }
      }
      .get(shape)
    Option.when(closed(read))(read)
  }

  /** Atoms beside ground values: neither a value space nor a choice of supplied values. */
  def mixed(shape: Shape): Boolean =
    !closed(shape) && Shape.exists(shape)(_.isInstanceOf[Ground]) &&
      Shape.exists(shape)(atomic)

  /** No atom, but a singleton, evidence or existential beside a node with a choice of values: a
    * value space this algebra does not read, whose functions differ from its values.
    */
  def valued(shape: Shape): Boolean =
    !closed(shape) && !Shape.exists(shape)(atomic) && Shape.exists(shape) {
      case _: Ground | _: Sum | _: Function | _: Repeated => true
      case _                                              => false
    }

  private def atomic(shape: Shape): Boolean = shape match {
    case _: Atom | _: Applied | _: Constructor => true
    case _                                     => false
  }

  // The two readings share one structure — products multiply, sums add, a function space is its
  // codomain raised to its domain, a sequence is ω unless its element is empty — and differ only in
  // carrier and in how a ground leaf enters it; the constructor reading compares them, so they must
  // not drift apart.
  private trait Algebra[C] {
    def zero: C
    def one: C
    def omega: C
    def ground(size: Card): C
    def plus(a: C, b: C): C
    def times(a: C, b: C): C
    def power(base: C, exponent: C): C
    def empty(c: C): Boolean
  }

  private def reading[C](algebra: Algebra[C]) = Shape.cata[C] { (node, kids) =>
    import algebra.*
    def product(factors: Iterable[C]) = factors.foldLeft(one)(times)
    node match {
      case Ground(_, size)                                 => ground(size)
      case Singleton(id, None) if LiteralTypes.literal(id) => one
      case Product(_)                                      => product(kids)
      case Sum(_)                                          => kids.foldLeft(zero)(plus)
      case Function(_, _)                                  => power(kids.last, product(kids.init))
      case Repeated(_)                                     => if (empty(kids.head)) one else omega
      case open                                            => unclosed(open)
    }
  }

  private val exact = reading(new Algebra[Card] {
    def zero = Card.zero
    def one = Card.one
    def omega = Card.Omega
    def ground(size: Card) = size
    def plus(a: Card, b: Card) = a + b
    def times(a: Card, b: Card) = a * b
    def power(base: Card, exponent: Card) = base ^ exponent
    def empty(c: Card) = c.isZero
  })

  private val tiers = reading(new Algebra[Size] {
    def zero = NothingSize
    def one = UnitSize
    def omega = EffectiveOmega
    // A ground size is a word-sized literal or ω.
    def ground(size: Card) = size.literalSize.getOrElse(EffectiveOmega)
    def plus(a: Size, b: Size) = a + b
    def times(a: Size, b: Size) = a * b
    def power(base: Size, exponent: Size) = base.pow(exponent)
    def empty(c: Size) = c.isZero
  })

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
    case other => Shape.rebuild(other, Shape.children(other))(stored)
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
