package cardinality.capacity

import dev.constructive.eo.generics
import dev.constructive.eo.optics.Plated

/** A stored size as a formula in the sizes of its type parameters (docs/plans/estimates.md, slice
  * 8): `Holder[A]` is `≤2^32·|A|`, `Getter[S, A]` is `|A|^|S|`. Built by the size algebra's sums,
  * products and powers over literal sizes and parameters (`Var`), normalized as it is built: sums
  * and products flattened, literals folded, a repeated summand counted and a repeated factor
  * raised. A formula with no parameter is its literal size.
  */
enum Formula {
  case Lit(size: Size)
  // `key` tells apart two parameters of one name (a class's and its member alias's `A`).
  case Var(name: String, key: Any = None)
  case Sum(terms: List[Formula])
  case Prod(factors: List[Formula])
  case Pow(base: Formula, exponent: Formula)
  // One less than it.
  case Less(whole: Formula)

  /** Whether the formula names a parameter. */
  def symbolic: Boolean = variables.nonEmpty

  /** The parameters the formula names. */
  def variables: Set[Var] = Plated.universe(this).collect { case v: Var => v }.toSet

  def render: String = this match {
    case Lit(size)      => size.render
    case Var(name, _)   => s"|$name|"
    case Sum(terms)     => terms.map(_.render).mkString(" + ")
    case Prod(factors)  => factors.map(Formula.inner(_, sums = true)).mkString("·")
    case Less(whole)    => s"${whole.render} - 1"
    case Pow(base, exp) =>
      s"${Formula.inner(base, sums = true, products = true)}^${Formula.inner(exp, sums = true, products = true)}"
  }

}

object Formula {

  given Plated[Formula] = generics.plate[Formula]

  // A part printed inside a product (`sums`) or a power (`products` too), bracketed where it would
  // otherwise read apart: a literal size prints as a sum (`ω + 1`), a product or power (`≤2^32`).
  private def inner(f: Formula, sums: Boolean, products: Boolean = false): String = {
    val bracketed = f match {
      case _: (Sum | Less) => sums
      case _: (Prod | Pow) => products
      case Lit(size)       =>
        val shown = size.render
        (sums && shown.contains(" + ")) || (products && shown.exists("·^≤ ".contains(_)))
      case _: Var => false
    }
    if (bracketed) s"(${f.render})" else f.render
  }

  private val One = Lit(UnitSize)
  private val Zero = Lit(NothingSize)

  def sum(left: Formula, right: Formula): Formula = {
    val terms = summands(left) ++ summands(right)
    val literal = terms.collect { case Lit(s) => s }.foldLeft(NothingSize)(_ + _)
    // A summand met k times is k times it.
    val counted = repeated(terms)((term, k) => prod(k, term))
    joined(counted ++ Option.when(literal != NothingSize)(Lit(literal)), Zero)(Sum(_))
  }

  def prod(left: Formula, right: Formula): Formula = {
    val factors = multiplicands(left) ++ multiplicands(right)
    val literal = factors.collect { case Lit(s) => s }.foldLeft(UnitSize)(_ * _)
    // A factor met k times is its k-th power.
    val raised = repeated(factors)(pow)
    if (literal == NothingSize) Zero
    else joined(Option.when(literal != UnitSize)(Lit(literal)).toList ++ raised, One)(Prod(_))
  }

  // The parts that are no literal, each once, one met k times given to `times` with k; in printed
  // order.
  private def repeated(parts: List[Formula])(times: (Formula, Formula) => Formula): List[Formula] =
    parts
      .filterNot(_.isInstanceOf[Lit])
      .groupBy(identity)
      .toList
      .map((part, copies) =>
        if (copies.size == 1) part
        else times(part, Lit(Tiers.finite(FinitePart.Exact(BigInt(copies.size)))))
      )
      .sortBy(_.render)

  private def joined(parts: List[Formula], empty: Formula)(several: List[Formula] => Formula) =
    parts match {
      case Nil         => empty
      case List(alone) => alone
      case _           => several(parts)
    }

  def pow(base: Formula, exponent: Formula): Formula = (base, exponent) match {
    case (_, Lit(e)) if e == NothingSize => One
    case (_, Lit(e)) if e == UnitSize    => base
    case (Lit(b), _) if b == UnitSize    => One
    case (Lit(b), Lit(e))                => Lit(b.pow(e))
    case _                               => Pow(base, exponent)
  }

  def less(whole: Formula): Formula = whole match {
    case Lit(size) => Lit(size.less)
    case _         => Less(whole)
  }

  private def summands(f: Formula): List[Formula] = f match {
    case Sum(terms)                 => terms
    case Lit(s) if s == NothingSize => Nil
    case other                      => List(other)
  }

  private def multiplicands(f: Formula): List[Formula] = f match {
    case Prod(factors) => factors
    case other         => List(other)
  }

}
