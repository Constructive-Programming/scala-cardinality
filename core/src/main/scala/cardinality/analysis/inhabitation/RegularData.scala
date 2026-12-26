package cardinality.analysis.inhabitation

import cardinality.types.*
import dev.constructive.eo.optics.Plated

import Inhabitation.Shape
import Shape.*

/** Recursive data `X = P(X)`, `P` made of sums, products and sequences, as sequences (register
  * D52).
  *
  * A value of `X` is a tree. Read from its root, it is a list of its inner nodes, each with a hole
  * where one of its subtrees goes, before a leaf: `X ≈ Repeated(P'(B), B)`, `B = P(0)` its leaves
  * and `P'` the derivative of `P`, its one-hole contexts, every other hole holding a leaf. A tree
  * of `nᵢ` nodes of each kind `i` with `kᵢ` subtrees has `1 + Σ nᵢ(kᵢ - 1)` leaves, as such a list
  * has. So for each choice of the `nᵢ` both sides hold the same values, in at least one arrangement
  * and in finitely many, and a count depends on no more than that: the product or the sum over
  * every arrangement is in the same tier, and where there are no inner nodes there is one
  * arrangement.
  */
private[cardinality] object RegularData {

  /** The least solution of `root` in a system of equations, each class's in turn put in the
    * equations of the others. Where every cycle goes through the elements of a sequence, as in
    * `X = A·X*`, the tier is reached in finitely many steps and the solution is `P` of it,
    * coefficients and all; where none does it is a limit, one unit. None where some do, which
    * depends on what the caller supplies, or where a class is anywhere but in sums, products and
    * sequences.
    */
  def least(root: String, equations: Map[String, Shape]): Option[Shape] = {
    def edges(read: Shape => Shape) =
      equations.transform((_, body) => equations.keySet.filter(holds(_)(read(body))))
    val all = edges(identity)
    def mutual(name: String) =
      (equations.keySet - name).filter(k => Graphs.reachable(all, Set(k))(name))
    val limits = Graphs.cyclic(edges(outside)).nonEmpty
    val listed =
      edges(elements).exists((name, to) => to.exists(k => Graphs.reachable(all, Set(k))(name)))
    val solution = (equations.keySet - root).toList.sorted
      .foldLeft(Option(equations)) { (rest, name) =>
        for {
          system <- rest
          body = system(name)
          // A list of its own in the list of another would be counted as a list of lists.
          if !holds(name)(body) || !mutual(name).exists(holds(_)(body))
          solved <- alone(name, body)
        } yield (system - name).transform((_, shape) => at(name, solved)(shape))
      }
      .flatMap { last =>
        val body = last(root)
        alone(root, body).map(limit => if (limits) limit else at(root, limit)(body))
      }
    solution.filterNot(_ => limits && listed)
  }

  // A shape less the elements of its sequences, and those elements alone.
  private def outside(shape: Shape): Shape = shape match {
    case Repeated(_, end) => outside(end)
    case other            => Shape.descend(other)(outside)
  }

  private def elements(shape: Shape): Shape = shape match {
    case Repeated(element, end) => Product(List(element, elements(end)))
    case other                  => Product(Shape.children(other).map(elements))
  }

  private def alone(x: String, body: Shape): Option[Shape] =
    if (!holds(x)(body)) Some(body)
    else {
      val end = at(x, Sum(Nil))(body)
      hole(x)(body).map(step => simplified(Repeated(at(x, end)(step), end)))
    }

  /** `shape` with `value` where the variable `x` is. */
  def at(x: String, value: Shape)(shape: Shape): Shape = simplified(
    Plated.transform[Shape] {
      case Ground(`x`, _) => value
      case other          => other
    }(shape)
  )

  // The shape less one `x`, for each `x` it has.
  private def hole(x: String)(shape: Shape): Option[Shape] = shape match {
    case Ground(`x`, _)            => Some(Product(Nil))
    case other if !holds(x)(other) => Some(Sum(Nil))
    case Sum(alternatives)         => Traversals.defined(alternatives.map(hole(x))).map(Sum(_))
    case Product(fields)           =>
      Traversals
        .defined(fields.map(hole(x)))
        .map(holes => Sum(holes.zipWithIndex.map((h, i) => Product(fields.updated(i, h)))))
    // `end·elementⁿ`: a hole in the end, or in one element.
    case Repeated(element, end) =>
      Traversals
        .defined(List(hole(x)(end), hole(x)(element).map(h => Product(List(end, h)))))
        .map(holes => Repeated(element, Sum(holes)))
    case _ => None
  }

  private def holds(x: String)(shape: Shape): Boolean = Shape.exists(shape) {
    case Ground(name, _) => name == x
  }

  // Without the alternatives that have no value and the fields that have one.
  private val simplified: Shape => Shape = Plated.transform[Shape] {
    case Sum(alternatives) =>
      alternatives.filter(_ != Sum(Nil)) match {
        case List(alone) => alone
        case rest        => Sum(rest)
      }
    case Product(fields) if fields.contains(Sum(Nil)) => Sum(Nil)
    case Product(fields)                              =>
      fields.filter(_ != Product(Nil)) match {
        case List(alone) => alone
        case rest        => Product(rest)
      }
    case Repeated(element, end) if List(element, end).contains(Sum(Nil)) => end
    case other                                                           => other
  }

}
