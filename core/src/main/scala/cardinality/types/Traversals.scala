package cardinality.types

import cats.syntax.all.*
import dev.constructive.eo.data.PSVec
import dev.constructive.eo.schemes.Schemes

/** Generic traversals: of a list of partial results, where the first failure wins and the successes
  * keep their order (cats' `sequence` for the two short-circuit shapes the analyses share), and
  * hylomorphisms over trees.
  */
private[cardinality] object Traversals {

  def sequence[E, A](values: Iterable[Either[E, A]]): Either[E, List[A]] = values.toList.sequence

  /** `sequence` of what `read` gives each value, reading none past the first failure. */
  def each[E, A, B](values: List[A])(read: A => Either[E, B]): Either[E, List[B]] =
    values.traverse(read)

  /** Every value, when all are defined. */
  def defined[A](values: Iterable[Option[A]]): Option[List[A]] = values.toList.sequence

  /** Unfold a seed into its children, then fold the results back up. */
  def hylo[S, A](expand: S => List[S], merge: (S, List[A]) => A): S => A =
    Schemes.untyped
      .hylo[S, A](
        seed => PSVec.from(expand(seed)),
        (seed, kids) => merge(seed, kids.toList)
      )
      .get

}
