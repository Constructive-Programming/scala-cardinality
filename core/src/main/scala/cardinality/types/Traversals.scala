package cardinality.types

import cats.syntax.all.*

/** Generic traversals: of a list of partial results, where the first failure wins and the successes
  * keep their order (cats' `sequence` for the two short-circuit shapes the analyses share).
  */
private[cardinality] object Traversals {

  def sequence[E, A](values: Iterable[Either[E, A]]): Either[E, List[A]] = values.toList.sequence

  /** `sequence` of what `read` gives each value, reading none past the first failure. */
  def each[E, A, B](values: List[A])(read: A => Either[E, B]): Either[E, List[B]] =
    values.traverse(read)

  /** Every value, when all are defined. */
  def defined[A](values: Iterable[Option[A]]): Option[List[A]] = values.toList.sequence

}
