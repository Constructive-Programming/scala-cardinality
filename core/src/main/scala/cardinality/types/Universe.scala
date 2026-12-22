package cardinality.types

import scala.annotation.tailrec

import dev.constructive.eo.optics.Plated

/** Searches over every sub-term (`Plated.universe`) without building the universe first: a
  * pre-order walk over each node's children, so `select` makes one pass, in the order
  * `Plated.universe(s).flatMap(f)` gives.
  */
private[cardinality] object Universe {

  /** Every sub-term `f` selects, in pre-order: `Plated.universe(s).flatMap(f)` in one pass. */
  def select[S, B](s: S)(f: S => Option[B])(using P: Plated[S]): List[B] = {
    val found = List.newBuilder[B]
    @tailrec def loop(stack: List[S]): Unit = stack match {
      case Nil    => ()
      case h :: t =>
        f(h).foreach(found += _)
        loop(P.childrenView(h).toList ::: t)
    }
    loop(s :: Nil)
    found.result()
  }

}
