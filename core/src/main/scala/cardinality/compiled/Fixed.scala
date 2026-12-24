package cardinality.compiled

import scala.collection.mutable

/** Least fixed points read on demand over trees and members that may name each other, where an
  * answer joins those it reads (a union, a disjunction) and nothing else narrows them, so keys that
  * reach each other have one answer (Tarjan's strongly connected components). A key asked while its
  * cycle is being read answers what it has so far, `bottom` at first; the key the cycle was entered
  * by ends with the answer of them all. A `settled` answer absorbs every other, so it is final, for
  * the key and for those of its cycle read after it.
  */
final private[compiled] class Fixed[A](bottom: A, settled: A => Boolean) {
  private val known = new java.util.IdentityHashMap[AnyRef, A]
  // The keys whose cycle is not read whole, in the order they were asked, with what each has so far.
  private val open = new java.util.IdentityHashMap[AnyRef, (Int, A)]
  private val order = mutable.ArrayBuffer.empty[AnyRef]
  // The earliest open key the current read has reached.
  private var earliest = 0

  def apply(key: AnyRef)(read: => A): A =
    if (known.containsKey(key)) known.get(key)
    else if (open.containsKey(key)) {
      val (at, found) = open.get(key)
      earliest = earliest.min(at)
      found
    } else first(key)(read)

  private def first(key: AnyRef)(read: => A): A = {
    val (at, outer) = (order.size, earliest)
    order += key
    open.put(key, (at, bottom)): Unit
    earliest = at
    var failed = true
    try {
      val found = read
      failed = false
      if (earliest == at || settled(found)) close(at, Some(found))
      else open.put(key, (at, found)): Unit
      found
    } finally {
      if (failed) close(at, None)
      earliest = earliest.min(outer)
    }
  }

  // The keys asked since `from` are read: each has `answer`, or is forgotten where there is none.
  private def close(from: Int, answer: Option[A]): Unit = {
    order.drop(from).foreach { key =>
      open.remove(key): Unit
      answer.foreach(known.put(key, _): Unit)
    }
    order.takeInPlace(from): Unit
  }

}
