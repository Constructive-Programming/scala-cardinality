package cardinality.compiled

import scala.collection.mutable

/** `read`, asked once for each key and kept. */
final private[compiled] class Memo[K, V](read: K => V) extends (K => V) {
  private val known = mutable.Map.empty[K, V]

  def apply(key: K): V = known.getOrElseUpdate(key, read(key))

}
