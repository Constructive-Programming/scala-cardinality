package cardinality.types

import java.util.concurrent.atomic.AtomicInteger
import java.util.concurrent.{ExecutionException, FutureTask}

/** Work shared between threads that live only as long as the call. */
private[cardinality] object Workers {

  // A deep tree is read by recursion: more stack than a build tool's threads have.
  private val Stack = 64L * 1024 * 1024

  // Each thread builds a state of its own: past this many threads, or with fewer items for each,
  // that costs more time than it saves.
  private val MostThreads = 8
  private val FewestItems = 32

  private def threads(items: List[?]): Int =
    (items.size / FewestItems).min(Runtime.getRuntime.availableProcessors).min(MostThreads)

  /** Whether `map` reads these items on more than one thread. */
  def shared(items: List[?]): Boolean = threads(items) > 1

  /** `read` of each item, in order, each thread with a state of its own (`state`); on the caller's
    * thread where the items are few. A failure is thrown once every thread has stopped.
    */
  def map[S, A, B](items: List[A])(state: () => S)(read: (S, A) => B): List[B] = {
    val all = items.toIndexedSeq
    val next = new AtomicInteger
    def work(): List[(Int, B)] = {
      lazy val own = state()
      Iterator
        .continually(next.getAndIncrement())
        .takeWhile(_ < all.size)
        .map(i => i -> read(own, all(i)))
        .toList
    }
    if (!shared(items)) work().map(_._2)
    else {
      val tasks = List.fill(threads(items))(new FutureTask(() => work()))
      // New threads, not a pool's: they inherit the caller's dynamic variables (`Estimates`).
      val started = tasks.map(new Thread(null, _, "cardinality", Stack))
      started.foreach(_.setDaemon(true))
      started.foreach(_.start())
      try tasks.flatMap(_.get()).sortBy(_._1).map(_._2)
      catch { case failure: ExecutionException => throw failure.getCause }
      finally {
        next.set(all.size)
        started.foreach(_.join())
      }
    }
  }

}
