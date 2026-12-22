package cardinality.compiled

import scala.collection.mutable

import cardinality.analysis.Estimates
import cardinality.analysis.inhabitation.Inhabitation.Shape
import tastyquery.Symbols.ClassSymbol

/** The classes `Shapes` has read, each kept by its arguments, its environment and how a refusal is
  * estimated there. Mutually recursive classes reach one another on many paths, and reading each
  * path again takes time exponential in the classes.
  *
  * A class being read cuts a recursive occurrence, so a reading holds only where the same classes
  * are cut: the classes it asked for (`visiting`), less those its own path was reading, decide
  * that, and no other class being read does. `counter` says how many names were given out
  * (`Shapes`): a reading that took a fresh one is not kept, since each occurrence has its own.
  *
  * Under estimates a class being read is one value there, so a cluster of mutually recursive
  * classes has a different reading for nearly each set of them being read, exponentially many. A
  * class whose reading takes more than `Limit` others is refused.
  */
final private[compiled] class Expansions(counter: () => Int) {
  import Expansions.{past, Key, Limit, Read}

  // A reading under way: the classes being read where it began, those it asked for, and how many
  // classes it has read, itself and each one it repeats included.
  final private class Frame(val entered: Set[ClassSymbol]) {
    var asked: Set[ClassSymbol] = Set.empty
    var size = 1
    def past: Boolean = size > Limit
  }

  // The readings kept, by the classes they asked for, then by those of them being read.
  private val read = mutable.Map.empty[Key, Map[Set[ClassSymbol], Map[Set[ClassSymbol], Read]]]
  private var frames = List.empty[Frame]

  /** Whether `c` is being read in `env`. */
  def visiting(c: ClassSymbol, env: ShapeEnv): Boolean = {
    ask(c, env.visiting)
    env.visiting(c)
  }

  // A class the reading under way began to read itself says nothing of where it began.
  private def ask(c: ClassSymbol, visiting: Set[ClassSymbol]): Unit =
    frames.headOption
      .filter(frame => !visiting(c) || frame.entered(c))
      .foreach(frame => frame.asked += c)

  /** The reading `body` of `c` over `arguments` in `env`, where `c` is being read too, or what it
    * gave before.
    */
  def once(c: ClassSymbol, arguments: List[Shape], env: ShapeEnv)(
      body: ShapeEnv => Either[Unread, Shape]
  ): Either[Unread, Shape] = if (frames.headOption.exists(_.past)) past(c)
  else {
    val key = Key(c, arguments, env.copy(visiting = Set.empty), Estimates.mode)
    val known = read.getOrElse(key, Map.empty)
    val found = known.iterator
      .flatMap((asked, by) => by.get(asked.intersect(env.visiting)))
      .nextOption()
      .getOrElse {
        val (frame, names) = (new Frame(env.visiting), counter())
        frames ::= frame
        val (shape, logged) =
          try Estimates.recording(body(env.copy(visiting = env.visiting + c)))
          finally frames = frames.tail
        val fresh =
          Read(
            frame.asked,
            if (frame.past) shape.flatMap(_ => past(c)) else shape,
            logged,
            frame.size
          )
        if (counter() == names)
          read(key) = known.updatedWith(frame.asked)(by =>
            Some(by.getOrElse(Map.empty).updated(frame.asked.intersect(env.visiting), fresh))
          )
        fresh
      }
    found.asked.foreach(ask(_, env.visiting))
    frames.headOption.foreach(frame => frame.size = frame.size + found.size)
    Estimates.replay(found.logged)
    found.shape
  }

}

private object Expansions {

  final private case class Key(
      c: ClassSymbol,
      arguments: List[Shape],
      env: ShapeEnv,
      mode: Option[Estimates.Direction]
  )

  // A reading: the classes it asked for, its result and the estimates it logged.
  final private case class Read(
      asked: Set[ClassSymbol],
      shape: Either[Unread, Shape],
      logged: List[Estimates.Entry],
      size: Int
  )

  // How many classes one class's reading takes at most.
  private val Limit = 2000

  private def past(c: ClassSymbol): Either[Unread, Shape] =
    Left(
      Unread.Refused(s"a class whose reading takes more than $Limit others: ${c.displayFullName}")
    )

}
