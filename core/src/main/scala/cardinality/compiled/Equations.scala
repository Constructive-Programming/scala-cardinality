package cardinality.compiled

import cardinality.capacity.{Fixpoint, UnitSize}
import tastyquery.Symbols.ClassSymbol

/** The system of equations the stored side solves where a definition reaches itself (`Systems`,
  * `Fixpoint`): its variables, one per class of the module with its type parameters bound, and the
  * values they hold so far.
  */
private[compiled] object Equations {

  // A class of the module with its type parameters bound: a definition of a system.
  final case class Instance(cls: ClassSymbol, arguments: List[Held]) {
    // Every set and map of a system looks its classes up: each keeps its hash.
    override lazy val hashCode: Int = scala.util.hashing.MurmurHash3.caseClassHash(this)
  }

  // Where a system's reading stands: the values so far, `cut`, the pairs `(k, c)` where the equation
  // of `k` reads `c` as one value (an estimate, `Systems.system`), and `reader`, the class whose
  // equation is being read.
  final case class Solving(
      values: Fixpoint.Values[Instance] = Fixpoint.Values(),
      cut: Set[(Instance, Instance)] = Set.empty,
      reader: Option[Instance] = None
  )

  // How many argument lists a system reads one class with: past them it would not end.
  val Instantiations = 8

  // A system's classes in an order that does not depend on the run.
  def ordered(keys: Iterable[Instance]): List[Instance] =
    keys.toList.sortBy(k => (k.cls.displayFullName, k.arguments.toString))

  // A class of the module inside a system: its value there, a variable of the equation.
  def variable(c: ClassSymbol, arguments: List[Held])(system: Solving): Either[String, Held] =
    if (arguments.exists(_.refs.nonEmpty))
      Left(s"a class a system reads through a type argument: ${c.displayFullName}")
    else {
      val key = Instance(c, arguments)
      if (system.reader.exists(k => system.cut(k -> key))) Right(Held(UnitSize))
      else Right(Held(system.values.value(key), refs = Set(key)))
    }

  // A reading inside a system after `Systems.discovered` has read every equation over empty values:
  // what a reading may refuse does not depend on the values, and `Systems.system` reads every
  // equation again over the solved ones, so a refusal cannot first appear here.
  def settled[A, B](read: Either[String, A], none: B)(f: A => B): B =
    read.fold(_ => none, f)

}
