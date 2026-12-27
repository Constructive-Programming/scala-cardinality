package cardinality.compiled

import cardinality.Compiled
import cardinality.capacity.Definition.Unbound
import org.specs2.Specification

/** The library classes that hold the values of a type the model already reads, on both sides
  * (register D53).
  */
class LibraryClassesSpec extends Specification {

  def is = s2"""
  A library class whose values are known is read as them
    as a stored value and as a constructor's parameter   $values
    as an input and as a result                          $methods
    a value that holds a throwable is open where stored  $stored
  """

  private def report(code: String) = Compiled.report("L.scala" -> s"package l\n$code")

  private def fields(types: List[String]) = report(
    types.zipWithIndex.map((tpe, i) => s"final case class C$i(x: $tpe)").mkString("\n")
  )

  // A sequence of Booleans is ω and one of strings ε₀. Over Boolean keys a map into Boolean is
  // 3^2 = 9 and a set 2^2 = 4; over no key there is the empty map alone. A finite duration is what
  // its constructor is given (rule B), a Long and one of seven units, 7·2^64, which a definition
  // prints as the capacity 2^67; a `Duration` is one of those or one of three more. A `BitSet` is a
  // set of the 2^31 integers that are not negative.
  def values = {
    val collection = "scala.collection"
    val duration = "scala.concurrent.duration"
    val types = List(
      s"$collection.immutable.Queue[Boolean]" -> ("ω", "ω"),
      s"$collection.mutable.ArrayDeque[Boolean]" -> ("ω", "ω"),
      "LazyList[String]" -> ("ε₀", "ε₀"),
      "LazyList[Nothing]" -> ("1", "1"),
      s"$collection.immutable.SortedMap[Boolean, Boolean]" -> ("9", "9"),
      s"$collection.mutable.HashMap[Nothing, Int]" -> ("1", "1"),
      s"$collection.immutable.TreeSet[Boolean]" -> ("4", "4"),
      "scala.util.Success[Boolean]" -> ("2", "2"),
      s"$duration.FiniteDuration" -> ("2^67", "129127208515966861312"),
      s"$duration.Deadline" -> ("2^67", "129127208515966861312"),
      s"$duration.Duration" -> ("2^68", "129127208515966861315"),
      "java.util.UUID" -> ("2^128", "2^128"),
      s"$collection.immutable.BitSet" -> ("2^2147483648", "2^(2^31)"),
      "Symbol" -> ("ω", "ω"),
      "java.nio.file.Path" -> ("ω", "ω"),
      "java.io.DataInputStream" -> ("ω", "ω")
    )
    val found = fields(types.map(_._1))
    val sizes = found.definitionRows.map(r => r.definition.name -> r.size.stripPrefix("≤")).toMap
    val counts = found.methods.map(row => row.name -> row.count.render).toMap
    types.indices.toList.map(i => sizes(s"l.C$i") -> counts(s"l.C$i.<init>")) === types.map(_._2)
  }

  // `Try[A]` is an `A` or one of ω throwables. `get`: nothing, or the value where there is one, 2.
  // `make`: the `a`, or any failure, ω + 1. `ask`: 2^2 Booleans of a success and 2^ω = ω of a
  // failure, 4ω. `succeed` always has its value: 2. `first`: of n elements, none or one of them,
  // for each of the ω lengths. `show`: a string for each of the 2^(2^31) sets, a finite power of ω.
  def methods = {
    val found = report("""import scala.util.{Success, Try}
      |object M {
      |  def get[A](t: Try[A]): Option[A] = ???
      |  def make[A](a: A): Try[A] = ???
      |  def ask(t: Try[Boolean]): Boolean = ???
      |  def succeed[A](t: Success[A]): Option[A] = ???
      |  def first[A](xs: LazyList[A]): Option[A] = ???
      |  def show(s: scala.collection.immutable.BitSet): String = ???
      |}
      |""".stripMargin).methods.map(row => row.name.stripPrefix("l.M.") -> row.count.render).toMap
    List("get", "make", "ask", "succeed", "first", "show").map(found) ===
      List("2", "ω + 1", "4ω", "2", "ω", "ωⁿ")
  }

  // The stored side leaves a throwable open (register D26 (3)), so what holds one is too.
  def stored = fields(List("scala.util.Try[Boolean]", "scala.util.Failure[Boolean]")).definitionRows
    .map(_.definition.unbound) === List.fill(2)(List(Unbound.Open("Throwable")))

}
