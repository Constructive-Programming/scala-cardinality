package cardinality.compiled

import cardinality.Compiled
import org.specs2.Specification

/** Library traits whose members only have effects, and results that wrap a static object. */
class EffectTraitsSpec extends Specification {

  def is = s2"""
  A library trait whose members all give Unit
    is one value, taken, stored or built                    $effects
    is one value whatever a class of the program overrides  $varying
    is not one whose members give more                      $more
  A Some or a tuple of static objects
    is one value as a result                                $wrapped
  """

  // Each method's count and each definition's size.
  private def rows(code: String): Map[String, String] = {
    val report = Compiled.report("E.scala" -> s"package e\n$code")
    (report.methods.map(row => row.name.stripPrefix("e.") -> row.count.render) ++
      report.definitionRows.map(row => row.definition.name.stripPrefix("e.") -> row.size)).toMap
  }

  // An `ExecutionContext` runs code and reports failures, `Unit` both: 1. A constructor beside a
  // Boolean is 2 and stores 2. `pick` returns either Boolean from either, 2^2, and `make` builds
  // the one there is. A `Consumer[Boolean]` is a `Boolean => Unit`: 1.
  def effects = {
    val found = rows("""import scala.concurrent.ExecutionContext
      |final case class Run(b: Boolean, ec: ExecutionContext)
      |final case class Java(r: Runnable, c: java.util.function.Consumer[Boolean], b: Boolean)
      |object U {
      |  def pick(b: Boolean)(implicit ec: ExecutionContext): Boolean = ???
      |  def make(b: Boolean): ExecutionContext = ???
      |}
      |""".stripMargin)
    List("Run.<init>", "Run", "Java.<init>", "Java", "U.pick", "U.make").map(found) ===
      List("2", "2", "2", "2", "4", "1")
  }

  // `Own` overrides `prepare`, which gives an `ExecutionContext`: as many values as the trait
  // has, one. A constructor beside a Boolean is 2 and stores 2.
  def varying = {
    val found = rows("""import scala.concurrent.ExecutionContext
      |final class Own extends ExecutionContext {
      |  def execute(r: Runnable): Unit = ()
      |  def reportFailure(t: Throwable): Unit = ()
      |  override def prepare(): ExecutionContext = this
      |}
      |final case class Run(b: Boolean, ec: ExecutionContext)
      |""".stripMargin)
    List("Run.<init>", "Run").map(found) === List("2", "2")
  }

  // A `Callable[Boolean]` gives a Boolean.
  def more =
    rows("final case class Call(c: java.util.concurrent.Callable[Boolean])")("Call") === "?"

  // `Some(A)` and `(A, B)` are the one value of their types, though `A` has a parent and a member;
  // an `Option` of it is two values, and is not read yet.
  def wrapped = {
    val found = rows("""sealed abstract class S(val n: Int)
      |object S {
      |  case object A extends S(1)
      |  case object B extends S(2)
      |  private val some = Some(S.A)
      |  def pair(n: Int): (A.type, Some[B.type]) = ???
      |  def option: Option[A.type] = ???
      |}
      |""".stripMargin)
    List("S.some", "S.pair", "S.option").map(found) === List("1", "1", "?")
  }

}
