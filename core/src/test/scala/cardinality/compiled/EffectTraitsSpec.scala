package cardinality.compiled

import cardinality.Compiled
import org.specs2.Specification

/** Library traits whose members only have effects, static objects, and partial functions. */
class EffectTraitsSpec extends Specification {

  def is = s2"""
  A library trait whose members all give Unit, or the trait again
    is one value, taken, stored or built                    $effects
    is one whatever it is applied to, or is declared in     $anywhere
    is one value whatever a class of the program overrides  $varying
    is not one whose members give more                      $more
  A trait of the module whose members all give Unit
    is one value, whatever they take                        $own
  A static object
    is one value in any type                                $objects
    is one stored value                                     $stored
  A partial function gives a value or nothing               $partial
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

  // What a `Consumer` takes is no part of its count, read (`Path` is not) or not (`?`); a handler
  // declared in a class is one value as a top-level one is, and a `Shrinkable` gives itself alone.
  // Each beside a Boolean: 2, stored and built.
  def anywhere = {
    val fields = List(
      "java.util.function.Consumer[java.nio.file.Path]",
      "java.util.function.Consumer[?]",
      "Thread.UncaughtExceptionHandler",
      "scala.collection.mutable.Shrinkable[Int]"
    )
    val found = rows(
      fields.zipWithIndex
        .map((field, i) => s"final case class C$i(x: $field, b: Boolean)")
        .mkString("\n")
    )
    fields.indices.toList.flatMap(i => List(s"C$i.<init>", s"C$i")).map(found) ===
      List.fill(fields.size * 2)("2")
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

  // A `Callable[Boolean]` gives a Boolean. Two traits of one value are two types still: nothing
  // proves them equal, so `proof` has no input and is 1.
  def more = {
    val found = rows("""final case class Call(c: java.util.concurrent.Callable[Boolean])
      |object E { def proof(e: Runnable =:= AutoCloseable, b: Boolean): Boolean = ??? }
      |""".stripMargin)
    List("Call", "E.proof").map(found) === List("?", "1")
  }

  // 1^P is 1 for a `P` that is open: beside a Boolean, 2.
  def own = rows(
    "trait Log { def error(t: Throwable): Unit }\nfinal case class Named(log: Log, b: Boolean)"
  )("Named") === "2"

  // `A` has a parent and a member, and is one value: `Some(A)` and `(A, B)` are one, `(A, Boolean)`
  // and `Option[A]` two, and `taken` is a function of its Boolean, 2^2. `Never`'s initializer
  // throws: no value is built, and none is claimed.
  def objects = {
    val found = rows("""sealed abstract class S(val n: Int)
      |object S {
      |  case object A extends S(1)
      |  case object B extends S(2)
      |  object Never { val n: Int = ??? }
      |  private val some = Some(S.A)
      |  def pair(n: Int): (A.type, Some[B.type]) = ???
      |  def mixed: (A.type, Boolean) = ???
      |  def option: Option[A.type] = ???
      |  def taken(a: A.type, b: Boolean): Boolean = ???
      |  def never: Some[Never.type] = ???
      |}
      |""".stripMargin)
    List("S.some", "S.pair", "S.mixed", "S.option", "S.taken", "S.never").map(found) ===
      List("1", "1", "2", "2", "4", "?")
  }

  // A top-level value of an object's type is that object.
  def stored = {
    val found = rows("""object Full { def m: Int = 1 }
      |object Never { val n: Int = ??? }
      |val full = Full
      |def never: Never.type = Never
      |val undecided: Never.type = never
      |""".stripMargin)
    List("full", "undecided").map(found) === List("1", "?")
  }

  // `collectFirst`: nothing gives nothing; a value `pf` leaves out gives nothing; one it takes
  // gives nothing or the B: 2. A `PartialFunction[Boolean, Boolean]` is (1 + 2)^2 = 9, and one
  // into `Nothing` is the empty one.
  def partial = {
    val found = rows("""object P {
      |  def collectFirst[A, B](fa: Option[A])(pf: PartialFunction[A, B]): Option[B] = ???
      |  def make: PartialFunction[Boolean, Boolean] = ???
      |  def empty: PartialFunction[Boolean, Nothing] = ???
      |}
      |final case class Held(pf: PartialFunction[Boolean, Boolean])
      |""".stripMargin)
    List("P.collectFirst", "P.make", "P.empty", "Held.<init>", "Held").map(found) ===
      List("2", "9", "1", "9", "9")
  }

}
