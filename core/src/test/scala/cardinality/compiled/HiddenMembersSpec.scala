package cardinality.compiled

import cardinality.Compiled
import cardinality.capacity.Definition
import org.specs2.Specification

/** A member of an open class the code outside its line may not select (`HiddenMembers`): one value
  * where only members a subclass supplies read it, and not read where other code shows it.
  */
class HiddenMembersSpec extends Specification {

  def is = s2"""
  A hidden member that nothing shows is one value
    where every reader is a member a subclass supplies      $quiet
    where the site is outside the class's line              $outside
  A hidden member that something shows is not read
    on the stored side                                      $definitions
    on the method side                                      $methods
  """

  // `Semi` is cats' Semigroup: `many` reads the hidden `rep`, a class overrides each, and `Pick`
  // is one with an abstract member left. The rest show their hidden `h`: `Direct` by a public
  // member nothing overrides, `Private` through a private one, `Super` by the member it replaces,
  // `Friend` by its companion, `Scoped` to its package, `Nested` by an object in it. `Bare` has an
  // abstract one, which the class gives no value.
  private lazy val report = Compiled.report("Hidden.scala" -> """package h
    |trait Semi {
    |  def op(x: Boolean): Boolean
    |  def many(x: Boolean): Boolean = rep(x)
    |  protected[this] def rep(x: Boolean): Boolean = op(x)
    |}
    |trait Mono extends Semi { override def many(x: Boolean): Boolean = if (x) rep(x) else x }
    |trait Band extends Semi { override protected[this] def rep(x: Boolean): Boolean = x }
    |trait Pick extends Mono { override def many(x: Boolean): Boolean = x }
    |trait Low extends Pick { override protected[this] def rep(x: Boolean): Boolean = x }
    |trait Direct { def show: Boolean = h; protected def h: Boolean = true }
    |final class Direct1 extends Direct { override protected def h: Boolean = false }
    |trait Private { def show: Boolean = in; private def in: Boolean = h; protected def h: Boolean = true }
    |final class Private1 extends Private { override protected def h: Boolean = false }
    |trait Top { def show: Boolean = h; protected def h: Boolean = true }
    |trait Super extends Top { override def show: Boolean = !super.show }
    |final class Super1 extends Super { override protected def h: Boolean = false }
    |trait Friend { protected def h: Boolean = true }
    |object Friend { def read(f: Friend): Boolean = f.h }
    |final class Friend1 extends Friend { override protected def h: Boolean = false }
    |trait Scoped { private[h] def h: Boolean = true }
    |final class Scoped1 extends Scoped { override private[h] def h: Boolean = false }
    |trait Nested { object in { def show: Boolean = h }; protected def h: Boolean = true }
    |final class Nested1 extends Nested { override protected def h: Boolean = false }
    |trait Bare { protected def h: Boolean }
    |trait Near { protected def h: Boolean = true }
    |trait Nearer extends Near { def peek(o: Nearer): Boolean = ??? }
    |final class Near1 extends Nearer { override protected def h: Boolean = false }
    |final case class HSemi(s: Semi)
    |final case class HMono(s: Mono)
    |final case class HBand(s: Band)
    |final case class HPick(s: Pick)
    |final case class HDirect(s: Direct)
    |final case class HPrivate(s: Private)
    |final case class HSuper(s: Super)
    |final case class HFriend(s: Friend)
    |final case class HScoped(s: Scoped)
    |final case class HNested(s: Nested)
    |final case class HBare(s: Bare)
    |final case class HNear(s: Near)
    |object U {
    |  def ask(s: Semi): Boolean = ???
    |  def make: Semi = ???
    |  def pick(s: Pick): Boolean = ???
    |  def near(o: Near): Boolean = ???
    |  def direct(s: Direct): Boolean = ???
    |  def priv(s: Private): Boolean = ???
    |  def sup(s: Super): Boolean = ???
    |  def friend(s: Friend): Boolean = ???
    |  def scoped(s: Scoped): Boolean = ???
    |  def nested(s: Nested): Boolean = ???
    |  def bare(s: Bare): Boolean = ???
    |}
    |""".stripMargin)

  private def stored(name: String): String = {
    val row = report.definitions.filter(_.name == s"h.$name").head
    if (row.unbound.isEmpty) row.size.fold("-")(_.render) else Definition.reasons(row)
  }

  private def method(name: String): String =
    report.methods.filter(_.name == s"h.$name").head.count.render

  // `Semi` and `Mono` are `op` and `many`, 4 each, 16: `rep` is read by `many` alone. `Band` and
  // `Pick` are `op`, 4: nothing below them overrides `many`; `Pick`'s own reads no `rep`, and
  // `Band`'s `rep` is code. So `ask` is one of 2 answers at each of 16 values, `make` one of the 16.
  def quiet = (List("HSemi", "HMono", "HBand", "HPick").map(stored) === List("16", "16", "4", "4"))
    .and(List("U.ask", "U.make", "U.pick").map(method) === List("2^16", "16", "16"))

  // `h` of a `Near` is shown to the classes below it alone: one value elsewhere, so 2 answers.
  def outside = (stored("HNear") === "1")
    .and(method("U.near") === "2")
    .and(method("Nearer.peek") === "?")

  private val shown = List("Direct", "Private", "Super", "Friend", "Scoped", "Nested", "Bare")

  def definitions =
    shown.map(name => stored(s"H$name")).filter(_.contains("a member hidden at a use site")) must
      haveSize(shown.size)

  def methods =
    List("direct", "priv", "sup", "friend", "scoped", "nested", "bare")
      .map(name => method(s"U.$name"))
      .distinct === List("?")

}
