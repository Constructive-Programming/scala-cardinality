package cardinality.compiled

import cardinality.Compiled
import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

/** Slice S4 of the compiled front end (docs/plans/compiled-own-types.md): a member of a class reads
  * what its receivers hold. Every expected count is derived in its example's comment.
  */
class ReceiversSpec extends Specification {

  def is = s2"""
  A member of a class reads what the instance holds
    every constructor parameter is a value of the environment     $fields
    an abstract member is a capability, a concrete one nothing    $capabilities
    a class around the class or its object supplies the same      $nested
    a class in a class whose fields name nothing around it is read $inner
    a class in a class is read in full on the instance around it    $own
    a parent written in the body around the template is read      $bodyParent
    a template that inherits, or a sum, reads what it holds       $inherited
    a local definition reads the methods it is written in         $locals
    a case clause around one is the values that reach it          $clauses
    a self type narrower than the class is what the instance is   $selfTypes
    a concrete sealed class nothing extends is final              $sealedAlone
    a receiver this slice does not read is uncovered, or counted  $later
  """

  private val text =
    """package recv
      |
      |class Env[A](captured: A) { def choose(x: A, y: A): A = x }
      |final class Pair(a: Boolean, val b: Boolean) { def get: Boolean = a }
      |class Shadow[A](val x: A) { def pick(x: A): A = x }
      |class Poly[A](captured: A) { def choose[A](x: A, y: A): A = x }
      |class Derived(b: Boolean) { val twice: Boolean = b; def get: Boolean = b }
      |abstract class Cap[A] { def seed: A; def pick(): A = seed }
      |abstract class Step[A] { def seed: A; def step(a: A): A; def pick(): A = seed }
      |abstract class Log { def log(b: Boolean): Unit; def id(b: Boolean): Boolean = b }
      |abstract class Held { val flag: Boolean; def get: Boolean = flag }
      |class Outer[A](a: A) { class Inner { def x: A = a } }
      |class Holder[A](seed: A) { object In { def get: A = seed } }
      |class Base(b: Boolean) { def get: Boolean = b }
      |class Sub(c: Boolean) extends Base(c) { def more: Boolean = c }
      |trait Shown { def show(b: Boolean): Boolean }
      |class Impl(flag: Boolean) extends Shown { def show(b: Boolean): Boolean = b; def get: Boolean = flag }
      |object Single extends Shown { def show(b: Boolean): Boolean = b; def other(b: Boolean): Boolean = b }
      |abstract class Half extends Shown { def get: Boolean = true }
      |abstract final class Never extends Shown { def get: Boolean = true }
      |sealed class Closed(b: Boolean) { def get: Boolean = b }
      |trait Late { inline def late: Boolean; def now: Boolean = true; inline def soon: Boolean = late }
      |object Dead { val z: Boolean = ???; class In(b: Boolean) { def get: Boolean = b } }
      |class Host(x: Boolean) { class Part { def px: Boolean = x } }
      |object Guest { val o: Host = new Host(true); final class K extends o.Part { def g: Boolean = true } }
      |object Loc { def outer(y: Boolean): Boolean = { def inner(x: Boolean): Boolean = x; inner(y) } }
      |class LocC(z: Boolean) { def outer[A](y: A): A = { def inner(x: A): A = x; inner(y) } }
      |object Hide { def outer(x: Boolean): Boolean = { def inner(x: Boolean): Boolean = x; inner(x) } }
      |object Held {
      |  def kept(x: Boolean): Boolean = { def seed: Boolean = x; def inner(x: Boolean): Boolean = x; inner(x) }
      |  def top(x: Boolean): Boolean = { def seed: Any = x; def inner(x: Boolean): Boolean = x; inner(x) }
      |  def topOut(x: Unit => Boolean): Boolean = { def seed: Unit => Any = x; def inner(x: Boolean): Boolean = x; inner(true) }
      |  def neg(x: Boolean): Boolean = { def seed: Boolean = !x; def inner(x: Boolean): Boolean = x; inner(x) }
      |  def gone(x: Boolean): Boolean = { def seed: Boolean = throw new Exception(x.toString); def inner(x: Boolean): Boolean = x; inner(x) }
      |  def obj(x: Boolean): Boolean = { object K { def seed: Boolean = x }; def inner(x: Boolean): Boolean = x; inner(x) }
      |  def single(x: Boolean): Boolean = { val seed: x.type = x; def inner(x: Boolean): Boolean = x; inner(x) }
      |  def mid(x: Boolean): Boolean = { def m(): Boolean = { def inner(x: Boolean): Boolean = x; !x }; m() }
      |  def far(x: Boolean): Boolean = { def seed: Boolean = x; def inner(x: Boolean, seed: Boolean): Boolean = x; inner(x, x) }
      |  def caught(x: Boolean): Boolean = { def seed: Boolean = try throw new Exception(x.toString) catch { case _ => true }; def inner(x: Boolean): Boolean = x; inner(x) }
      |  def ctx(using x: Shown): Boolean = { def inner(x: Boolean): Boolean = x; inner(true) }
      |  def selfed(x: Boolean): Fn = { def seed: Boolean = x; new Fn { seed => def run(x: Boolean): Boolean = x } }
      |  def own[A](seed: A, other: A): Seeded[A] = new Seeded[A] { def seed: A = other; def g(): A = seed }
      |}
      |trait Seeded[A] { def seed: A }
      |object InLit { def outer(x: Boolean): Boolean = List(1).exists { _ => x && { def inner(x: Boolean): Boolean = x; inner(true) } } }
      |object Stat { def outer(x: Boolean): Fn = new Fn { locally(x); def run(x: Boolean): Boolean = x } }
      |object Lit { def outer(y: Boolean): Boolean = List(y).map { v => def inner: Boolean = v; inner }.head }
      |object Pat { def outer(y: Option[Boolean]): Boolean = y match { case Some(v) => def inner: Boolean = v; inner; case None => true } }
      |object PatNo { def outer(y: Option[Boolean]): Boolean = y match { case Some(_) => def inner: Boolean = true; inner; case None => true } }
      |trait POp[S, A] { def to(s: S): A }
      |class PLens[S, A](val get: S => A, val other: S => A) extends POp[S, A] { def to(s: S): A = get(s) }
      |trait POut[S, A] { def run(s: S): A }
      |object PatWhole {
      |  def wrap[S, A](o: POp[S, A]): POut[S, A] = o match {
      |    case lens: PLens[S, A] @unchecked => new POut[S, A] { def run(s: S): A = lens.get(s) }
      |    case _ => new POut[S, A] { def run(s: S): A = o.to(s) }
      |  }
      |  def same[S, A](o: POp[S, A]): POut[S, A] = o match { case p => new POut[S, A] { def run(s: S): A = p.to(s) } }
      |  def gadt[A](o: POp[A, A]): POut[A, A] = o match { case l: PLens[Int, Int] @unchecked => new POut[A, A] { def run(s: A): A = s } }
      |  def gadtDirect(o: PLens[Int, Int], s: Int): Int = s
      |}
      |final case class PPair(a: Boolean, b: Boolean)
      |final class PBox[A](val a: A, val n: Boolean)
      |final case class PGen[A](a: A, b: Boolean)
      |object PatFields {
      |  def cons(xs: List[Boolean]): Boolean = xs match { case h :: t => def g(y: Boolean): Boolean = h; g(true); case Nil => true }
      |  def consDirect(h: Boolean, t: List[Boolean], y: Boolean): Boolean = h
      |  def pair(x: PPair): Boolean = x match { case PPair(a, b) => def g: Boolean = a; g }
      |  def part(x: PPair): Boolean = x match { case PPair(a, _) => def g: Boolean = a; g }
      |  def gen(x: PGen[Unit]): Boolean = x match { case PGen(_, b) => def g: Boolean = b; g }
      |  def any(that: Any, x: Boolean): Boolean = that match { case o: PBox[?] => def g(y: Boolean): Boolean = o.n; g(x); case _ => true }
      |  def anyDirect[A](o: PBox[A], x: Boolean, y: Boolean): Boolean = o.n
      |}
      |final case class PPriv private (a: Boolean)
      |object PPriv { def zero: PPriv = new PPriv(false) }
      |final case class PHid(private val a: Boolean, b: Boolean)
      |object PatPriv {
      |  def all(x: PPriv): Boolean = x match { case PPriv(a) => def g: Boolean = a; g }
      |  def some(x: PPriv): Boolean = x match { case PPriv(true) => true; case PPriv(a) => def g: Boolean = a; g }
      |  def direct(x: PPriv): Boolean = x.a
      |  def hid(x: PHid): Boolean = x match { case PHid(_, b) => def g: Boolean = b; g }
      |  def hidDirect(x: PHid): Boolean = x.b
      |  def hidA(x: PHid): Boolean = x match { case PHid(a, _) => a }
      |  def hidOne(x: PHid): Boolean = x._1
      |}
      |object PatGen { def outer[A](y: Option[A], a: A): A = y match { case Some(_) => def inner: A = a; inner; case None => a } }
      |object PatSpace {
      |  def later(y: Option[Boolean]): Boolean = y match { case Some(true) => true; case Some(v) => def inner: Boolean = v; inner; case None => true }
      |  def rest(y: Option[Boolean]): Boolean = y match { case None => true; case _ => def inner: Boolean = y.isEmpty; inner }
      |  def lit(y: Option[Boolean]): Boolean = y match { case Some(true) => def inner: Boolean = true; inner; case _ => true }
      |  def nilFirst(xs: List[Boolean]): Boolean = xs match { case Nil => true; case h :: t => def inner: Boolean = h; inner }
      |  def nilDirect(h: Boolean, t: List[Boolean]): Boolean = h
      |}
      |sealed trait GTag[A]
      |case object GBool extends GTag[Boolean]
      |case object GUnit extends GTag[Unit]
      |object PatGadt { def get[A](t: GTag[A]): A = t match { case GBool => def inner: A = true; inner; case GUnit => () } }
      |sealed trait CTag[+A]
      |case object CBool extends CTag[Boolean]
      |object PatCov { def get[A](t: CTag[A], a: A): A = t match { case CBool => def inner: A = a; inner; case _ => a } }
      |object PatRef { def outer[A](y: Option[A], a: A): A = y match { case Some(_: Int) => def inner: A = a; inner; case _ => a } }
      |object HideHeld { def outer(x: Boolean): Boolean = { val h: Boolean = !x; def inner(x: Boolean): Boolean = h; inner(x) } }
      |class Ctor(val p: Boolean) { locally { def hc(): Boolean = p; hc() }; def this(u: Unit) = { this(true); def hs(v: Unit): Boolean = p } }
      |class CtorP(val q: Boolean)
      |object Ctor2 { def mk(p: Boolean): CtorP = new CtorP({ def hp: Boolean = p; hp }) {} }
      |object Keeps {
      |  def outer(b: Boolean): Boolean = { def seed: Boolean = b; def target(b: Boolean): Boolean = b; target(true) }
      |  def wide(b: Boolean): Boolean = { def seed: Any = b; def target(b: Boolean): Boolean = b; target(true) }
      |  def ctx(using b: Boolean): Boolean = { def target(b: Unit): Boolean = summon[Boolean]; target(()) }
      |}
      |class KF[A](val f: A) { def m(a1: A): A = a1 }
      |class KA(val n: Any) { def m(b: Boolean): Boolean = b }
      |class KT[X](val n: X) { def m(b: Boolean): Boolean = b }
      |class KTwo[X, Y](val x: X, val y: Y) { def m(b: Boolean): Boolean = b }
      |type KSw[P, Q] = KTwo[Q, P]
      |type KTwoB[A] = KTwo[Boolean, A]
      |object Passed {
      |  def alias(n: Boolean): KTwo[Any, Boolean] = new KSw[Boolean, Any](true, n) { override def m(n: Boolean): Boolean = !n }
      |  def partial(n: Boolean): KTwo[Boolean, Any] = new KTwoB[Any](n, ()) { override def m(n: Boolean): Boolean = !n }
      |  def over(n: Boolean): KTwo[Any, Boolean] = new KSw[Boolean, Any](n, true) { override def m(n: Boolean): Boolean = !n }
      |  def viaField[A](a1: A, a2: A): KF[A] = new KF[A](a1) { override def m(a1: A): A = a1 }
      |  def wideField(n: Boolean): KA = new KA(n) { override def m(b: Boolean): Boolean = !b }
      |  def wideArg(n: Boolean): KT[Any] = new KT[Any](n) { override def m(b: Boolean): Boolean = !b }
      |}
      |object For { def outer(y: Option[Boolean]): Option[Boolean] = for (v <- y) yield { def inner: Boolean = v; inner } }
      |class ForC(val o: Option[Boolean]) { for (v <- o) { def inner: Boolean = v; inner } }
      |trait Has[F[_]]
      |given Has[Option] = new Has[Option] {}
      |extension [F[_], A](fa: F[A])(using Has[F]) def foreach(f: A => Unit): Unit = ()
      |object ForX { def outer(o: Option[Boolean]): Unit = for (v <- o) { def inner: Boolean = v; inner; () } }
      |trait Fn { def run(b: Boolean): Boolean }
      |object Mk { def mk(y: Boolean): Fn = new Fn { def run(b: Boolean): Boolean = b } }
      |trait Help { def helper: Boolean = true; def get: Boolean }
      |object Hid { def mk(helper: Boolean): Help = new Help { def get: Boolean = true } }
      |object Deep { def mk(y: Boolean): Fn = new Fn { object H { def h: Boolean = y }; def run(b: Boolean): Boolean = b } }
      |object DeepHid { def mk(helper: Boolean): Fn = new Fn { object H extends Help { def get: Boolean = true }; def run(b: Boolean): Boolean = b } }
      |object Self { def mk(y: Boolean): Fn = new Fn { y => def run(b: Boolean): Boolean = b } }
      |enum Color(val rgb: Int) { case Red extends Color(1); case Green extends Color(2); def f: Boolean = true }
      |object LocalK { def f(y: Boolean): Boolean = { class K { def get: Boolean = y }; new K().get } }
      |trait Wished[A] { inline def wish: A; def get: Boolean = true }
      |trait Kept { def kept: Boolean; def get: Boolean = kept }
      |object KeptOne extends Kept { def kept: Boolean = true }
      |given shown: Shown with { def show(b: Boolean): Boolean = b }
      |class Wide(b: Boolean) { def get: Boolean = b; def more: Boolean = b }
      |class Narrow extends Wide(true) { override def more: Boolean = false }
      |sealed abstract class Fam { def get: Boolean = true }
      |case object One extends Fam
      |trait Self { self: Base => def me: Boolean = true }
      |trait SelfUnit { self: Base => def done(): Unit }
      |class Own(b: Boolean) { own => def get: Boolean = own.b }
      |class Gen[A](a: A) { g => def pick(x: A): A = g.a }
      |trait Narrowed[A] { self: Env[A] => def get: Boolean = true }
      |trait Deferred { inline val flag: Boolean; def m: Boolean = true }
      |trait Chooses { inline def choose[M](x: M, y: M): M; def m[B](a: B, b: B): B = a }
      |class Thrown(b: Boolean) { val z: Boolean = ???; def get: Boolean = b }
      |trait Member { type T; def seed: T; def get(t: T): T = t }
      |trait Bounded { type T <: AnyRef; def get(t: T): T = t }
      |class Pinned private () { type T; def get(t: T, u: T): T = t }
      |final class Fin { type T; def get(t: T, u: T): T = t; def of(b: Boolean): Boolean = b }
      |abstract class Dummied { def of(b: Boolean): Boolean }
      |object Dummies { def make[A](a: A, c: A): Dummied = new Dummied { type T; def of(b: Boolean): Boolean = b } }
      |trait WishedM { type T; inline def wish: T; def get: Boolean = true }
      |trait Kinded { type F[_]; def get(x: F[Int]): F[Int] = x }
      |trait CoKinded { type F[+X]; def none: F[Nothing]; def get: F[Int] = none }
      |trait Tau { type T[F[_]]; def of(x: T[List]): Boolean = true; def flip(b: Boolean): Boolean = b }
      |trait Typed { type T }
      |abstract class Holds extends Typed { def seed: T; final class Fixed extends Typed { def get(t: T): T = t } }
      |abstract class Twice extends Typed { abstract class Again extends Typed { def get(t: T): T = t; def both(t: T, u: Twice.this.T): Twice.this.T = u } }
      |abstract class TwiceLow extends Low { abstract class Again extends Low { def get(t: T): T = t } }
      |trait Low { type T >: Int }
      |abstract class Mixed extends Low with Typed { def get(t: T): T = t }
      |class Maker[A](a: A) { final class Two(x: A, y: A); final class Flag(b: Boolean) }
      |object Built extends Base(true) { final class Q(b: Boolean, c: Boolean) }
      |object TA { final case class P(b: Boolean); trait Base[R] { def f(p: P): R } }
      |object TB { final case class P(b: Boolean); trait Mid[R] extends TA.Base[R] { def f(p: P): R } }
      |trait Twin[R] extends TB.Mid[R] { def g(): R = ??? }
      |enum Rose { case Leaf; case Node(kids: List[Rose]); def name: String = "r"; def flag: Boolean = true }
      |enum Thorn { case Node(kids: List[Thorn]); def name: String = "t" }
      |enum Gadt[A] { case I extends Gadt[Int]; case R(e: Gadt[A]); def name(g: A => Nothing): String = "g" }
      |sealed trait Bush { def name: String = "b" }
      |sealed abstract class Opt { type M; def keep: M; def put(m: M): Boolean; def get: Boolean = put(keep); def back(m: M): Boolean = put(m) }
      |final case class ByBool(b: Boolean) extends Opt { type M = Boolean; def keep: Boolean = b; def put(m: Boolean): Boolean = m }
      |final case class ByUnit(c: Boolean) extends Opt { type M = Unit; def keep: Unit = (); def put(m: Unit): Boolean = c }
      |trait Boxed { type X; def get: X; def put(x: X): Boolean; def same(o: Boxed): Boolean = put(get) }
      |sealed abstract class Pack[A] { type M; def get(a: A): A = a }
      |final case class Plain[A](b: Boolean) extends Pack[A] { type M = A }
      |final case class Hid[A, M0](k: M0, p: M0 => A) extends Pack[A] { type M = M0 }
      |final case class Twig(kids: List[Bush]) extends Bush
      |object ExA { type T = Boolean }
      |class Exp { export ExA.T; def g(t: T): Boolean = t; final case class P(t: T) }
      |class Shell[A](a: A) {
      |  final case class Leaf(b: Boolean); final class Mark; final case class Hold(x: A)
      |  def leaf(l: Leaf): Boolean = ???; def mark(m: Mark, n: Mark): Mark = ???; def hold(h: Hold): A = ???
      |}
      |object InBody {
      |  def f(a: Boolean): Boolean = {
      |    abstract class Base { def y: Boolean = true; def t(b: Boolean): Boolean }
      |    final class Sub extends Base { def t(b: Boolean): Boolean = b }
      |    a
      |  }
      |}
      |class InClass {
      |  def f(a: Boolean): Boolean = {
      |    abstract class Base { def y: Boolean = true; def t(b: Boolean): Boolean }
      |    final class Sub extends Base { def t(b: Boolean): Boolean = b }
      |    a
      |  }
      |}
      |trait HasT[X] { type T = X }
      |class Outer2[A](val a: A) extends HasT[A] {
      |  final case class In(t: T)
      |  def pick(o: Outer2[Boolean])(i: o.In): A = ???
      |}
      |class Dead { val boom: Int = ???; final case class Leaf(b: Boolean); final class Mark }
      |final abstract class FA { final case class Leaf(b: Boolean) }
      |abstract class Boom { val z: Int = ??? }
      |class Dead2 extends Boom { final case class Leaf(b: Boolean) }
      |final class Priv private () { final case class Leaf(b: Boolean) }
      |object UseDead {
      |  def leaf(l: Dead#Leaf): Boolean = ???; def mark(m: Dead#Mark): Boolean = ???
      |  def fa(l: FA#Leaf): Boolean = ???; def d2(l: Dead2#Leaf): Boolean = ???; def priv(l: Priv#Leaf): Boolean = ???
      |}
      |""".stripMargin

  private lazy val rows = TastyFrontEndSpec.rows("Receivers.scala" -> text)

  private def entry(name: String) =
    rows.sources.flatMap(_.toOption.toList.flatMap(_.methods)).find(_.name == name).get

  private def count(name: String): Count = entry(name).count

  // `Env.choose` returns one of three As: the instance's `captured`, `x` or `y`. `Pair.get` is a
  // Boolean computed from the two the instance holds, `val` or not: 2^(2 × 2) = 16. A parameter
  // that hides a field's name hides no value: `Shadow.pick` returns `this.x` or `x`. A method's own
  // type parameter is another type than the class's of that name: `Poly.choose` cannot return
  // `captured`, 2. A row's captures are the names of what its receivers supply. A self alias
  // without a type is of the class's own type, which adds nothing: `Own.get` is a Boolean computed
  // from `b`, 2^2, and `Gen.pick` returns `a` (read through the alias) or `x`, 2.
  private def fields =
    (count("recv.Env.choose") === Count.Finite(3))
      .and(count("recv.Pair.get") === Count.Finite(16))
      .and(count("recv.Shadow.pick") === Count.Finite(2))
      .and(count("recv.Poly.choose") === Count.Finite(2))
      .and(entry("recv.Env.choose").captures === List("captured"))
      .and(entry("recv.Pair.get").captures === List("a", "b"))
      .and(count("recv.Own.get") === Count.Finite(4))
      .and(count("recv.Gen.pick") === Count.Finite(2))

  // An abstract member is whatever a subclass supplies. `Cap.pick` can only return `seed`: 1.
  // `Step.pick` returns `seed`, `step(seed)`, `step(step(seed))`, …: ω. `Log.log` builds `Unit`,
  // which every body builds without it: `id` is one of the 2^2 functions. An abstract `val` is a
  // value: `Held.get` is a Boolean computed from one Boolean, 2^2. A concrete member computes from
  // what the environment already holds: `Derived.twice` adds nothing to `get`, 2^2, and `twice`
  // itself is computed from `b`, 2^2. A deferred inline method is called from inline code alone
  // (the compiler rejects any other call): `Late.now` is one of 2 Booleans, the inline `soon` a
  // Boolean computed from `late`, 2^2. An abstract member an object implements is still what a
  // subclass supplies: `Kept.get` is computed from `kept`, 2^2.
  private def capabilities =
    (count("recv.Cap.pick") === Count.Finite(1))
      .and(count("recv.Step.pick") === Count.Countable)
      .and(count("recv.Log.id") === Count.Finite(4))
      .and(count("recv.Held.get") === Count.Finite(4))
      .and(count("recv.Derived.get") === Count.Finite(4))
      .and(count("recv.Derived.twice") === Count.Finite(4))
      .and(count("recv.Late.now") === Count.Finite(2))
      .and(count("recv.Late.soon") === Count.Finite(4))
      .and(count("recv.Kept.get") === Count.Finite(4))

  // An inner instance holds its outer one, and so does an object in a class: the one A in reach is
  // the outer class's. A class in a class is built on an instance of it: a constructor position
  // over a type parameter takes the caller's value or the instance's, so `Maker.Two` places one
  // of `x`, `y` and `a` in each of its two positions, 3^2 = 9; a ground position is its value
  // space, `Maker.Flag` 2, whatever the instance holds. An object holds no such value, parents or
  // not: `Built.Q` is its two Booleans, 2^2. An abstract type member is an atom on the instance:
  // `Member.get` returns `t` or `seed`, 2, and one of kind `F[_]` is a rigid constructor:
  // `Kinded.get` can only return `x`, 1.
  private def nested =
    (count("recv.Outer.Inner.x") === Count.Finite(1))
      .and(count("recv.Holder.In.get") === Count.Finite(1))
      .and(count("recv.Maker.Two.<init>") === Count.Finite(9))
      .and(entry("recv.Maker.Two.<init>").captures === List("a"))
      .and(count("recv.Maker.Flag.<init>") === Count.Finite(2))
      .and(count("recv.Built.Q.<init>") === Count.Finite(4))
      .and(count("recv.Member.get") === Count.Finite(2))
      .and(count("recv.Kinded.get") === Count.Finite(1))

  // A class in a class whose members are its public fields, none of a type that names a symbol of
  // the class around it, or types alone, holds nothing of the instance around it: `Shell.leaf` is
  // a Boolean computed from `l`'s one Boolean (`a` is an atom), 2^2; `Mark` has one value, so
  // `mark` is 1. A field typed by the instance's `A` is that A where the class is `this`'s own:
  // `hold` is `a` or `h.x`, 2. One typed by a type member it inherits, on another instance
  // (`Outer2.In`'s `T`, which on `o` is `o.T`, a Boolean, so `pick` returns `this.a` alone, 1),
  // means another thing on another instance: not read. Nor is one around a class that may have no
  // instance: never built (`Dead`, `Dead2` through its parent), `final abstract`, or one the site
  // may not build (`Priv`): `UseDead`'s rows were 4, 2, 4, 4, 4.
  private def inner =
    (List("leaf", "mark", "hold").map("recv.Shell." + _).map(count) ===
      List(4, 1, 2).map(Count.Finite(_)))
      .and(
        ("recv.Outer2.pick" ::
          List("leaf", "mark", "fa", "d2", "priv").map("recv.UseDead." + _))
          .map(count(_).toString)
          .must(contain(contain("a class nested in a class or a body")).forall)
      )

  // `this.C` and its fields are the instance's own. `Own.make` builds an `In` of `a` or `x`, 2;
  // `peek` reads `a` or `i.b`, 2; `trait P` is a T and a Boolean, so `same` picks one of 2 As and a
  // Boolean per `p.n`, 2^2 · 2^2 = 16; `leak`'s value is `a`, which the site has, 1. In a body the
  // case class `C`'s field is one the site may read: `g` is `a` or `c.b` per `x`, 2^2 = 4; `D`'s
  // member may read a local value the site does not see: not read. On another instance the outer
  // parameters and the members a refinement sets are that one's: `Two.other` turns the Boolean of
  // `o.v` into one, 2^2, `mine` has `this.v` alone, 1; `Set.on` has the Booleans of `o.c`, 2^2, and
  // `Set.off` `this.c` alone, 1.
  private def own = {
    val rows = TastyFrontEndSpec.rows("Own.scala" -> """package own
      |class Own[A](a: A) {
      |  final class In(val b: A); trait P { def t: A; def n: Boolean }; final class Leak { def g: A = a }
      |  def make(x: A): In = ???; def peek(i: In): A = ???; def same(p: P): P = ???; def leak(l: Leak): A = ???
      |  def body(x: Boolean): Boolean = {
      |    case class C(b: A); final class D(val b: A) { def k: Boolean = x }
      |    def g(c: C): A = ???; def h(d: D): A = ???
      |    x
      |  }
      |}
      |abstract class Two[A] {
      |  final class V(val x: A); def v: V
      |  def other(o: Two[Boolean]): Boolean = ???; def mine(o: Two[Boolean]): V = ???
      |}
      |trait Set {
      |  type T; final class C(val t: T); def c: C
      |  def on(o: Set { type T = Boolean }): Boolean = ???; def off(o: Set { type T = Boolean }): C = ???
      |}
      |""".stripMargin)
    val methods = rows.sources.flatMap(_.toOption.toList.flatMap(_.methods))
    def count(name: String) = methods.find(_.name == s"own.$name").get.count
    (List("Own.make", "Own.peek", "Own.same", "Own.leak", "Own.body.g").map(count) ===
      List(2, 2, 16, 1, 4).map(Count.Finite(_)))
      .and(count("Own.body.h").toString must contain("a class nested in a class or a body"))
      .and(
        List("Two.other", "Two.mine", "Set.on", "Set.off").map(count) ===
          List(4, 1, 4, 1).map(Count.Finite(_))
      )
  }

  // A parent written in the body around the template holds what that body's captures hold:
  // `InBody.f.Sub.t` is a Boolean computed from `b` and the captured `a`, 2^(2 × 2) (`y` is a
  // constant nothing overrides). In a class's method the parent holds the instance too: not read.
  private def bodyParent =
    (count("recv.InBody.f.Sub.t") === Count.Finite(16))
      .and(count("recv.InClass.f.Sub.t").toString must contain("a parent with constructor"))

  // A template whose inherited members are all implemented and can none be overridden holds its
  // own state alone: each inherited member computes from it. `Impl` is concrete and nothing
  // extends it (the closed world's final): `get` is a Boolean computed from `flag`, 2^2, and so is
  // `show` from `flag` and `b`, 2^(2 × 2). An object holds nothing: `Single.other` is one of the
  // 2^2 functions. A class something extends is read alike where nothing overrides a member of
  // it: `Base.get` is computed from `b`, 2^2. A template that may be extended, or is abstract,
  // reads what it inherits as it resolves it: `Half` and `Never` inherit the abstract
  // `show: Boolean => Boolean`, one of 2^2 functions, so `get` is a Boolean computed from it,
  // 2^(2^2) = 16 (`Never` is `abstract final`: it implements nothing and has no instance, and its
  // body is read as written against the abstract `show`). `Twin` inherits two abstract `f`s that
  // do not match, `TA.Base.f(TA.P)` and `TB.Mid.f(TB.P)`: each gives 2 `R`s, one per Boolean in
  // its `P`, so `g` returns one of 2 + 2 = 4 (one capability for both would give 2). A concrete
  // member a subclass overrides varies across instances, so it is a capability: `Wide.more`, which
  // `Narrow` overrides, is a Boolean beside `b`, and `get` is a Boolean computed from both,
  // 2^(2 × 2) = 16. `Sub` passes its `c` to `Base`, so what `Base` holds is `c`: `more` is a
  // Boolean computed from `c`, 2^2.
  // A sealed family or an enum is one value of its sum as a receiver: which case, and what the
  // case holds. `Fam` has the one case `One`, so `get` is one of 2 Booleans; `Color` has two
  // cases, so `f` is one of the 2^2 functions of them. The row captures the receiver as a whole.
  // A sum receiver that is not read (`Rose` is recursive) is refused, a `String` goal included:
  // the String may be any function of the receiver's ω trees, ω^ω = ε₀, which the unread sum does
  // not show (C11, decided 2026-12-03; it read ω, the String literals alone). Left uncovered, as
  // the old front end left them: `Rose.name`, a finite goal (`Rose.flag`), an enum whose only case has a recursive field (`Thorn`; the reading
  // does not show `Node(Nil)` built from nothing), a generic enum, whose case may be of one
  // instantiation alone (`Gadt`: no `Gadt[A]` but at `A = Int`, where `g` is absurd, so the count
  // is 1, not ω) and a sealed trait (`Bush`).
  // A sum's abstract type member is what each case sets it to, which the case's fields already
  // hold: `Opt` is `ByBool(b) + ByUnit(c)`, two Booleans either way, so `get`, whose signature
  // does not name `M`, is one of the 2^(2 + 2) = 16 functions of them. A signature that names it
  // (`back(m: M)`) is not read: `M` is `Boolean` in one case and `Unit` in the other. A case's
  // type parameter its parent clause does not mention is the witness each value hides: `Hid` is
  // `∃M0. (M0, M0 => A)`, so `Pack.get(a: A): A` returns `a` on a `Plain` (1) and `a` or `p(k)`
  // on a `Hid` (2), 1 × 2 = 2. A record of the receiver's own template holds its own type member,
  // apart from the receiver's: in `Boxed.same(o: Boxed)` the Booleans are `put(get)` and
  // `o.put(o.get)` (`put(o.get)` does not typecheck), so `same` is one of the 2^(2 × 2) = 16
  // functions of them.
  // An export's alias is the type it exports, no abstract type member: `Exp.T` is `Boolean`, so
  // `g` is one of the 2^2 functions and `P` holds one of 2 Booleans.
  private def inherited =
    (count("recv.Impl.get") === Count.Finite(4))
      .and(count("recv.Impl.show") === Count.Finite(16))
      .and(count("recv.Single.other") === Count.Finite(4))
      .and(count("recv.Base.get") === Count.Finite(4))
      .and(count("recv.shown.show") === Count.Finite(4))
      .and(count("recv.Fam.get") === Count.Finite(2))
      .and(count("recv.Color.f") === Count.Finite(4))
      .and(entry("recv.Color.f").captures === List("<receiver recv.Color>"))
      .and(count("recv.Half.get") === Count.Finite(16))
      .and(count("recv.Never.get") === Count.Finite(16))
      .and(count("recv.Twin.g") === Count.Finite(4))
      .and(count("recv.Wide.get") === Count.Finite(16))
      .and(count("recv.Sub.more") === Count.Finite(4))
      .and(
        count("recv.Rose.name") === Count.Unresolved(
          List(
            "not read from compiled classes yet: an enclosing sum not read: recursive type not read: recv.Rose"
          )
        )
      )
      .and(count("recv.Opt.get") === Count.Finite(16))
      .and(count("recv.Pack.get") === Count.Finite(2))
      .and(count("recv.Boxed.same") === Count.Finite(16))
      .and(count("recv.Exp.g") === Count.Finite(4))
      .and(count("recv.Exp.P.<init>") === Count.Finite(2))

  // A local method counts over its own parameters and those of the methods around it: `Loc`'s
  // `inner` is a Boolean computed from `x` and `y`, 2^(2 × 2) = 16, and `LocC`'s returns `x` or
  // `y` as the class's Boolean `z` decides, 2^2 = 4. Its captures are `y`, and `y` and `z`. A
  // member of an anonymous class, which is final, reads the same: `Mk`'s `run` is a Boolean
  // computed from `b` and the `y` of the method the instance is made in, 16; an object inside
  // such a class reads `y` too (`Deep`: a Boolean computed from it, 2^2). A parameter named like a
  // member the class inherits cannot be named inside it, and nothing holds it: `get` is one of the
  // 2 Booleans (`Hid`; `DeepHid`, where an object in the class inherits it).
  // A parameter a nearer scope binds again is out of the definition's reach and adds nothing
  // (`Hide`: `inner` is a Boolean computed from its own `x`, 2^2; the row still lists `x`, as the
  // old front end does; `Self`'s `run` 2^2, the self alias `y` hiding the parameter). A definition
  // the inner one sees that is the hidden parameter keeps it a value (`Held.kept`: `seed` is the
  // outer `x`, so `inner` computes from two Booleans, 2^(2 × 2) = 16; `Keeps.outer` the same); at
  // a type with one value it shows nothing (`Held.top`, `Keeps.wide`, 4; `Held.topOut`, whose
  // `Unit => Any` shows a body no more, `x` alone, 2^2 = 4). A parent call passing
  // it to a field reads the field's type as the call sees it: `Passed.viaField`'s `f: A` of
  // `KF[A]` holds the outer `a1`, so `m` returns its own `a1`, the outer one or `a2`, 3; a field
  // typed `Any`, written or as `KT[Any]`'s `X`, shows nothing (`wideField`, `wideArg`: `m` of `b`
  // alone, 4). Through an alias the field is the class's (`KSw[P, Q] = KTwo[Q, P]`): `alias` and
  // `partial` pass `n` to a Boolean field, which keeps it beside `m`'s own `n`, 2^(2 × 2) = 16;
  // `over` passes it to the `Any` field, 4. In a `throw` it
  // supplies nothing (`Held.gone`, 4). Any other reading is left: `!x` (`Held.neg`, `HideHeld`),
  // an object reading `x` (`Held.obj`), a singleton of it, which is `x` again at another type
  // (`Held.single`), a method the definition is in, which it may call (`Held.mid`: `m()` is `!x`),
  // an alias the definition cannot name (`Held.far`, `Held.selfed`), a `throw` a `try` may catch
  // (`Held.caught`); a contextual parameter, which search reaches whatever hides its name, is left
  // too (`Held.ctx`, `Keeps.ctx`). `Held.own`'s `g` sees the member `seed`, not the parameter: it
  // returns `other`, the one A left, 1. Neither a function literal the definition is in, which it
  // cannot name, nor an expression statement holds anything for it (`InLit`, `Stat`: 2^2 each).
  // A function literal's parameter is a parameter (`Lit`: `v` and `y`, 2^(2 × 2)). A case clause
  // matching a parameter reads it as the values that reach the clause: its pattern's less the
  // earlier clauses' (`PatNo`: `y`, a `Some` there, is its field, 2^2; `PatSpace.later`: `Some(v)`
  // after `Some(true)`, `v` is `false`, 2^1; `rest`: `_` after `None`, a `Some`, 2^2; `lit`:
  // `Some(true)`, one value, 2^1; `nilFirst`: `h :: t` after `Nil`, `(h, t)`). Its type equations
  // hold in its body (`PatGadt`: `GBool` on `GTag[A]`, `A` is `Boolean`, 2; `PatGen`: `Some(_)` at
  // `Option[A]`'s own argument adds none, `a` or `y`'s field, 2; `PatRef`: a test on an `A` adds
  // none, 2); a bound one adds is left (`PatCov`, `A >: Boolean`). A generator's
  // binder is left (`For`, `ForC`; `ForX` through an extension `foreach` with a `using` clause). A
  // definition in a class-body statement reads the instance as a member does (`Ctor`: `hc`
  // returns `p` or not, 2^2); one in a parent's argument, outside the instance (`Ctor2`), or a
  // secondary constructor's body, whose call fixes the fields, is left. A member of a local class
  // nothing extends reads the captures as an anonymous class's does (`LocalK`: a Boolean computed
  // from `y`, 2^2). A binder of a clause's whole pattern on a parameter it captures, at a type
  // below the parameter's, is that parameter at the pattern's type, adding no type equation
  // (`PatWhole.wrap`'s first case: `lens.get(s)` or `lens.other(s)`, `lens.to` being `get` in the
  // closed world, 2; its second, `o.to(s)`, 1; `same`: `p.to(s)`, 1). A pattern type that is not
  // below the parameter's may add one (`gadt`: `PLens[Int, Int]` on `POp[A, A]`, so `A` is `Int`:
  // `gadtDirect`). A case
  // class's own extractor binding every field is the parameter as those fields together: `Pat`'s
  // `Some(v)` on `y` is `v`, a Boolean of one Boolean, 2^2; `h :: t` on `xs` is `(h, t)`, as
  // `consDirect` reads them beside `y`; `PPair(a, b)`, a Boolean of two Booleans, 2^4. A field left
  // unbound is still read, through the parameter: `part` is `pair`'s 2^4, and `gen`'s `PGen[Unit]`
  // is a Unit and a Boolean, 2^2. A type a pattern binds (`PBox[?]`'s `_$1`) is a type
  // of its own, as a method's type parameter is (`anyDirect`). A case class rule B reads by its
  // builders is not read by its fields' types, which may hold values no builder makes: `PPriv`'s
  // constructor is private and its one factory builds `PPriv(false)`, one value, so `PatPriv.all`'s
  // `g`, under a clause taking every `PPriv`, is a Boolean of one value, 2^1, as `direct` (not
  // 2^2, `a` read as any Boolean). `some`'s second clause takes some `PPriv`s only: not read. `PHid`
  // has a private field `a`, yet the compiler gives the case class a public `_1` returning it and
  // the extractor selects it (`hidA` and `hidOne` compile outside the class): the site observes
  // `a` and `b`, so `PHid` is 2 × 2 = 4 values, `hidDirect` one of 2^4 = 16, and `hid`'s `g`,
  // under a clause taking every `PHid` and bound to its `b`, the same 2^4 = 16.
  private def left(name: String) = count(name) match {
    case Count.Unresolved(List(reason)) =>
      reason.stripPrefix(s"${TastyFrontEnd.Uncovered}: ").takeWhile(_ != ':')
    case other => other.toString
  }

  // The case clauses around a local definition (the comment above `locals`).
  private def clauses = {
    val refines = "a pattern of an enclosing case clause that may refine a type"
    (count("recv.PatNo.outer.<case#1>.inner") === Count.Finite(4))
      .and(left("recv.PatCov.get.<case#1>.inner") === refines)
      .and(
        List(
          "PatRef.outer",
          "PatSpace.later",
          "PatSpace.rest",
          "PatSpace.lit",
          "PatGadt.get"
        ).map(n => count(s"recv.$n.<case#1>.inner")) === List(2, 2, 4, 2, 2).map(
          Count.Finite(_)
        )
      )
      .and(count("recv.PatGen.outer.<case#1>.inner") === Count.Finite(2))
      .and(count("recv.Pat.outer.<case#1>.inner") === Count.Finite(4))
      .and(count("recv.PatFields.cons.<case#1>.g") === count("recv.PatFields.consDirect"))
      .and(count("recv.PatFields.pair.<case#1>.g") === Count.Finite(16))
      .and(count("recv.PatFields.part.<case#1>.g") === Count.Finite(16))
      .and(count("recv.PatFields.gen.<case#1>.g") === Count.Finite(4))
      .and(count("recv.PatFields.any.<case#1>.g") === count("recv.PatFields.anyDirect"))
      .and(count("recv.PatPriv.all.<case#1>.g") === count("recv.PatPriv.direct"))
      .and(count("recv.PatPriv.all.<case#1>.g") === Count.Finite(2))
      .and(
        left("recv.PatPriv.some.<case#1>.g") === "a value a case clause around leaves not read"
      )
      .and(count("recv.PatPriv.hid.<case#1>.g") === Count.Finite(16))
      .and(count("recv.PatPriv.hidDirect") === Count.Finite(16))
      .and(
        List(
          "recv.PatWhole.wrap.<case#1>.<new#1>.run",
          "recv.PatWhole.wrap.<case#2>.<new#1>.run",
          "recv.PatWhole.same.<case#1>.<new#1>.run"
        ).map(count) === List(2, 1, 1).map(Count.Finite(_))
      )
      .and(
        count("recv.PatWhole.gadt.<case#1>.<new#1>.run") === count("recv.PatWhole.gadtDirect")
      )
  }

  private def locals = {
    (count("recv.Loc.outer.inner") === Count.Finite(16))
      .and(count("recv.LocC.outer.inner") === Count.Finite(4))
      .and(entry("recv.Loc.outer.inner").captures === List("y"))
      .and(entry("recv.LocC.outer.inner").captures === List("y", "z"))
      .and(count("recv.Hide.outer.inner") === Count.Finite(4))
      .and(entry("recv.Hide.outer.inner").captures === List("x"))
      .and(count("recv.Held.kept.inner") === Count.Finite(16))
      .and(count("recv.Held.top.inner") === Count.Finite(4))
      .and(count("recv.Held.topOut.inner") === Count.Finite(4))
      .and(count("recv.Held.gone.inner") === Count.Finite(4))
      .and(
        List(
          "recv.Held.neg.inner",
          "recv.Held.obj.inner",
          "recv.Held.single.inner",
          "recv.Held.mid.m.inner",
          "recv.Held.far.inner",
          "recv.Held.selfed.<new#1>.run",
          "recv.Held.caught.inner",
          "recv.HideHeld.outer.inner"
        ).map(left(_) === "a capture a nearer scope binds again, held by other code")
          .reduce(_ and _)
      )
      .and(left("recv.Held.ctx.inner") === "a contextual capture a nearer scope binds again")
      .and(count("recv.Held.own.<new#1>.g") === Count.Finite(1))
      .and(count("recv.InLit.outer.<block#1>.<lambda#1>.<block#1>.inner") === Count.Finite(4))
      .and(count("recv.Stat.outer.<new#1>.run") === Count.Finite(4))
      .and(count("recv.Lit.outer.<block#1>.<lambda#1>.inner") === Count.Finite(16))
      .and(count("recv.Mk.mk.<new#1>.run") === Count.Finite(16))
      .and(entry("recv.Mk.mk.<new#1>.run").captures === List("y"))
      .and(count("recv.LocalK.f.K.get") === Count.Finite(4))
      .and(count("recv.Hid.mk.<new#1>.get") === Count.Finite(2))
      .and(count("recv.Deep.mk.<new#1>.H.h") === Count.Finite(4))
      .and(count("recv.DeepHid.mk.<new#1>.H.get") === Count.Finite(2))
      .and(count("recv.Self.mk.<new#1>.run") === Count.Finite(4))
      .and(count("recv.Ctor.<block#1>.hc") === Count.Finite(4))
      .and(left("recv.Ctor.<init#1>.hs") === "a definition in a constructor's body")
      .and(left("recv.Ctor2.mk.<block#1>.hp") === "a definition in a constructor's body")
      .and(count("recv.Keeps.outer.target") === Count.Finite(16))
      .and(count("recv.Keeps.wide.target") === Count.Finite(4))
      .and(
        List("viaField", "wideField", "wideArg", "alias", "partial", "over")
          .map(n => count(s"recv.Passed.$n.<new#1>.m")) === List(3, 4, 4, 16, 16, 4).map(
          Count.Finite(_)
        )
      )
      .and(left("recv.Keeps.ctx.target") === "a contextual capture a nearer scope binds again")
      .and(
        left("recv.For.outer.<lambda#1>.inner") === "a binder of an enclosing for-comprehension"
      )
      .and(left("recv.ForC.<lambda#1>.inner") === "a binder of an enclosing for-comprehension")
      .and(
        left(
          "recv.ForX.outer.<lambda#1>.inner"
        ) === "a binder of an enclosing for-comprehension"
      )
  }

  // `this` of a class with a self type is an instance of that type too.
  // - `Above.m`: an instance is a `Low`, which holds `z`; one of 2^(z, b) — 2^4 = 16. `Above.f`
  //   takes an `F[Unit]` and may apply `z` alone to nothing: 2^2 = 4 for a Boolean.
  // - `Mixed.m`: both `flag` and `own` are abstract, 2^(2 · 2) = 16; `Mixed.own`: from `flag`, 4.
  // - `Applied.pair`: `a` of the `Seed[A]` or `b` — 2.
  // - `State.m`: a `Kept(b, c)`, 2^4 = 16. `Family.m`: `One` alone extends it — 2^2 = 4.
  // Refused: `Shares`, whose `flag` both declare; `Secret`, whose state only its own class reads;
  // `Typed`, whose `T` is each instance's own; `Fixed`, whose argument is no parameter.
  private def selfTypes = {
    val rows = Compiled
      .analyze(Compiled.inputs("Self.scala" -> """
        |trait Above[F[_]] { self: Low[F] =>
        |  def m(b: Boolean): Boolean = ???
        |  def f(x: F[Unit]): Boolean = ???
        |}
        |trait Low[F[_]] extends Above[F] { def z: Boolean }
        |trait Flag { def flag: Boolean }
        |trait Mixed { self: Flag => def m: Boolean = ???; def own: Boolean }
        |trait Seed[A] { def a: A }
        |trait Applied[A] { self: Seed[A] => def pair(b: A): A = ??? }
        |trait State { self: Kept => def m: Boolean = ??? }
        |class Kept(val b: Boolean, val c: Boolean) extends State
        |sealed trait Family { self: Top => def m(b: Boolean): Boolean = ??? }
        |sealed trait Top extends Family
        |object One extends Top
        |trait Shares { self: Flag => def flag: Boolean; def m: Boolean = ??? }
        |trait Secret { self: Hides => def m: Boolean = ??? }
        |class Hides(b: Boolean) extends Secret { def got: Boolean = b }
        |trait Typed { self: Holds => def m: Boolean = ??? }
        |trait Holds { type T; def t: T }
        |trait Fixed { self: Seed[Int] => def m: Boolean = ??? }
        |""".stripMargin))
      .map(entry => entry.name -> entry.count)
      .toMap
    val expected = Map[String, Count](
      "Above.m" -> Count.Finite(16),
      "Above.f" -> Count.Finite(4),
      "Mixed.m" -> Count.Finite(16),
      "Mixed.own" -> Count.Finite(4),
      "Applied.pair" -> Count.Finite(2),
      "State.m" -> Count.Finite(16),
      "Family.m" -> Count.Finite(4)
    )
    val refused = List("Shares", "Secret", "Typed", "Fixed")
    (expected.map((name, _) => name -> rows(name)) === expected).and(
      refused.map(name => rows(s"$name.m")) === refused.map(name =>
        Count.Unresolved(
          List(s"${TastyFrontEnd.Uncovered}: an enclosing class with a self type: $name")
        )
      )
    )
  }

  // `Alone` and `Under` are the only classes of their instances: `Alone.m` reads `a` and `b`, 2^4,
  // `rec` reads `x.a`, 2^2, and `Priv.m`, in the class that builds it, reads `a` and `b`, 2^4.
  // `Top` is a sum of itself and `Under`: not read.
  private def sealedAlone = {
    val rows = Compiled
      .analyze(Compiled.inputs("Sealed.scala" -> """
        |sealed class Alone(val a: Boolean) { def m(b: Boolean): Boolean = ??? }
        |sealed class Priv private (val a: Boolean) { def m(b: Boolean): Boolean = ??? }
        |sealed class Top(val a: Boolean) { def m(b: Boolean): Boolean = ??? }
        |class Under(val c: Boolean) extends Top(c)
        |def rec(x: Alone): Boolean = ???
        |def recTop(x: Top): Boolean = ???
        |""".stripMargin))
      .map(entry => entry.name -> entry.count)
      .toMap
    def refused(name: String, why: String) =
      rows(name) === Count.Unresolved(List(s"${TastyFrontEnd.Uncovered}: $why: Top"))
    (rows("Alone.m") === Count.Finite(16))
      .and(rows("Priv.m") === Count.Finite(16))
      .and(rows("rec") === Count.Finite(4))
      .and(refused("Top.m", "an enclosing concrete sealed class or enum case"))
      .and(refused("recTop", "a capability record of a sealed class"))
  }

  // What S4's first step leaves, each row uncovered for its own reason: a parent of the module with constructor parameters or in
  // a class (its members may read state the class's own code may not); an enum case (`Closed` is sealed and extended by nothing: `get` reads `b`, 4); a self
  // type whose class keeps a constructor parameter to itself; a deferred inline member whose type a value of the scope may empty
  // (`Wished.wish: A`; one built from nothing is dropped: `Deferred.m` and `Chooses.m` count 2, as
  // if it were absent); an abstract
  // type member of a class only its own scope may extend, whose types are those
  // the program picks, where a member names it (`Fin.of` and the anonymous class's `of` name none:
  // the 2^2 functions of `b`), a bounded one two enclosing instances hold (an unbounded one is an atom of
  // each instance: `Twice.Again.get` returns `t`, `both` returns `u`, 1 each), one another
  // declaration bounds, and
  // `this.T` of a fixed class, which holds no type member of its own, inside one that holds it.
  // (`Bounded.get` is read now: `T <: AnyRef` says nothing of the values, so it returns `t`, 1.)
  // A class whose construction always throws is never built, so no call of its `get` returns
  // (`Thrown.get`, 1), and a class a static object encloses is built without the object
  // (`Dead.In.get`, one of the 2^2 functions of `b`; register D26). A goal with one value has
  // one implementation whatever the receivers hold: `SelfUnit.done` is 1 beside its self type.
  private def later = {
    val expected = List(
      "Guest.K.g" -> "a parent with constructor parameters or in a class",
      "Closed.get" -> "Finite(4)",
      "Wished.get" -> "a deferred inline member whose type may be empty",
      "Dead.In.get" -> "Finite(4)",
      "Self.me" -> "an enclosing class with a self type",
      "Narrowed.get" -> "an enclosing class with a self type",
      "Deferred.m" -> "Finite(2)",
      "Chooses.m" -> "Finite(2)",
      "SelfUnit.done" -> "Finite(1)",
      "Thrown.get" -> "Finite(1)",
      "Bounded.get" -> "Finite(1)",
      "CoKinded.get" -> "an abstract type member that is an alias, variant, or of another kind",
      // `T` of kind `F[_[_]]` is not read: only a member that names it is refused.
      "Tau.of" -> "an abstract type member that is an alias, variant, or of another kind",
      "Tau.flip" -> "Finite(4)",
      "Pinned.get" -> "an abstract type member of a class no class written elsewhere extends",
      "Fin.get" -> "an abstract type member of a class no class written elsewhere extends",
      "Fin.of" -> "Finite(4)",
      "Dummies.make.<new#1>.of" -> "Finite(4)",
      "WishedM.get" -> "a deferred inline member whose type may be empty",
      "Holds.Fixed.get" -> "a type",
      "Twice.Again.get" -> "Finite(1)",
      "Twice.Again.both" -> "Finite(1)",
      "TwiceLow.Again.get" -> "a bounded abstract type member two enclosing instances hold",
      "Mixed.get" -> "an abstract type member another declaration of its name bounds or hides",
      "Rose.flag" -> "an enclosing sum not read",
      "Thorn.name" -> "an enclosing sum not read",
      "Gadt.name" -> "a sealed subtype that does not pass its own parameters to its parent",
      "Bush.name" -> "an enclosing sum not read",
      "Opt.back" -> "a type"
    )
    val prefix = s"${TastyFrontEnd.Uncovered}: "
    expected.map { (name, _) =>
      count(s"recv.$name") match {
        case Count.Unresolved(List(reason)) => reason.stripPrefix(prefix).takeWhile(_ != ':')
        case other                          => other.toString
      }
    } === expected.map(_._2)
  }

}
