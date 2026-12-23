package cardinality.analysis.inhabitation

import org.specs2.Specification

class EvidenceTransportCardinalitySpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    Identity-preserving evidence
      synthesize reflexive equality and subtyping proofs                $reflexive
      normalize repeated reflexive coercions rather than invent omega  $identity
      transport distinct binders only under an available equality proof $transport
      preserve independent values and erase duplicate proof choices    $provenance
      transport through products and arrow shapes                       $structuralTransport
      count constructor inputs without counting proofs as fresh data    $constructor
      keep subtype transport directed and provenance preserving         $subtyping
      compose subtype paths without creating identity cycles            $subtypePaths
      resolve qualified prefix evidence with the same rules              $prefix
      read a type parameter a proof fixes as the type it is fixed to     $fixing
    A proof beside a declared type
      is a bound where it is supplied                                    $declaredBound
      is none where a body or a callable asks for it unsupplied          $declaredAsked
      report two bounds of one type, and a proof handed to a callable    $declaredRefused
    A proof a goal is handed
      is read where the body built is given it                           $handed
      has no value for a callable met outside that body                  $handedAside
    Constraints and unsupported relationships
      do not merge binders without supplied evidence                     $absent
      do not use evidence mentioned only in a result                     $resultOnly
      do not use an inaccessible receiver proof                          $inaccessible
      report structural evidence endpoints as unsupported                $structuralEvidence
      enforce endpoint limits for direct solver callers                  $directSolver
      build a function through a subtype proof                           $subtypeFunction
      report an application below another type beside a callable         $appliedSubtype
      do not turn a callable returning evidence into an assumption       $callableProof
  """

  private def count(code: String, name: String = "use"): Count =
    cardinality.Compiled
      .analyze(
        List(cardinality.Compiled.Input("Evidence.scala", code))
      )
      .find(_.name == name)
      .get
      .count

  private def unsupported(code: String, reason: String) =
    count(code) must beLike {
      case Count.Unresolved(reasons) =>
        reasons.exists(_.contains(reason)) must beTrue
    }

  def reflexive =
    (count("def use[A]: A =:= A = summon[A =:= A]") === Count.Finite(1))
      .and(count("def use[A]: A <:< A = summon[A <:< A]") === Count.Finite(1))

  def identity =
    count("def use[A](x: A, ev: A =:= A, sub: A <:< A): A = ev(sub(x))") === Count.Finite(1)

  def transport =
    (count("def use[A, B](x: A)(using ev: A =:= B): B = ev(x)") === Count.Finite(1))
      .and(count("def use[A, B](x: B)(using ev: A =:= B): A = ev.flip(x)") === Count.Finite(1))

  def provenance =
    count("def use[A, B](x: A, y: B, ev: A =:= B, again: A =:= B): B = ev(x)") === Count
      .Finite(2)

  def structuralTransport =
    (count("def use[A, B](x: (A, A))(using ev: A =:= B): (B, B) = ???") === Count.Finite(4))
      .and(
        count("def use[A, B](using ev: A =:= B): A => B = a => ev(a)") === Count.Finite(1)
      )

  def constructor =
    count("class Carrier[A, B](x: A, y: B, ev: A =:= B)", "Carrier.<init>") === Count.Finite(4)

  def subtyping =
    (count("def use[A, B](x: A, ev: A <:< B): B = ev(x)") === Count.Finite(1))
      .and(count("def use[A, B](x: B, ev: A <:< B): A = ???") === Count.Finite(0))
      .and(count("def use[A, B](x: A, y: B, ev: A <:< B): B = y") === Count.Finite(2))

  def subtypePaths =
    count(
      "def use[A, B, C](x: A, ab: A <:< B, bc: B <:< C, ca: C <:< A): C = bc(ab(x))"
    ) === Count.Finite(1)

  def prefix =
    count("def use[A, B](x: A, ev: scala.=:=[A, B]): B = ev(x)") === Count.Finite(1)

  // `ev: S =:= List[A]` is passed only where `S` is `List[A]`: `use` reads `xs` as a `List[A]`,
  // its proof as the identity's one value, and counts as `direct`, either side of the proof. A
  // proof whose other side names the parameter (`S =:= List[S]`) fixes nothing: refused. As a
  // type (`F[S]`, an argument of a type constructor parameter, read by identity) `S` is `List[A]`
  // too: `boxed` counts as `boxedDirect`.
  def fixing = {
    val code = """def use[S, A](xs: S)(using ev: S =:= List[A]): Option[A] = ???
      |def flip[S, A](xs: S)(using ev: List[A] =:= S): Option[A] = ???
      |def direct[A](xs: List[A]): Option[A] = ???
      |def self[S](x: S)(using ev: S =:= List[S]): S = x
      |def boxed[F[_], S, A](b: F[S], xs: S)(using ev: S =:= List[A]): Option[A] = ???
      |def boxedDirect[F[_], A](b: F[List[A]], xs: List[A]): Option[A] = ???""".stripMargin
    (count(code) === count(code, "direct"))
      .and(count(code, "flip") === count(code, "direct"))
      .and(count(code, "self") must beLike { case Count.Unresolved(_) => ok })
      .and(count(code, "boxed") === count(code, "boxedDirect"))
      .and(count(code, "boxed") must not(beLike { case Count.Unresolved(_) => ok }))
  }

  private val declared = """class Tag(val on: Boolean)
    |class Other(val on: Boolean)
    |trait Asks[F[_]] { def ask[T](ev: Tag <:< T): F[T] }
    |class Holder[E](val ev: Tag <:< E)
    |trait Err[F[_], E] {
    |  def pure[A](a: A): F[A]
    |  def raise[A](e: E): F[A]
    |  def catches[A](a: A)(ev: Tag <:< E): F[A]
    |}
    |""".stripMargin

  private def declaring(signature: String): Count = count(s"$declared$signature = ???")

  // Each as with the bound written: `x` read as a `Tag` holds one Boolean, 2^2; an `Option[B]` to
  // an `Option[B]`, 2; one application; `t` or a `Tag` of either Boolean, 2^2; two equal proofs are
  // one. `Err.catches` is `pure(a)` or `raise` of a `Tag` built as an `E`: 1 + 2.
  def declaredBound =
    (declaring("def use[A](x: A, ev: A <:< Tag): Boolean") === Count.Finite(4))
      .and(declaring("def use[A, B](x: A, ev: A <:< Option[B]): Option[B]") === Count.Finite(2))
      .and(declaring("def use[A, B, C](x: A, b: B, ev: A <:< (B => C)): C") === Count.Finite(1))
      .and(declaring("def use[E](t: Tag, ev: Tag <:< E, ev2: Tag <:< E): E") === Count.Finite(4))
      .and(count(declared, "Err.catches") === Count.Finite(3))

  // Nothing makes a `Tag <:< E` for an E the body does not choose: none is built (0) and `f` and
  // `catches` are never called, which leaves the constants (2), `g` alone (2^4), and `pure(())` or
  // `raise(e)` (2). At `E := Tag` the proof is `Tag <:< Tag`: `pure`, `catches` and `raise` of the
  // two tags are 4. Supplied, the proof is what `f` takes: 2^(2 · 2) from `f(ev)` and `t.on`.
  def declaredAsked =
    (declaring("def use[E]: Tag <:< E") === Count.Finite(0))
      .and(declaring("def use: Tag <:< Tag") === Count.Finite(1))
      // `Tag` is not declared below `Other`: `f` is never called.
      .and(declaring("def use(f: (Tag <:< Other) => Boolean): Boolean") === Count.Finite(2))
      .and(declaring("def use[E](f: (Tag <:< E) => Boolean): Boolean") === Count.Finite(2))
      .and(
        declaring("def use[E](f: (Tag <:< E) => Boolean, g: Boolean => Boolean): Boolean") ===
          Count.Finite(16)
      )
      .and(declaring("def use[F[_], E](F: Err[F, E], e: E): F[Unit]") === Count.Finite(2))
      .and(declaring("def use[F[_]](F: Err[F, Tag]): F[Unit]") === Count.Finite(4))
      .and(
        declaring("def use[E](t: Tag, ev: Tag <:< E, f: (Tag <:< E) => Boolean): Boolean") ===
          Count.Finite(16)
      )

  // A callable may hand its argument a proof; a bounded E is below more than its proofs say; `ask` chooses its T; `Nothing` is below every E.
  def declaredRefused = {
    def refused(signature: String) =
      declaring(signature) must beLike { case Count.Unresolved(_) => ok }
    refused("def use[E](t: Tag, ev: Tag <:< E, ev2: Other <:< E): E")
      .and(refused("def use[E](f: ((Tag <:< E) => E) => Boolean): Boolean"))
      .and(refused("def use[E](h: Unit => Holder[E], f: (Tag <:< E) => Boolean): Boolean"))
      .and(refused("def use[E <: Tag](f: (E <:< Tag) => Boolean): Boolean"))
      .and(refused("def use[F[_]](x: Boolean, a: Asks[F]): F[Tag]"))
      .and(refused("def use[E](f: (Nothing <:< E) => Boolean): Boolean"))
  }

  private val records = """trait Up[E] { def up(t: Tag)(ev: Tag <:< E): E }
    |trait Pick[E] { def pick(b: Boolean)(ev: Tag <:< E): Boolean }
    |""".stripMargin

  // `ev` of the `Tag` of either Boolean `x` gives, 2^2, or of either `t.on` and `x` give, 2^(2 · 2);
  // `pick` has no use of its proof, 2^(2 · 2). From `u: Up[E]` an E is `ev` or `u.up` of either
  // `Tag`, per `t.on`: 4^2. An `Err` is its three members: `pure(a)`, `raise(e)`, and `catches` as
  // `pure(a)`, `catches(a)(ev)` or `raise` of either `Tag`: 1 · 1 · 4.
  def handed =
    (declaring("def use[E](x: Boolean): (Tag <:< E) => E") === Count.Finite(4))
      .and(declaring(records + "def use[E](x: Boolean): Up[E]") === Count.Finite(16))
      .and(declaring(records + "def use[E](x: Boolean): Pick[E]") === Count.Finite(16))
      .and(declaring(records + "def use[E](u: Up[E]): Up[E]") === Count.Finite(16))
      .and(declaring("def use[F[_], E](F: Err[F, E]): Err[F, E]") === Count.Finite(4))
      .and(declaring("def use[A, B](a: A): (A =:= B) => B") === Count.Finite(1))
      .and(declaring("def use[A, B, C](a: A): (A =:= B) => C") === Count.Finite(0))
      .and(declaring("def use[A](x: Boolean): [B] => (A =:= B) => A => B") === Count.Finite(1))

  // `ee` alone, and the constants: `EE <: E` puts no `Tag` below E. A proof composes (1) and does
  // not turn round (0). `B =:= A` makes either A a B (2). Refused: that a B below `A & C` is below
  // A, which no proof says; beside `Other <:< E` the two classes may be related, as in a chain
  // through one (`A <: Tag <: C`); a proof a callable hands its argument.
  def handedAside = {
    def refused(signature: String) = declaring(signature) must beLike {
      case Count.Unresolved(reasons) => reasons.exists(_.contains("no available proof")) must beTrue
    }
    (declaring("def use[EE <: E, E](ee: EE, f: (Tag <:< E) => E): E") === Count.Finite(1))
      .and(
        declaring("def use[EE <: E, E](ee: EE, f: (Tag <:< E) => Boolean): Boolean") ===
          Count.Finite(2)
      )
      .and(declaring("def use[A, B](x: A, f: (A =:= B) => B): B") === Count.Finite(0))
      .and(
        declaring("def use[A, B, C](ab: A <:< B, bc: B <:< C): A <:< C") === Count.Finite(1)
      )
      .and(declaring("def use[A, B](ab: A <:< B): B <:< A") === Count.Finite(0))
      .and(declaring("def use[A, C, B <: A & C](a: A): A => (B =:= A) => B") === Count.Finite(2))
      .and(refused("def use[A, C, B <: A & C]: B <:< A"))
      .and(refused("def use[E](ev: Other <:< E, f: (Tag <:< E) => Boolean): Boolean"))
      .and(refused("def use[A, C](a: A <:< Tag, c: Tag <:< C): A <:< C"))
      .and(refused("def use[A, B, R](x: A, f: ((A =:= B) => R) => R): R"))
  }

  def absent =
    count("def use[A, B](x: A): B = ???") === Count.Finite(0)

  // Nothing makes the proof, nor a B.
  def resultOnly =
    count("def use[A, B](x: A): (A =:= B, B) = ???") === Count.Finite(0)

  def inaccessible =
    count(
      "class Hidden[A, B](private val ev: A =:= B)\ndef use[A, B](x: A): B = ???"
    ) === Count.Finite(0)

  def structuralEvidence =
    unsupported(
      "def use[A, B](x: A, ev: (A, A) =:= (B, B)): B = ???",
      "free-atom or rigid-application endpoints"
    )

  def directSolver = {
    import Inhabitation.{Binding, Shape}
    val unit = Shape.Product(Nil)
    Inhabitation.count(
      List(Binding("proof", Shape.Evidence(unit, unit, equality = true))),
      unit
    ) must beLike { case Count.Unresolved(_) => ok }
  }

  // `a => a` alone.
  def subtypeFunction =
    count("def use[A, B](ev: A <:< B): A => B = a => ev(a)") === Count.Finite(1)

  def appliedSubtype =
    unsupported(
      "def use[F[_], A, B](f: Unit => F[A], ev: F[A] <:< B): B = ev(f(()))",
      "a type application below another type"
    )

  def callableProof =
    unsupported(
      "def use[A, B](x: A, proof: Unit => (A =:= B)): B = ???",
      "no available proof"
    )

}
