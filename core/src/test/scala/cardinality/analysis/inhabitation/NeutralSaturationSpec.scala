package cardinality.analysis.inhabitation

import cardinality.Exactly
import cardinality.analysis.InventoryFixtures
import org.specs2.Specification
import org.specs2.execute.Result

// Elimination of supplied sum- and ground-valued callables (design/capabilities.md C10) and the
// restricted ω-saturation (C11 as SYNTHESIS D-capabilities and crosscheck X3 restrict it). Every
// fixture is valid Scala 3.9.0 (compiled with scalac: probes/b4/spec sums1, c11, probes/b4fix/spec
// sat, low and keys, probes/b4fix2/spec c11 and named; the c11 fixture extends research/xprobe/c11).
// Each count is derived in the comment above its check.
class NeutralSaturationSpec extends Specification with InventoryFixtures {
  import Inhabitation.Count

  def is = s2"""
    Neutrals eliminated once per argument tuple and path (C10)
      an outer observation's cases enable the inner one             $composed
      a write reads the cases of the read it shares an argument with $fromFunctions
      a prism's modify and replace                                  $prism
      an argument a producer builds is a neutral argument too       $builtArgument
      a Boolean result is a two-valued case                         $ground
      an absurd case collapses to one                               $absurdCase
      closed values are split at once, after the open sums         $closedAtOnce
      closed values are split with the results of the calls         $closedAfterCalls
      neutrals are told apart by structure, not by spelled names    $structuredKeys
      an argument of a sum type is each of its cases                $sumArgument
      an argument built from a ground value is one for each literal $literals
    Infinitely many arguments, by the cases the calls take
      a producer cycle feeds the arguments                          $unbounded
      a sequence argument is one of every length                    $sequenceArgument
      a sequence result is empty or not                             $sequenceResult
      cases count the same however their sum nests                  $nestedCases
      cases that may all give nothing leave a sibling empty         $siblingZero
    Argument spaces not enumerated keep a reason
      the cases feed back the callable's own argument               $payloadCycle
      a higher-order argument keeps the opaque reason               $higherOrder
      an argument type a lower bound builds is not enumerated       $lowerBoundArgument
      an argument type a polymorphic member builds is not enumerated $polymorphicArgument
      values or cases too many to split are not enumerated          $tooMany
      a record's callable is named by its field                     $recordField
      a callable is named by its source name, whatever it spells    $sourceNames
    ω with reasons elsewhere (C11, restricted by X3)
      a reason-free cycle beside a reasoned producer is refused     $reasonedCycle
      the same below a split and below a product                    $vouchedBelow
      a branch absurd only through a reasoned rule is never ω       $branchAbsurd
      a context absurd through a reasoned rule is never ω           $reasonedAbsurd
      a cycle through a polymorphic instantiation is never ω        $quotientCycle
    The same shapes without reasons (X3's controls)
      a reason-free cycle in a consistent branch                    $branchCycle
      a branch the solver proves absurd collapses                   $branchAbsurdPlain
      an empty sibling empties the product                          $siblingEmpty
  """

  override protected def path = "Sums.scala"

  private lazy val sums = rows("""package sums1
    |final class FF[S, T, A, B](read: S => Either[T, A], write: (S, B) => T)
    |object U {
    |  def compose[S, A, B](outer: S => Option[A], inner: A => Option[B]): S => Option[B] =
    |    s => outer(s).flatMap(inner)
    |  def modify[S, T, A, B](tear: S => Either[T, A], mend: B => T, f: A => B): S => T =
    |    s => tear(s).fold(identity, a => mend(f(a)))
    |  def replace[S, T, A, B](tear: S => Either[T, A], mend: B => T, b: B): S => T =
    |    s => tear(s).fold(identity, _ => mend(b))
    |  def rebuilt[S, A, B](pick: S => Option[A], mend: B => S, b: B): S => S = s => s
    |  def choose[A](a: A, b: A, p: A => Boolean): A = if p(a) then a else b
    |  def flag[A](a: A, p: A => Boolean): Boolean = p(a)
    |  def many[A](x: A, y: A, z: A, w: A, a: (A, A) => Boolean, b: (A, A) => Boolean, c: (A, A) => Boolean, d: (A, A) => Boolean, e: (A, A) => Boolean): Boolean = a(x, y)
    |  def beside[A](s: String, e: Either[A, A]): Boolean = e.isLeft
    |  def asked[A](s: String, f: A => Boolean, x: A, y: A): Boolean = f(x)
    |  def told2(s: String, p: Boolean, q: Boolean): Boolean = p
    |  def later[A](s: String, f: A => Boolean, x: A, y: A): Unit => Boolean = _ => f(x)
    |  def cases[A, B](s: String, f: A => Either[B, B], g: B => Boolean, x: A): Boolean = true
    |  def curried(s: String): Boolean => Boolean = identity
    |  def listed(e: Option[List[String]]): Boolean = e.isEmpty
    |  def tagged[A](e: Option[(List[String], A)]): Boolean = e.isEmpty
    |  def right[A, B](p: A => Either[Nothing, B], a: A): B = p(a) match { case Right(b) => b }
    |  def first[S, A](s: S, step: S => S, test: S => Option[A]): Option[A] = test(s)
    |  def again[S](p: S => Option[S], s: S): Option[S] = p(s)
    |  def literal[A](g: A => Int, h: Int => A, a: A): Int = g(a)
    |  def lists[A, B](p: List[A] => Option[B], a: A): Option[B] = p(Nil)
    |  def told[A](p: List[A] => Boolean, a: A): Boolean = p(Nil)
    |  def four[S, A, B, C, D](s: S, step: S => S, p: S => Either[Either[A, B], Either[C, D]]): Boolean = true
    |  def head[S, A](s: S, step: S => S, p: S => List[A]): A = p(s).head
    |  def headOption[S, A](s: S, step: S => S, p: S => List[A]): Option[A] = p(s).headOption
    |  def higher[A, B](p: (A => A) => Option[B]): Option[B] = p(identity)
    |}
    |""".stripMargin)

  // Memo E3: outer(s) None gives None (1); Some(a) enables inner(a): None (1), Some(b) — None or
  // Some(b) (2) — so 1 · (1 · 2) = 2: λs. None and λs. outer(s).flatMap(inner).
  def composed = sums("sums1.U.compose") === Count.Finite(2)

  // Memo E5: `S ⇒ Either[T, A]` is `read` (each case rebuilt: 1); `(S, B) ⇒ T` gives t or write(s, b)
  // when read(s) is Left(t), write(s, b) when Right (2) — 2.
  def fromFunctions = sums("sums1.FF.<init>") === Count.Finite(2)

  // modify: Left(t) gives t; Right(a) gives mend(f(a)) — 1. replace: Left(t) gives t or mend(b) (2),
  // Right gives mend(b) (1) — 2.
  def prism =
    counted(sums)(1 -> "sums1.U.modify", 2 -> "sums1.U.replace")

  // The S values are s and mend(b), so pick(s) and pick(mend(b)) are both cased on: each of the four
  // case combinations answers s or mend(b) — 2^4 = 16.
  def builtArgument = sums("sums1.U.rebuilt") === Count.Finite(16)

  // choose: a or b for each of the four values of (p(a), p(b)) — 16. flag: true, false, p(a), !p(a).
  def ground =
    counted(sums)(16 -> "sums1.U.choose", 4 -> "sums1.U.flag")

  // p(a) is Left(_: Nothing), absurd (1), or Right(b), answered by b (1) — 1.
  def absurdCase = sums("sums1.U.right") === Count.Finite(1)

  // Five predicates at the 4 · 4 pairs of A are 80 Booleans: 2^80 inputs, a Boolean for each. An
  // open sum is split before a String beside it: a Boolean for each of 2 · ω inputs is 2^(ω + ω),
  // ωⁿ. A Boolean for None and one for each of infinitely many lists is 2^(1 + ε₀), one ε₀ whether
  // the sum is closed or not (owner ruling 2026-12-28).
  def closedAtOnce =
    counted(sums)(
      Count.Symbolic(NaturalSyntax.pow(2, NaturalSyntax.pow(2, 80))) -> "sums1.U.many",
      Count.Power -> "sums1.U.beside",
      Count.Epsilon -> "sums1.U.listed sums1.U.tagged"
    )

  // `asked` may use s, f(x) and f(y), as `told2` may s, p and q: a Boolean for each of 4ω inputs is
  // 2^(4ω), ωⁿ, inside a function it gives (`later`) too. In `cases` f(x) is one of two Bs, each
  // with its g(b): 2^(2ω) for both. Not split with s, the calls would leave (2^4)^ω = ω. A function
  // it gives has its own argument: 2^2 of them for each String, 4^ω = ω.
  def closedAfterCalls =
    counted(sums)(
      Count.Power -> "sums1.U.asked sums1.U.told2 sums1.U.later sums1.U.cases",
      Count.Countable -> "sums1.U.curried"
    )

  // Memo A14: test(s), test(step(s)), … are infinitely many calls, each None or Some. For each of
  // the infinitely many ways to take these, None or one of the values given: where infinitely many
  // calls give one, ω answers. So ω^ω, which is ε₀ (owner ruling 2026-12-26).
  def unbounded = sums("sums1.U.first") === Count.Epsilon

  // p at Nil, List(a), List(a, a), …: ω^ω for the Option, as above. A Boolean at every length is
  // one of 2^ω = ω supplies, and a Boolean for each of these is 2^ω = ω.
  def sequenceArgument =
    counted(sums)(Count.Epsilon -> "sums1.U.lists", Count.Countable -> "sums1.U.told")

  // 4^ω = ω ways to take the four cases, a Boolean for each: 2^ω = ω. Two cases taken at each of two
  // levels would be ω^ω.
  def nestedCases = sums("sums1.U.four") === Count.Countable

  // Where every call gives Nil there is no A; None is always an answer, and a call that gives an A
  // is one of infinitely many.
  def sequenceResult =
    counted(sums)(0 -> "sums1.U.head", Count.Epsilon -> "sums1.U.headOption")

  // p(s) binds an S in its Some case, which p takes again.
  def payloadCycle =
    refused(sums("sums1.U.again"), "sum elimination over an unbounded argument space: p")

  // g's arguments are a and h(n) for every Int literal n, 2^32 + 1 of them: an Int for each choice
  // of as many Ints, (2^32)^((2^32)^(2^32 + 1)) = 2^(2^(2^37 + 37)).
  def literals = sums("sums1.U.literal").render === "2^(2^137438953509)"

  def higherOrder =
    refused(
      sums("sums1.U.higher"),
      "Elimination of an opaque sum-producing callable is unsupported"
    )

  // `x` and `y` are named so that the old string keys of q(x, c) and q(a, y) were one string —
  // `(input/<scope>:a,input/<scope>:b,input/<scope>:c)` — and one neutral went unsplit
  // (2^(2^15)). Four A values make 16 neutrals q(·, ·), each Boolean answered per case: 2^(2^16),
  // as for the plainly named twin.
  def structuredKeys = {
    val head = "package keys\nobject U {\n  "
    val scope = s"Keys.scala:${head.length}"
    val code = head +
      s"def odd[A](q: (A, A) => Boolean, a: A, `a,input/$scope:b`: A, c: A, " +
      s"`b,input/$scope:c`: A): Boolean = true\n" +
      "  def plain[A](q: (A, A) => Boolean, a: A, x: A, c: A, y: A): Boolean = true\n}\n"
    val found = counts("Keys.scala" -> code)
    (found("keys.U.odd") === found("keys.U.plain"))
      .and(found("keys.U.plain").render === "2^(2^16)")
  }

  private lazy val sat = rows("""package sat
    |trait Wrap[F[_]] { def wrap[M](m: M): F[M] }
    |trait Lift[F[_]] { def lift[M](m: M): F[M] }
    |type Seven[A, B] = Either[Either[A, Option[A]], Either[Either[B, Option[B]], Either[List[A], A]]]
    |final class Picker[S, A](val pick: S => Option[A], val mend: A => S)
    |object U {
    |  def lowOption[A, B >: Option[A]](p: B => Boolean, a: A): Boolean = true
    |  def lowPair[A, B >: (A, A)](p: B => Boolean, a: A): Boolean = true
    |  def built[F[_], A](w: Wrap[F], p: F[A] => Boolean, a: A): Boolean = true
    |  def optArg[A](p: Option[A] => Boolean, a: A): Boolean = true
    |  def loop[F[_], A](k: Lift[F], g: F[A] => A, a: A): F[A] = k.lift(a)
    |  def cases[S, A, B, C, D](s: S, step: S => S, p: S => Either[Seven[A, B], Either[C, D]]): Boolean = true
    |  def values[A, B](p: (A, Byte) => Option[B], a: A): Boolean = true
    |  def field[S, A](inner: Picker[S, A], s: S): Option[A] = None
    |}
    |""".stripMargin)

  // p's arguments are the Option[A] terms None and Some(a): a Boolean of two Booleans, 2^4 = 16.
  def sumArgument = sat("sat.U.optArg") === Count.Finite(16)

  // B's values are built through its lower bound (None, Some(a); (a, a)): 16 and 4 in truth.
  def lowerBoundArgument =
    counted(sat)(
      "sum elimination over an argument space not enumerated: p" -> "sat.U.lowOption sat.U.lowPair"
    )

  // wrap at M := A builds an F[A], p(wrap(a)): 4 in truth, but an instantiation is no neutral this
  // enumerates.
  def polymorphicArgument =
    refused(sat("sat.U.built"), "sum elimination over an argument space not enumerated: p")

  // An Option[B] for each of the 256 Bytes is 256 calls, each a split. The sum has eight open cases.
  def tooMany =
    counted(sat)(
      "sum elimination over an argument space not enumerated: p" -> "sat.U.values sat.U.cases"
    )

  // pick's Some(a) reaches mend's S, which pick takes again; the reason names the callable as the
  // record field it is read from: `inner`'s first field.
  def recordField =
    refused(sat("sat.U.field"), "sum elimination over an unbounded argument space: inner#0")

  private lazy val named = rows("""package named
    |object U {
    |  def again[S](`te:st`: S => Option[S], s: S): Option[S] = None
    |  def low[A, B >: Option[A]](`g:h`: B => Boolean, a: A): Boolean = true
    |}
    |""".stripMargin)

  // As `payloadCycle` and `lowerBoundArgument`: the reason names the eliminated callable as its source spells
  // it, never a piece of its binding's identity (which `g:h`'s colon once split, naming `h`).
  def sourceNames =
    counted(named)(
      Exactly("sum elimination over an unbounded argument space: te:st") -> "named.U.again",
      Exactly("sum elimination over an argument space not enumerated: g:h") -> "named.U.low"
    )

  // lift(a), lift(g(lift(a))), … is a cycle through an instantiation of lift at M := A, which free
  // theorems may merge: the cycle is not vouched for, so ω is never claimed (true count ω).
  def quotientCycle =
    refused(
      sat("sat.U.loop"),
      "polymorphic capability binder: M (free-theorem quotient not modelled for sat.Lift.lift)"
    )

  private lazy val c11 = rows("""package c11
    |object T {
    |  def branchAbsurd[A, B, C](y: Either[(A => Nothing, B, B => B), B], u: (C => C) => A): B = ???
    |  def branchAbsurdPlain[A, B, C](y: Either[(A => Nothing, B, B => B), B], u: C => A, c: C): B = ???
    |  def branchCycle[A, B](y: Either[(B, B => B), B]): B = ???
    |  def siblingZero[B, D, E](y: Either[(B, B => B), (D => Either[B, E], D, D => D)]): B = ???
    |  def siblingEmpty[B, D](y: Either[(B, B => B), D]): B = ???
    |  def reasonedCycle[A, B](b: B, step: B => B, h: (A => A) => B): B = b
    |  def reasonedAbsurd[A, B](b: B, step: B => B, k: A => Nothing, h: (B => B) => A): B = b
    |  def branchCycleReasoned[A, B](y: Either[(B, B => B), B], h: (A => A) => B): B = ???
    |  def pairCycleReasoned[A, B, C](b: B, step: B => B, c: C, h: (A => A) => B): (B, C) = (b, c)
    |}
    |""".stripMargin)

  // Left: b, step(b), … (ω); Right: its b (1) — ω · 1.
  def branchCycle = c11("c11.T.branchCycle") === Count.Countable

  // Left is absurd through u(identity), a higher-order application the solver does not vouch for,
  // so its cycle may collapse (true count 1): never ω.
  def branchAbsurd = c11("c11.T.branchAbsurd") must beLike {
    case Count.Unresolved(reasons) =>
      reasons.exists(_.contains("Higher-order application is unsupported")) must beTrue
  }

  // With u: C ⇒ A and c the solver proves Left absurd: 1 · 1.
  def branchAbsurdPlain = c11("c11.T.branchAbsurdPlain") === Count.Finite(1)

  // Right's only B comes from infinitely many calls, which may never answer Left: ω · 0 = 0.
  def siblingZero = c11("c11.T.siblingZero") === Count.Finite(0)

  // Right has no B: ω · 0 = 0.
  def siblingEmpty = c11("c11.T.siblingEmpty") === Count.Finite(0)

  // h's application carries a reason, and b, step(b), … is a reason-free cycle beside it. The cycle
  // alone is ω, but h's answers may add to every B goal it feeds, which the unread rule does not
  // tell: the owner's ruling (docs/plans/omega-polynomials.md, C11) refuses with the reasons.
  def reasonedCycle =
    refused(c11("c11.T.reasonedCycle"), "Higher-order application is unsupported")

  // The vouched path runs through a split (Left: b, step(b), … beside h(…); Right: its own b — ω ·
  // ≥ 1) and through a product (the B field cycles, the C field is c) with h's reasoned rule at
  // every B goal: refused both, as above.
  def vouchedBelow =
    counted(c11)(
      "Higher-order application is unsupported" -> "c11.T.branchCycleReasoned",
      "Higher-order application is unsupported" -> "c11.T.pairCycleReasoned"
    )

  // k(h(step)) may make the context absurd (true count 1), and only a reasoned rule says so.
  def reasonedAbsurd =
    refused(c11("c11.T.reasonedAbsurd"), "Higher-order application is unsupported")

}
