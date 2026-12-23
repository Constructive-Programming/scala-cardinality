package cardinality.analysis

import cardinality.Compiled.withheld
import cardinality.Pending
import cardinality.analysis.inhabitation.*
import cardinality.capacity.{ByteSize, EffectiveOmega}
import org.specs2.Specification
import org.specs2.execute.Result

/** The environments the closed split reads: every closed value it splits must be one supplied
  * value, and every builtin name it reads must be the builtin. Each fixture compiles with Scala
  * 3.9.0, except `wildcard` and `foreignWildcard`, which assume an unsupplied `org.foo`, and
  * `moreChannels`' `bp`, which assumes an unsupplied `nowhere`.
  */
class GroundEnvironmentSpec extends Specification {
  import Inhabitation.Count
  import NaturalSyntax.pow

  def is = s2"""
    Inherited closed declarations
      a fixed receiver implements what it inherits                   $fixedReceiver
      a field is the member it implements                            $fieldAlias
      one member reached along several parents is one value          $restated
      an open template's overridable implementation is a capability  $openImplemented
      an overload is a second member; a narrower one merges          $overloaded
      an unimplemented declaration of an open template is supplied   $supplied
      nested templates sharing a parent judge it for each receiver   $nestedReceivers
      an open declaration reached from two parents is one member     $openRestated
      a plain constructor parameter is not the member it is named as $plainParameter
    Enum and sealed receivers
      a member reading the receiver is refused                       ${Pending.knownLoss(
      receiverRefused
    )}
      an uninhabited enum's member is not ω                          $uninhabited
      a split receiver's members are its cases' concrete code        $splitMembers
      terminal and String goals of an inhabited enum keep their count $receiverCertified
    Shadowed builtin names
      a member type named like a builtin is not the builtin          $inheritedBuiltin
      a self type's members shadow the builtin                       ${Pending.knownLoss(selfTypes)}
      a wildcard-imported object's inherited members bind it         $importedInherited
      a package object's parents shadow it in its package            $packageObject
      a parent named through an import declares the member           $importedParents
      a scala.Dynamic parent supplies nothing the count reads        $dynamicParent
      a nested type of the parent's name does not doubt it           $nestedParentName
      exports bind it where they forward                             $exports
      an enum's cases shadow it after a wildcard import              $enumCases
      a wildcard import of a supplied value binds it                 $valueImport
      a name no builtin spells keeps lookup's own reason             ${Pending.rejectedFixture(
      notBuiltin
    )}
      aliases, enum bodies, explicit exports and unread steps        $moreChannels
      a constructor position reads the inherited member on both sides $shadowedPosition
      constructor parameters do not see the template's members       $constructorScope
      a foreign wildcard refuses a builtin beside a supplied one     $foreignWildcard
    Name precedence
      chained package clauses read the innermost package first       $chainedPackages
      an explicit import wins over another file's package member     $explicitImport
    Constructor readings
      an unreadable infinite position takes the size algebra's tier   $fallbackTier
      a representation budget breach names its limit                 $budget
      floating point positions count equals classes exactly          $floats
      an enclosing template's parameters are captures                $outerCaptures
      a singleton beside a value takes the estimate's reading        $singletonPositions
      a symbolic value space agrees with the estimate's tier         $symbolicAgreement
    Anonymous evidence
      two anonymous evidences of one ground type are unreachable     $anonymousGround
    Pinned limits
      a proof between ground types is read by their identity         $evidence
      an empty-domain function position has two conventions          $emptyDomain
      an unsupplied wildcard import refuses the builtin              $wildcard
  """

  private def all(sources: (String, String)*) =
    cardinality.Compiled.analyze(cardinality.Compiled.inputs(sources*))

  // `org.foo`, a namespace the fixtures name and the analysis is not supplied: they are compiled
  // against it and it is withheld (`Compiled.withheld`).
  private val orgFoo = withheld("package org.foo\nobject Unsupplied")

  private def counts(sources: (String, String)*): Map[String, Count] =
    all(sources*).map(entry => entry.name -> entry.count).toMap

  private def count(code: String, name: String): Count = counts("Example.scala" -> code)(name)

  private def unresolvedOn(c: Count, text: String): Result =
    c must beLike { case Count.Unresolved(rs) => rs.exists(_.contains(text)) must beTrue }

  private val intPredicate = Count.Symbolic(pow(2, pow(2, 32)))

  def fixedReceiver =
    (count(
      "trait T { def n: Boolean }\nobject O extends T { def n: Boolean = true; def f: Boolean = false }",
      "O.f"
    ) === Count.Finite(2))
      .and(
        count(
          "trait T { def n: Int }\nfinal class C extends T { val n: Int = 3; def f: Boolean = false }",
          "C.f"
        ) === Count.Finite(2)
      )
      .and(
        count(
          "abstract class P { def pick: Boolean }\n" +
            "final class Q extends P { def pick: Boolean = true; def other: Boolean = true }",
          "Q.other"
        ) === Count.Finite(2)
      )
      .and(
        count(
          "trait T { def g(x: Int): Int }\nobject O extends T { def g(x: Int): Int = x; def f: Boolean = true }",
          "O.f"
        ) === Count.Finite(2)
      )

  // `HasB.b` and the field are one value: f ranges over functions of C(true) / C(false).
  def fieldAlias =
    (count(
      "trait HasB { def b: Boolean }\nfinal case class C(b: Boolean) extends HasB { def f: Boolean = true }",
      "C.f"
    ) === Count.Finite(4))
      .and(
        count(
          "trait HasN { def n: Int }\nfinal case class C(n: Int) extends HasN { def f: Boolean = true }",
          "C.f"
        ) === intPredicate
      )
      .and(
        count(
          "abstract class P { val n: Int }\nfinal class C(val n: Int) extends P { def f: Boolean = true }",
          "C.f"
        ) === intPredicate
      )

  def restated =
    (count(
      "trait A { def n: Boolean }\ntrait B { def n: Boolean }\ntrait C extends A with B { def f: Boolean = true }",
      "C.f"
    ) === Count.Finite(4))
      .and(
        count(
          "trait A { def n: Boolean }\ntrait B extends A { def n: Boolean }\n" +
            "trait C extends B { def f: Boolean = true }",
          "C.f"
        ) === Count.Finite(4)
      )
      .and(
        count(
          "trait A { def n: Boolean }\ntrait B extends A { def n: Boolean; def f: Boolean = true }",
          "B.f"
        ) === Count.Finite(4)
      )
      .and(
        count(
          "trait A { val n: Boolean }\ntrait B extends A { val n: Boolean }\n" +
            "trait C extends B { def f: Boolean = n }",
          "C.f"
        ) === Count.Finite(4)
      )

  // R, a subclass of the open Q, overrides pick (either literal may) (capabilities C5), so pick is a
  // supplied Boolean: other is true, false, pick or !pick — 4.
  def openImplemented =
    count(
      "abstract class P { def pick: Boolean }\n" +
        "class Q extends P { def pick: Boolean = true; def other: Boolean = true }\n" +
        "class R extends Q { override def pick: Boolean = false }",
      "Q.other"
    ) === Count.Finite(4)

  // Two overloads are two supplied functions: 2^(|Int => Int| · |Long => Int|) = 2^(2^(2^37 + 2^69)).
  // A parameterless `def` and a `val` of one name and type are one member: n, !n, true, false — 4.
  // Declared at `Any` in A and `Boolean` in B, C's one member n has the narrower type the compiler
  // gives it (Boolean): 4 again.
  def overloaded =
    (count(
      "trait A { def g(x: Int): Int }\ntrait B { def g(x: Long): Int }\n" +
        "trait C extends A with B { def f: Boolean = true }",
      "C.f"
    ) === Count.Symbolic(pow(2, pow(2, BigInt(2).pow(37) + BigInt(2).pow(69)))))
      .and(
        count(
          "trait A { def n: Boolean }\ntrait B { val n: Boolean }\n" +
            "trait C extends A with B { def f: Boolean = n }",
          "C.f"
        ) === Count.Finite(4)
      )
      .and(
        count(
          "trait A { def n: Any }\ntrait B { val n: Boolean }\n" +
            "trait C extends A with B { def f: Boolean = n }",
          "C.f"
        ) === Count.Finite(4)
      )

  // Two receivers, two members: Outer.this.k and Inner.this.n are independent, 2^(2·2).
  def supplied =
    (count("trait A { def n: Boolean }\ntrait C extends A { def f: Boolean = true }", "C.f") ===
      Count.Finite(4))
      .and(
        count(
          "trait A { def n: Boolean }\n" +
            "trait Outer { def k: Boolean; trait Inner extends A { def f: Boolean = true } }",
          "Outer.Inner.f"
        ) === Count.Finite(16)
      )

  // `Outer.this.n` and `Inner.this.n` are two members, each its own template's slot. A fixed outer
  // one leaves the inner one (4, not 2); two free ones are 2^(2·2) = 16; a generic parent is read
  // with each template's own arguments (Inner.this.n: Boolean, 4; not 2^(2^32)).
  def nestedReceivers = {
    def inner(code: String, pkg: String) =
      counts("Example.scala" -> s"package $pkg\n$code")(s"$pkg.Outer.Inner.f")
    (inner(
      "trait A { def n: Boolean }\n" +
        "object Outer extends A { def n: Boolean = true; trait Inner extends A { def f: Boolean = true } }",
      "n1"
    ) === Count.Finite(4))
      .and(
        inner(
          "trait A { def n: Boolean }\n" +
            "trait Outer extends A { trait Inner extends A { def f: Boolean = true } }",
          "n3"
        ) === Count.Finite(16)
      )
      .and(
        inner(
          "trait Outer { def n: Boolean; trait Inner extends Outer { def f: Boolean = true } }",
          "n5"
        ) === Count.Finite(16)
      )
      .and(
        inner(
          "trait A[X] { def n: X }\nobject Outer extends A[Int] {\n  def n: Int = 3\n" +
            "  trait Inner extends A[Boolean] { def f: Boolean = true }\n}",
          "n6"
        ) === Count.Finite(4)
      )
      .and(
        inner(
          "trait A[X] { def n: X }\ntrait Outer extends A[Int] {\n" +
            "  final class Inner extends A[Boolean] { def n: Boolean = true; def f: Boolean = true }\n}",
          "n7"
        ) === intPredicate
      )
  }

  // A body matches on `this`, so the receiver is an input of the family's sum (`Receivers.split`):
  // E = A(Int) + B has 2^32 + 1 values, so f: Int has (2^32)^(2^32 + 1) = 2^(32·(2^32 + 1)); Color
  // = Red + Green (rgb fixed by each case) gives Boolean^2 = 4; S = SA(Int) + SB reads as E; Gen[A]
  // = Has(A) gives a String goal ω. Where the family does not read as a sum (H1's field is private
  // to H1), the receiver is not split and the count refused.
  def receiverRefused = {
    val reason = "receiver is a sealed family this measurement does not split: "
    val intOverReceiver = Count.Symbolic(pow(2, 32 * (BigInt(2).pow(32) + 1)))
    (count("enum E { case A(x: Int); case B; def f: Int = 0 }", "E.f") === intOverReceiver)
      .and(
        count(
          "enum Color(val rgb: Int) { case Red extends Color(1); case Green extends Color(2); " +
            "def f: Boolean = true }",
          "Color.f"
        ) === Count.Finite(4)
      )
      .and(
        count(
          "sealed trait S { def h: Int = 0 }\nfinal case class SA(x: Int) extends S\ncase object SB extends S",
          "S.h"
        ) === intOverReceiver
      )
      .and(
        count("enum Gen[A] { case Has(a: A); def show: String = \"\" }", "Gen.show") ===
          Count.Countable
      )
      .and(
        unresolvedOn(
          count(
            "sealed trait H { def h: Boolean = true }\nfinal class H1(private val x: Boolean) extends H",
            "H.h"
          ),
          reason
        )
      )
      .and(
        count(
          "sealed trait S\nfinal case class SA(x: Int) extends S { def k: Boolean = true }",
          "SA.k"
        ) === intPredicate
      )
  }

  // eo's PSVec: V[B] = Empty + Single(b: B) + Slice(arr: Array[Any], offset: Int, length: Int),
  // Slice's fields private[data] and read in data. apply and head: the Empty case holds no B, and
  // no case member is a B of its own (Slice's is a cast) — 0; next in the anonymous iterator reads
  // the same receiver — 0. length is a product over the cases: Empty and Single read no Int, 2^32
  // each; Slice's Int of (Array[Any], Int, Int), 2^64·ω values, is (2^32)^(2^64·ω) = ω^(2^64), the
  // ωⁿ tier — 2^64·ωⁿ. S.pick: S1(Boolean) +
  // S2 is 3 values, (3 × 2) → 2 is 2^6 = 64.
  def splitMembers = {
    val rows = counts(
      "V.scala" -> """package data
        sealed trait V[+B] {
          def length: Int
          def apply(i: Int): B
          def head: B
          def slice(from: Int, until: Int): V[B]
          def iterator: Iterator[B] = new Iterator[B] { def hasNext: Boolean = true; def next(): B = ??? }
        }
        object V {
          case object Empty extends V[Nothing] {
            def length: Int = 0
            def apply(i: Int): Nothing = throw new IndexOutOfBoundsException("V")
            def head: Nothing = throw new NoSuchElementException("V")
            def slice(from: Int, until: Int): V[Nothing] = Empty
          }
          final class Single[+B](val b: B) extends V[B] {
            def length: Int = 1
            def apply(i: Int): B = b
            def head: B = b
            def slice(from: Int, until: Int): V[B] = this
          }
          final class Slice[+B] private[data] (
              private[data] val arr: Array[Any],
              private[data] val offset: Int,
              val length: Int
          ) extends V[B] {
            def apply(i: Int): B = arr(offset + i).asInstanceOf[B]
            def head: B = arr(offset).asInstanceOf[B]
            def slice(from: Int, until: Int): V[B] = new Slice[B](arr, offset + from, until - from)
          }
        }
        sealed trait S { def pick(b: Boolean): Boolean }
        final case class S1(x: Boolean) extends S { def pick(b: Boolean): Boolean = x }
        case object S2 extends S { def pick(b: Boolean): Boolean = b }"""
    )
    (rows("data.V.apply") === Count.Finite(0))
      .and(rows("data.V.head") === Count.Finite(0))
      .and(rows("data.V.iterator.<new#1>.next") === Count.Finite(0))
      .and(rows("data.V.length") === Count.Infinite(Card.Power * Card.exact(BigInt(2).pow(64))))
      .and(rows("data.S.pick") === Count.Finite(64))
  }

  // No E exists: the split receiver is the empty sum, so each member has its one (vacuous)
  // implementation; a free reading would say ω and 2^32.
  def uninhabited = {
    val rows = counts(
      "Example.scala" -> "enum E { case A(n: Nothing); def m: String = \"\"; def k: Int = 0 }"
    )
    (rows("E.m") === Count.Finite(1)).and(rows("E.k") === Count.Finite(1))
  }

  def receiverCertified = {
    val rows = counts(
      "Example.scala" ->
        "enum E { case A(x: Int); case B; def name: String = \"\"; def unit(i: Int): Unit = () }"
    )
    (rows("E.name") === Count.Power).and(rows("E.unit") === Count.Finite(1))
  }

  def inheritedBuiltin = {
    val rows = counts(
      "Example.scala" ->
        ("class Base { type Int = Boolean }\nfinal class Sub extends Base { def f(x: Int): Int = x }\n" +
          "class Mid extends Base\ntrait Deep extends Mid\n" +
          "final class Leaf extends Deep { def k(x: Int): Int = x; def h(x: Boolean): Boolean = x }\n" +
          "final class Other { def g(x: Int): Int = x }")
    )
    (rows("Sub.f") === Count.Finite(4))
      .and(rows("Leaf.k") === Count.Finite(4))
      .and(rows("Leaf.h") === Count.Finite(4))
      .and(rows("Other.g") === Count.Symbolic(pow(2, pow(2, 37))))
  }

  // In every fixture below `Int` (or `Boolean`) is the supplied member, so `f: Boolean => Boolean`
  // has 4 implementations (`Unit => Unit`: 1); the builtin reading claimed 2^(2^37) (or 4).
  private val base = "trait Base { type Int = Boolean }\n"

  private def shadowed(rows: Map[String, Count], row: String, by: String): Result =
    unresolvedOn(rows(row), s"builtin name Int may be shadowed by a declaration: $by")

  def selfTypes = {
    val rows = counts(
      "a.scala" -> s"package w3\n${base}trait Sub { self: Base => def f(x: Int): Int }",
      "b.scala" ->
        s"package st\n${base}trait Other\ntrait Sub { self: Other & Base => def f(x: Int): Int }"
    )
    shadowed(rows, "w3.Sub.f", "w3.Base.Int (self type of w3.Sub)")
      .and(shadowed(rows, "st.Sub.f", "st.Base.Int (self type of st.Sub)"))
  }

  // `import O.*` brings the members `O` inherits: `Int` is `Base.Int = Boolean`, so each `f` is a
  // Boolean endomorphism (4), and `w8b`'s `Boolean` is `Unit` (1).
  def importedInherited = {
    val rows = counts(
      "a.scala" -> s"package w8\n${base}object O extends Base\nimport O.*\ndef f(x: Int): Int = x",
      "b.scala" ->
        (s"package a2\n${base}object O extends Base\nobject Q { import O.*; type Age = Int }\n" +
          "def f(a: Q.Age): Q.Age = a"),
      "c.scala" ->
        ("package w8b\ntrait Base { type Boolean = Unit }\nobject O extends Base\nimport O.*\n" +
          "def f(x: Boolean): Boolean = x"),
      "d.scala" -> "package zz\nimport _root_.w8.O.*\ndef f(x: Int): Int = x"
    )
    (rows("w8.f") === Count.Finite(4))
      .and(rows("a2.f") === Count.Finite(4))
      .and(rows("zz.f") === Count.Finite(4))
      .and(rows("w8b.f") === Count.Finite(1))
  }

  // A `scala.Dynamic` parent is the structural-member marker: it declares no member a count
  // reads, and the structural calls its subclasses enable (selectDynamic, …) are outside the
  // counting model - the run logs the notice. The builtin beside it is not shadowed, and the
  // record of the receiver is its declared members alone.
  def dynamicParent = {
    val rows = counts(
      "d.scala" ->
        "import scala.language.dynamics\ntrait Rec extends Dynamic\ndef f(r: Rec, b: Boolean): Boolean = ???"
    )
    rows("f") === Count.Finite(4)
  }

  // A bare parent name found in no scope is the stdlib's. A supplied type of the same simple name
  // that lookup does not reach never rebinds it (the never-shadowed assumption): neither one nested
  // in an object (izumi's `CollectionCompat.IterableOnce`) nor another package's top-level alias,
  // which Scala 3.9.0 does not make visible in `pv` either. `length` is then any Int (2^32).
  def nestedParentName = {
    val parent = "sealed trait V[+B] extends IterableOnce[B]\n" +
      "object V { case object E extends V[Nothing] {\n" +
      "  def iterator: Iterator[Nothing] = ???; def length: Int = 0 } }"
    val nested = counts(
      "lib.scala" -> "package nlib\nobject Compat { type IterableOnce[A] = List[A] }",
      "v.scala" -> s"package nv\n$parent"
    )
    val packaged = counts(
      "lib.scala" -> "package plib\ntype IterableOnce[A] = List[A]",
      "v.scala" -> s"package pv\n$parent"
    )
    (nested("nv.V.E.length") === Count.Finite(BigInt(2).pow(32)))
      .and(packaged("pv.V.E.length") === Count.Finite(BigInt(2).pow(32)))
  }

  // The package object's inherited `Int = Boolean` is a member of package w10, which outranks the
  // root import in c.scala as the compiler binds it (D3): a Boolean endomorphism, 4.
  def packageObject = {
    val rows = counts(
      "a.scala" -> "package object w10 extends w10.Base",
      "b.scala" -> s"package w10\n$base",
      "c.scala" -> "package w10\ndef f(x: Int): Int = x"
    )
    rows("w10.f") === Count.Finite(4)
  }

  def importedParents = {
    val defs = s"object Defs { $base}\n"
    val rows = counts(
      "a.scala" ->
        s"package w14\n${defs}import Defs.{Base => B}\nfinal class Sub extends B { def f(x: Int): Int = x }",
      "b.scala" ->
        s"package w15\n${defs}import Defs.*\nfinal class Sub extends Base { def f(x: Int): Int = x }"
    )
    (rows("w14.Sub.f") === Count.Finite(4)).and(rows("w15.Sub.f") === Count.Finite(4))
  }

  def exports = {
    val o = "object O { type Int = Boolean }\n"
    val rows = counts(
      "a.scala" -> s"package w17\n${o}object P { export O.* }\nimport P.*\ndef f(x: Int): Int = x",
      "b.scala" -> s"package w18\n${o}export O.*",
      "c.scala" -> "package w18\ndef f(x: Int): Int = x",
      "d.scala" -> s"package w19\n${o}object Q { export O.*; def f(x: Int): Int = x }",
      "e.scala" ->
        ("package er\nobject O { type B = Boolean }\nobject P { export O.{B => Int} }\n" +
          "import P.*\ndef f(x: Int): Int = x")
    )
    // An export defines an alias of `O.Int = Boolean` where it stands (4); a package-level export
    // of another file is a member of the package too, as the compiler binds it: 4.
    (rows("w17.f") === Count.Finite(4))
      .and(rows("w18.f") === Count.Finite(4))
      .and(rows("w19.Q.f") === Count.Finite(4))
      .and(rows("er.f") === Count.Finite(4))
  }

  // Scala 3.9.0 puts a class case of an enum behind `import E.*` (and inside the enum's body): the
  // lookup finds the case there before the builtin is consulted. It holds a Boolean: 2^2 = 4.
  // A case is a type of its own, its summand in the enum: `E3` is A's 2 values, B and C's 2, so
  // `up` is 5^2 = 25, `down` 2^5 = 32 and `either`, over the disjoint A and C, 2^4 = 16. `S[X]`
  // holds two Xs: 2. An enum that throws as it is built builds no case: the one function, 1.
  def enumCases = {
    val rows = counts(
      "en2.scala" ->
        "package en2\nenum E { case Int(b: Boolean); case K }\nimport E.*\ndef g(x: Int): Int = x",
      "en3.scala" ->
        """|package en3
           |enum E3 { case A(b: Boolean); case B; case C(a: A) }
           |enum G[+X] { case S(x: X, y: X); case N }
           |enum Never { case T(b: Boolean); val z: Boolean = throw new Exception("z") }
           |def up(x: E3.A): E3 = x
           |def down(x: E3): E3.A = ???
           |def either(x: E3.A | E3.C): Boolean = ???
           |def pick[X](x: G.S[X]): X = x.x
           |def never(x: Never.T): Boolean = x.b
           |""".stripMargin
    )
    List("en2.g", "en3.up", "en3.down", "en3.either", "en3.pick", "en3.never").map(rows) ===
      List(4, 25, 32, 16, 2, 1).map(Count.Finite(_))
  }

  // `import o.*` binds `o.Int`, the alias `Base.Int = Boolean` read through the stable value o:
  // a Boolean endomorphism, 4.
  def valueImport =
    count(
      s"package vi\n${base}object Z { val o: Base = new Base {}; import o.*; def f(x: Int): Int = x }",
      "vi.Z.f"
    ) === Count.Finite(4)

  // A parent is the class the compiler resolved: through the alias B it is Base, whose `Int =
  // Boolean` makes `ap`'s f a Boolean endomorphism (4); `bp`'s `Base` is the one its own file
  // declares, as scalac binds it beside the import of the unsupplied `nowhere.Base` (4). An enum's
  // class case is in scope in its body and holds a Boolean: `E.f` maps the 3 values
  // of its receiver and the 2 of `x` to 2, 2^6 = 64. An explicit export forwards the
  // member (`ex.f` reads `O.Int = Boolean`: 4). A self type is not read yet: refused.
  def moreChannels = {
    val rows = counts(
      "ap.scala" -> s"package ap\n${base}type B = Base\nfinal class Sub extends B { def f(x: Int): Int = x }",
      "eb.scala" -> "package eb\nenum E { case Int(b: Boolean); case K; def f(x: Int): Int = x }",
      "ex.scala" ->
        "package ex\nobject O { type Int = Boolean }\nobject P { export O.Int }\nimport P.*\ndef f(x: Int): Int = x",
      "rs.scala" ->
        s"package rs\n${base}trait Sub { self: Base { type X = Unit } => def f(x: Int): Int }",
      "bp.scala" ->
        (s"package bp\n${base}import nowhere.Base\nfinal class Sub extends Base { def f(x: Int): Int = x }" +
          withheld("package nowhere\ntrait Base"))
    )
    (rows("ap.Sub.f") === Count.Finite(4))
      .and(rows("eb.E.f") === Count.Finite(64))
      .and(rows("ex.f") === Count.Finite(4))
      .and(unresolvedOn(rows("rs.Sub.f"), "an enclosing class with a self type: Sub"))
      .and(rows("bp.Sub.f") === Count.Finite(4))
  }

  // `Frame` is no builtin: a wildcard import through the value `o` may bind it, and lookup, which
  // reads no value's members, refuses there with its own reason.
  def notBuiltin =
    counts(
      "a.scala" -> "package fr\nclass Frame(b: Boolean)",
      "b.scala" ->
        s"package q\n${base}object Z { val o: Base = new Base {}; import o.*; def f(x: Frame): Frame = x }"
    )("q.Z.f") === Count.Unresolved(List("path through a value not followed: o"))

  // `Int` is `Long` inside `O`, so P's value space is 2^64: the method side reads the inherited
  // member, and so does the estimate it is checked against (register D29 — it used to read the
  // builtin's 2^32, and the disagreement was refused). Through `import O.*` the compiler binds the
  // inherited member too: 2^64.
  def shadowedPosition = {
    val base = "package w12\ntrait Base { type Int = Long }\n"
    (counts("a.scala" -> s"${base}object O extends Base { final case class P(x: Int) }")(
      "w12.O.P.<init>"
    ) === Count.Finite(BigInt(2).pow(64))).and(
      counts(
        "a.scala" -> s"${base}object O extends Base\nimport O.*\nfinal case class P(x: Int)"
      )("w12.P.<init>") === Count.Finite(BigInt(2).pow(64))
    )
  }

  // `new Sub(3)` compiles: a primary constructor's parameters are read outside the template's
  // members (2^32). A case class nested in a template that inherits `Int` reads the member on both
  // sides: `Base.Int = Boolean`, so 2 (the estimate read the builtin's 2^32 before register D29,
  // and the disagreement was refused).
  def constructorScope = {
    val rows = counts(
      "a.scala" ->
        s"package cp\n${base}class Sub(val x: Int) extends Base\nobject O extends Base { final case class P(x: Int) }"
    )
    (rows("cp.Sub.<init>") === Count.Finite(BigInt(2).pow(32)))
      .and(rows("cp.O.P.<init>") === Count.Finite(2))
  }

  // A namespace no supplied term heads is foreign. A wildcard import outranks the root import, but
  // one over a namespace the sources do not supply never rebinds a builtin name (the
  // never-shadowed assumption), and the supplied `Base.Int` is not in scope in `C`: `Int` is
  // scala.Int and f picks a or b per Int, 2^(2^32).
  def foreignWildcard =
    count(
      s"package fw\n${base}import org.foo.*\nobject C { def f[X](x: Int, a: X, b: X): X = a }" + orgFoo,
      "fw.C.f"
    ) === intPredicate

  // C has one `g`: two abstract members with the same signature merge (f = g ∘ h, h: Bool => Int,
  // so |Int|^|Bool| = 2^64, not (2·2^32)^2). Overloads stay two members. A restatement two levels
  // up is read under the whole chain's substitution (A's X is C's X), so it is the same member.
  def openRestated = {
    def c(code: String) =
      count(code + "\ntrait C[X] extends A[X], B[X] { def f(x: Boolean): X }", "C.f")
    (c("trait A[X] { def g(x: Int): X }\ntrait B[X] { def g(x: Int): X }") ===
      Count.Finite(BigInt(2).pow(64)))
      .and(
        c("trait A[X] { def g(x: Boolean): X }\ntrait B[X] { def g(x: Boolean): X }") === Count
          .Finite(4)
      )
      .and(
        c("trait A[X] { def g(x: Boolean): X }\ntrait B[X] { def g(x: Unit): X }") ===
          Count.Finite(9)
      )
      .and(
        count(
          "trait A[X] { def g(x: Int): X }\ntrait B[X] extends A[X] { def g(x: Int): X }\n" +
            "trait C[X] extends B[X] { def f(x: Boolean): X }",
          "C.f"
        ) === Count.Finite(BigInt(2).pow(64))
      )
  }

  // `get: S => A` is a parameter, not a member, so it is no restatement of the inherited `get`
  // (directly, or through an intermediate class as eo's `SimpleLens`); no S is built: `s => s`.
  def plainParameter = {
    val rows = counts(
      "Example.scala" ->
        ("package sl\ntrait CanGet[S, A] { def get(s: S): A }\n" +
          "class SCL[S, A](read: S => A) extends CanGet[S, A] { def get(s: S): A = read(s) }\n" +
          "final class SL[S, A](get: S => A) extends SCL[S, A](get) { def place(a: A): S => S = s => s }\n" +
          "abstract class P[S, A] { def get(s: S): A }\n" +
          "abstract class D[S, A](get: S => A) extends P[S, A] { def place(a: A): S => S = s => s }")
    )
    (rows("sl.SL.place") === Count.Finite(1)).and(rows("sl.D.place") === Count.Finite(1))
  }

  def chainedPackages = {
    val rows = counts(
      "f1.scala" -> "package p\nfinal case class Inner(b: Byte)",
      "f2.scala" -> "package p.q\nfinal case class Inner(b: Boolean)",
      "f3.scala" -> "package p\npackage r\nfinal case class Outer2(i: Inner)",
      "f4.scala" -> "package p\npackage q\nfinal case class Outer4(i: Inner)\ndef f(i: Inner): Boolean = true"
    )
    (rows("p.q.Outer4.<init>") === Count.Finite(2))
      .and(rows("p.q.f") === Count.Finite(4))
      .and(rows("p.r.Outer2.<init>") === Count.Finite(256))
  }

  def explicitImport = {
    val rows = counts(
      "a.scala" -> "package x\ntype Inner = Byte",
      "b.scala" -> "package y\nfinal case class Inner(s: String)",
      "c.scala" -> "package x\nimport y.Inner\ndef f(i: Inner): Boolean = true\nfinal case class Outer(i: Inner)",
      "d.scala" -> "package xx\ntype Inner = Unit",
      "e.scala" -> "package yy\nfinal case class Inner(b: Boolean)",
      "f.scala" -> "package xx\nimport yy.Inner\ndef f(i: Inner): Boolean = true"
    )
    // Both readings follow the import to `y.Inner(s: String)`, ω, over package `x`'s `Inner`
    // (2^8): an explicit import outranks another file's package member. `Outer`'s row reads the
    // closed position through the estimate, whose bound is that ω.
    (rows("x.f") === Count.Countable)
      .and(rows("x.Outer.<init>") === Count.Bounded(EffectiveOmega))
      .and(rows("xx.f") === Count.Finite(4))
  }

  // Package `a`'s object `x` and package `a.b`'s `val x: Foo`: inside `package a; package b` the
  // nearer `val` is `x` (scalac reads `x.T` as Foo's).
  private val valPath = List(
    "A.scala" -> "package a\nobject x { type T = (Int => Int) => Int; type S = String }",
    "B.scala" -> "package a.b\nfinal class Foo { type T = Byte; type S = Byte }\nval x: Foo = new Foo",
    "C.scala" ->
      "package a\npackage b\nfinal case class UsesT(t: x.T)\nfinal case class UsesS(s: x.S)"
  )

  // Two packages declaring `C` keep the estimate from reading the positions; the answer is the one a
  // single package gets: ω^ω is ε₀ in the size algebra, 2^ω is ω.
  def fallbackTier = {
    def pkg(name: String) =
      s"package $name\nfinal case class C(n: String)\nfinal case class R(run: C => String)\n" +
        "final case class R4(run: C => C)\nfinal case class B(p: C => Boolean)"
    val colliding = counts("ka.scala" -> pkg("ka"), "kb.scala" -> pkg("kb"))
    val single = counts("kc.scala" -> pkg("kc"))
    List("R", "R4", "B")
      .map(n => colliding(s"ka.$n.<init>").render === single(s"kc.$n.<init>").render)
      .reduce(_.and(_))
      .and(colliding("ka.R.<init>").render === "ε₀")
      .and(colliding("ka.R4.<init>").render === "ε₀")
      .and(colliding("ka.B.<init>").render === "ω")
  }

  def budget =
    unresolvedOn(
      count(
        "case class T(f: ((((((((((Int => Int) => Int) => Int) => Int) => Int) => Int) => Int) => " +
          "Int) => Int) => Int))",
        "T.<init>"
      ),
      "symbolic form: power tower higher than 8"
    )

  // Exact equals classes on the method side; the stored-value row keeps its lossy capacity.
  def floats =
    (count("case class P(x: Double)", "P.<init>") === Count.Finite(BigInt("18437736874454810627")))
      .and(
        count("case class Q(x: Float, n: Int)", "Q.<init>") ===
          Count.Finite(BigInt("4278190083") * BigInt(2).pow(32))
      )

  // Inner's slot `a: A` is filled from {a, g(c) | c: Int} for each outer n: (1 + 2^32)^(2^32);
  // InnerB's from {a, g(true), g(false)} for each outer b: 3^2.
  def outerCaptures = {
    val rows = counts(
      "Example.scala" ->
        ("final class Outer[A](val n: Int, val g: Int => A) { final case class Inner(a: A) }\n" +
          "final class OuterB[A](val b: Boolean, val g: Boolean => A) { final case class InnerB(a: A) }")
    )
    (rows("Outer.Inner.<init>") === Count.Symbolic(pow(BigInt(2).pow(32) + 1, pow(2, 32))))
      .and(rows("OuterB.InnerB.<init>") === Count.Finite(9))
  }

  // Each `W` position is read in its own package, as the estimate binds `C`: |Inner.type|·|C|. In
  // `kg` the estimate gives `Byte` its capacity, the bound ≤2^8 (v1.md §2), of exactly the 256
  // values `V` counts; in `kb`, 2. The shape model would count the functions of the position
  // instead. A position
  // that names an unsupplied `Missing` is `?` (an unsupplied declaration, v1.md §2), as the
  // classpath words it.
  def singletonPositions = {
    val rows = counts(
      "kg.scala" ->
        ("package kg\nfinal case class C(n: Byte)\nobject Inner\nfinal case class W(p: (Inner.type, C))\n" +
          "final case class V(p: C)\nfinal case class M(p: (Inner.type, Missing))" +
          withheld("package kg\nclass Missing")),
      "kb.scala" ->
        "package kb\nfinal case class C(n: Boolean)\nobject Inner\nfinal case class W(p: (Inner.type, C))",
      "kh.scala" -> "package kh\nfinal case class C(n: Byte)"
    )
    (rows("kg.W.<init>") === Count.Bounded(ByteSize))
      .and(rows("kb.W.<init>") === Count.Finite(2))
      .and(rows("kg.V.<init>") === Count.Finite(256))
      .and(
        rows("kg.M.<init>") ===
          Count.Unresolved(
            List(
              "not read from compiled classes yet: a member the classpath does not hold: Missing"
            )
          )
      )
  }

  // Both readings take `O.Inner` as the object's member, a symbolic value space the estimate
  // saturates at an infinite tier: they agree. Both read `q.X` through the parameter `q: Other`
  // (`X = Byte`, 2^8), not the object `q` (a symbolic space): they agree, at the estimate's 2^8.
  // Both read `Int` as the member `O` inherits (`Char => Boolean`, 2^(2^16), register D29), never
  // the builtin. A path through `a.b`'s `val x: Foo` is no longer read through package `a`'s
  // object: 2^8, as scalac, exact.
  def symbolicAgreement =
    (count(
      "final case class Inner(b: Byte)\nobject O { final case class Inner(f: (Int => Int) => Int) }\n" +
        "final case class Outer(i: O.Inner)",
      "Outer.<init>"
    ) === Count.Symbolic(pow(2, pow(2, BigInt(2).pow(37) + 5))))
      .and(
        count(
          "package d2\nobject q { type X = (Int => Int) => Int }\nfinal class Other { type X = Byte }\n" +
            "final case class Dep(q: Other)(val x: q.X)",
          "d2.Dep.<init>"
        ).render === "2^8"
      )
      .and(
        count("final case class P(p: Char => Boolean)", "P.<init>") === Count.Symbolic(
          pow(2, 65536)
        )
      )
      // The inherited `Int = Char => Boolean` on both sides: 2^(2^16) (a disagreement with the
      // builtin's 2^32 before register D29).
      .and(
        count(
          "package w12s\ntrait Base { type Int = Char => Boolean }\n" +
            "object O extends Base { final case class P(x: Int) }",
          "w12s.O.P.<init>"
        ) === Count.Symbolic(pow(2, 65536))
      )
      .and(counts(valPath*)("a.b.UsesT.<init>").render === "2^8")

  // `summon[Int]` is ambiguous between two anonymous `Int`s (3.9.0: E172), so a body reaches
  // neither: the true count of `f` is 2^32 (a literal), not 2^(2^37) (one Int read) or 2^(2^64). One
  // anonymous Int is reachable: `g` reads it, (2^32)^(2^32), and `k` beside `x`, 2^(2^32 · 2^32).
  def anonymousGround = {
    val rows = counts(
      "r19.scala" ->
        ("package r19\ndef f(using Int, Int): Int = 0\ndef g(using Int): Int = summon[Int]\n" +
          "def h(using Boolean, Boolean): Boolean = true\ndef k(x: Int)(using Int): Boolean = true")
    )
    unresolvedOn(rows("r19.f"), "ambiguous anonymous evidence: Int")
      .and(unresolvedOn(rows("r19.h"), "ambiguous anonymous evidence: Boolean"))
      .and(rows("r19.g") === Count.Symbolic(pow(2, pow(2, 37))))
      .and(rows("r19.k") === Count.Symbolic(pow(2, pow(2, 64))))
  }

  // `ev: A =:= Int` fixes `A` (`Reflexive`): `a` is an `Int`, every `Int => Int`, 2^(32 × 2^32).
  // `ev: Int =:= Int` holds of itself and carries nothing: `g` is one of the 2^32 constants. Two
  // types of classes alone are related as they are declared: `Int =:= Long`, `Int <:< Long` and
  // `List[Any] <:< List[Int]` have no value, so each row holds an absurd input: 1. `List[Int] <:<
  // Seq[Any]` carries nothing: 2^2. `String =:= Boolean` as a goal has no value: 0. A side that is a
  // class's parameter is the type the class is named with: `Of[Int]` holds `n` alone, 2^2.
  def evidence =
    (count("def f[A](ev: A =:= Int, a: A): Int = 0", "f") === Count.Symbolic(pow(2, pow(2, 37))))
      .and(count("def g(ev: Int =:= Int): Int = 0", "g") === Count.Finite(BigInt(2).pow(32)))
      .and(count("def h(ev: Int =:= Long): Int = 0", "h") === Count.Finite(1))
      .and(count("def i(ev: Int <:< Long): Int = 0", "i") === Count.Finite(1))
      .and(count("def j(ev: List[Any] <:< List[Int]): Int = 0", "j") === Count.Finite(1))
      .and(
        count("def k(ev: List[Int] <:< Seq[Any], b: Boolean): Boolean = b", "k") === Count.Finite(4)
      )
      .and(count("def l(b: Boolean): String =:= Boolean = ???", "l") === Count.Finite(0))
      .and(
        count(
          "trait Of[E] { def n: Boolean; def m(ev: Long <:< E): Boolean }\ndef o(x: Of[Int]): Boolean = x.n",
          "o"
        ) === Count.Finite(4)
      )

  // The stored-value algebra counts `Nothing => B` as 0 (it can never run); the method side counts
  // its one function, so a supplied one does not make a context absurd. A constructor position
  // takes the method side's reading (owner ruling 2026-12-21): `Y.<init>` is String^0 = 1.
  def emptyDomain =
    (count("final case class Y(f: Nothing => String)", "Y.<init>") === Count.Finite(1))
      .and(count("def f(g: Nothing => String): Int = 0", "f") === Count.Finite(BigInt(2).pow(32)))

  // An unsupplied `org.foo` is assumed not to declare `Int` (the never-shadowed assumption; were it
  // `type Int = Unit` the count would be 1): `Int` is scala.Int, 2^(2^32).
  def wildcard =
    count(
      "package imp\nimport org.foo.*\nobject C { def f[X](x: Int, a: X, b: X): X = a }" + orgFoo,
      "imp.C.f"
    ) === intPredicate

}
