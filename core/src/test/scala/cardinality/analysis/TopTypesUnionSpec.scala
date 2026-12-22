package cardinality.analysis

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import cardinality.capacity.EffectiveOmega
import cardinality.reporting.Report
import org.specs2.Specification

/** Top types read by their place in their own arrow, goals with one value, and unions read as
  * tagged sums only where a class test is their eliminator (docs/research/top-types-unions.md).
  */
class TopTypesUnionSpec extends Specification {
  import Inhabitation.Count

  def is = s2"""
    Any is one value in an input and ω in an output
      a result of type Any is ω                                       $anyOut
      a bare Any is one value as a parameter, ω as a result          $polarity
      an Any input carries no information                            $anyIn
      no equality on Any, exactly as on a type parameter             $noEquality
      a consumer of Any takes one argument                          $consumer
      two consumers of Any give one result each                     $twoConsumers
      an Any consumer fed a value is still f(())                    $feed
      an argument whose only content is an output top is one value $loop
      Any is always inhabited, so f(()) seeds a result               $unseeded
      structural results over Any are ω                            $structural
      the other top names are ω too                                  $otherTops
      qualified spellings reach the builtin                          $qualified
      a repeated Any still has an observable length                  $repeated
      an equals override's Any carries nothing                       $equalsOverride
      a top-typed parameter does not refuse an inline method         $inlineTop
      an Option or a Set of Any is read by the container's place      $containers
      AnyRef, Object and Matchable read exactly as Any               $referenceTops
    Shadowing and boundaries keep their meaning
      a source alias named Any is that alias                         $shadowAlias
      a type binder named Any is that binder                         $shadowBinder
      an import of Any refuses the builtin                           $shadowImport
      an inherited member named Any is that member                   $shadowInherited
      a wildcard function is still uncallable                        $existential
    A channel to declarations the sources do not supply keeps Any open
      a self type outside the sources                                ${Pending.knownLoss(
      foreignSelf
    )}
      a supplied self type with a parent outside the sources         $selfUnsuppliedParent
      a supplied self type read in full                              $suppliedSelf
      a wildcard-imported object with a parent outside the sources   $importedObject
      a package object with a parent outside the sources             $packageObject
      a wildcard import or export of an unsupplied namespace         $foreignWildcard
      a supplied wildcard-imported object read in full               $suppliedObject
      a constructor's types are read outside its class's parents      ${Pending.knownLoss(
      ctorOutsideParents
    )}
      a member's capture of a field is typed outside the template     $fieldCapture
      the outer clause of a chained package with nothing supplied     $chainedPackage
      evidence that a type is below a top carries nothing            $evidence
    A goal with one value has one implementation in any environment
      Unit and its products beside an unresolved name; Any is not   $terminalResults
      a module singleton and a one-valued closed type                $terminalValues
      a result with more values keeps the environment's reason       $nonTerminal
      a given selector binds no type name                            $rebinding
      a given selector spelling Any or Null binds neither            $rebindingTops
      a constructor's positions are value spaces, not goals          $constructorGoal
    Lattice identities apply before resolution
      Any absorbs a union, even an unresolvable alternative          ${Pending.knownLoss(absorbAny)}
      Any is the unit of intersection                                $meetAny
      a subtype alternative is absorbed by its sealed parent         $absorbSubtype
      one top-like class spelled twice is that class                 $topLikeTwice
    Constructor slots read the implementation model
      an Any slot is one value, not the epsilon tier                 $anyBoxCtor
      an Any slot beside an Int is the Int's space                   $walkCtor
      the type Walk stores ω, its constructor row 2^32               $walkType
      a class parameter counts as its fields as parameters would $classParams
      a slot holding a top in an output is one value                 $outputSlot
      an Any array beside them is a countable length                 $walkResCtor
      Null is empty and a union slot is its sum                      $nullCtor
      a top behind an alias is read on the method side               $aliasedTopCtor
      an alias top beside a singleton: constructor 2, type ω         $aliasSingletonCtor
      a binder named Nothing does not capture the empty slot         $nothingBinderCtor
      a source type named Nothing does not capture it either         $nothingAliasCtor
      a top inside a set or map takes the container's place      $mergingCtor
      a rewritten slot is read where its constructor is written      $rewrittenScope
    Discriminable disjoint unions are sums
      a result adds its alternatives                                 $sumOut
      an input multiplies its branches                               $sumIn
      a module singleton and a tuple are disjoint                    $singletonTuple
      nested unions flatten                                          $nested
      a union alias reads as the same sum                            $alias
      a union alias nested in a union flattens                       $aliasNested
      Null alternatives vanish before the sum is formed              $nullMix
      one class spelled twice is one alternative                     $sameClass
      distinct builtin classes are disjoint                          $builtins
      sealed traits whose cases are apart are disjoint               $sealedApart
      an enum and a sealed trait are disjoint case by case           $enumApart
      a foreign parent cannot extend the sources                     ${Pending.knownLoss(
      foreignParent
    )}
    Unions that are not sums stay unresolved
      a type-parameter alternative                                   $param
      two alternatives of one runtime class                          $sameRuntimeClass
      an opaque alternative outside its scope                        $opaqueOutside
      a top-like alternative                                         $topLike
      an alternative whose declaration was not supplied              $missingDecl
      a callable that returns a union                                $callableSum
      a case shared by two sealed families                           $sharedCase
      a case extending through an alias                              $aliasChild
      an enum case that extends the other alternative                $enumCase
      a parent an unread parent may declare                          ${Pending.knownLoss(
      unreadParent
    )}
      unenumerable families on both sides                            $anonymousBoth
      a family whose shape misses an enum-case subclass              $unenumeratedChild
      a family a child extends through a parameterised alias         $aliasApplicationChild
      one union alias applied twice to one runtime class             $aliasTwice
  """

  private def entry(code: String, name: String): Report.Entry =
    cardinality.Compiled
      .analyze(cardinality.Compiled.inputs("Top.scala" -> code))
      .find(_.name == name)
      .get

  private def count(code: String, name: String): Count = entry(code, name).count

  private def countIn(files: (String, String)*)(name: String): Count =
    cardinality.Compiled.analyze(cardinality.Compiled.inputs(files*)).find(_.name == name).get.count

  // Declarations of the package `ext` a fixture names and the analysis is not supplied: the fixture
  // is compiled against them and they are withheld (`Compiled.withheld`).
  private def ext(declarations: String): String =
    cardinality.Compiled.withheld(s"package ext\n$declarations")

  private val schema = ext("class Schema")
  private val mixins = ext("trait Mixin\ntrait Other")

  // A given the object `x.y` declares, withheld like `ext`.
  private def givenIn(instance: String): String =
    cardinality.Compiled.withheld(s"package x\nobject y { given $instance }")

  private def reasonContains(code: String, name: String, fragments: String*) =
    count(code, name) must beLike {
      case Count.Unresolved(reasons) =>
        fragments.forall(f => reasons.exists(_.contains(f))) must beTrue
    }

  private val colours =
    "final case class Red(level: Boolean)\nfinal case class Blue()\n"

  private val fail =
    "sealed trait Fail\nfinal case class Missing() extends Fail\ncase object Broken extends Fail\n"

  private val detail = "overlap and discrimination proof"

  // What the TASTy front end says of a withheld declaration of `ext`: an unsupplied declaration,
  // `?` (v1.md §2), named by the package its classpath does not hold.
  private val missingExt = "a member the classpath does not hold: ext"

  // An Any result is an output: ω (v1.md §2; it was ε₀). An Any input carries nothing.
  def anyOut = count("def anyOut[A](a: A): Any = a", "anyOut") === Count.Countable
  def anyIn = count("def anyIn[A](x: Any, a: A): A = a", "anyIn") === Count.Finite(1)

  // A bare Any parameter is one value (a Boolean of it: 2^1); a bare Any result is ω whatever the
  // inputs (ω^2 from a Boolean, the ωⁿ tier; it was ε₀, then ω).
  def polarity =
    (count("def p(x: Any): Boolean = true", "p") === Count.Finite(2))
      .and(count("def r(b: Boolean): Any = b", "r") === Count.Power)

  def noEquality =
    (count("def eqAny(x: Any, y: Any): Boolean = true", "eqAny") === Count.Finite(2))
      .and(count("def eqParam[A](a: A, b: A): Boolean = true", "eqParam") === Count.Finite(2))

  // Each arrow is read on its own (v1.md §2): the Any of a supplied `Any => R` is that arrow's
  // input, one value, so f is `Unit => R` and f(()) is the one R (ideal-dc read it positive, ε₀).
  // Two consumers give f(()) or g(()): 2. Feeding f a value is f(()) again: 1.
  def consumer = count("def call[R](f: Any => R): R = f(())", "call") === Count.Finite(1)

  def twoConsumers =
    count("def callTwo[R](f: Any => R, g: Any => R): R = f(1)", "callTwo") === Count.Finite(2)

  def feed = count("def feed[A, R](a: A, f: Any => R): R = f(a)", "feed") === Count.Finite(1)

  // Arguments before the method (owner ruling 2026-12-21): f's Any is its input (1), g's its output,
  // a top the body cannot observe, so g is one value and the count is the result's choices. loop:
  // a and f(()) (f(g(a)) is f(()) again), 2 (it was ω). h: Boolean's 2 choices, 2 (it was ω); a
  // String result, ω choices, ω (it was ε₀ under the old exponent). k: 2. An opaque X is no top: g
  // carries a's X, so a, f(g(a)), f(g(f(g(a)))), … are distinct, ω (unchanged).
  def loop =
    (count("def loop[A](a: A, f: Any => A, g: A => Any): A = a", "loop") === Count.Finite(2))
      .and(count("def h(g: Unit => Any): Boolean = true", "h") === Count.Finite(2))
      .and(count("def h(g: Unit => Any): String = \"\"", "h") === Count.Countable)
      .and(count("def k[A](a: A, g: A => Any): Boolean = true", "k") === Count.Finite(2))
      .and(count("def loop[A, X](a: A, f: X => A, g: A => X): A = a", "loop") === Count.Countable)

  // Any is always inhabited: f(()) is the one choice, and g, one value, adds none — not the 0 an
  // uninhabited X gives (it was refused).
  def unseeded =
    (count("def u[A](f: Any => A, g: A => Any): A = f(())", "u") === Count.Finite(1))
      .and(count("def u[A, X](f: X => A, g: A => X): A = ???", "u") === Count.Finite(0))

  // An output top is ω, and a sum keeps what is beside it: Option[Any] is ω + 1, Either[Any, Any]
  // ω + ω, A => Any ω^1, and a Box holding an Any ω (all were ε₀).
  def structural =
    (count("def opt: Option[Any] = None", "opt") === Count.Infinite(Card.Omega + Card.one))
      .and(
        count("def e: Either[Any, Any] = Left(())", "e") === Count.Infinite(Card.Omega + Card.Omega)
      )
      .and(count("def f[A](a: A): A => Any = _ => a", "f") === Count.Countable)
      .and(
        count(
          "case class Box(x: Any)\ndef same(b: Box, c: Box): Box = b",
          "same"
        ) === Count.Countable
      )

  // AnyRef, Matchable and Object are read as Any; AnyVal stays a top on the method side too.
  def otherTops =
    (count("def r: AnyRef = \"\"", "r") === Count.Countable)
      .and(count("def m: Matchable = ()", "m") === Count.Countable)
      .and(count("def v: AnyVal = ()", "v") === Count.Countable)
      .and(count("def o: Object = \"\"", "o") === Count.Countable)

  def qualified =
    (count("def q: scala.Any = ()", "q") === Count.Countable)
      .and(count("def j: java.lang.Object = \"\"", "j") === Count.Countable)

  // Only the length of `xs` is observable: finitely describable predicates on it are ω many. A
  // repeated parameter is a possibly empty list (Σ_{n≥0} Xⁿ): `f()` is a call, so `first` has no
  // total implementation, 0; the same over a List. With a default beside them every length has
  // an A: `default` at 0, one of n + 1 values at n, ω.
  def repeated =
    (count("def f(xs: Any*): Boolean = true", "f") === Count.Countable)
      .and(count("def first[A](xs: A*): A = xs.head", "first") === Count.Finite(0))
      .and(count("def first[A](xs: List[A]): A = xs.head", "first") === Count.Finite(0))
      .and(count("def f[A](default: A, xs: A*): A = default", "f") === Count.Countable)
      .and(count("def f[A](default: A, xs: List[A]): A = default", "f") === Count.Countable)

  // `that` carries nothing: equals reads n (2) and that (1), 2^2.
  def equalsOverride =
    count(
      "final class E(val n: Boolean) { override def equals(that: Any): Boolean = n }",
      "E.equals"
    ) === Count.Finite(4)

  // An inline method counts as a def: a top-typed parameter is one value (2^1), a top result ω, so
  // ω^2 of a Boolean.
  def inlineTop =
    (count("inline def ik(x: Any): Boolean = true", "ik") === Count.Finite(2))
      .and(count("inline def ir(b: Boolean): Any = b", "ir") === Count.Power)

  // Option[Any] as an input is 1 + 1 = 2 values (a Boolean of it: 2^2), as an output ω + 1, so
  // (ω + 1)^2 = ωⁿ + 2ω + 1 of a Boolean. A Set[Any] input's size is not known: empty or not, 2
  // values (2^2 Booleans); as an output it is ω, ω^2 of a Boolean, and a val ω. Map[Any, Boolean]
  // as an input is 3 values (2^3), as an output ω, ω^2 of a Boolean.
  def containers =
    (count("def oi(o: Option[Any]): Boolean = true", "oi") === Count.Finite(4))
      .and(
        count("def oo(b: Boolean): Option[Any] = None", "oo") === Count.Infinite(
          Card.Power + Card.Omega + Card.Omega + Card.one
        )
      )
      .and(count("def si(s: Set[Any]): Boolean = true", "si") === Count.Finite(4))
      .and(count("def so(b: Boolean): Set[Any] = Set.empty", "so") === Count.Power)
      .and(count("val sv: Set[Any] = Set.empty", "sv") === Count.Countable)
      .and(count("def mi(m: Map[Any, Boolean]): Boolean = true", "mi") === Count.Finite(8))
      .and(count("def mo(b: Boolean): Map[Any, Boolean] = Map.empty", "mo") === Count.Power)

  // AnyRef, Object and Matchable are Any (v1.md §2): one value as an input (2^1), the unit of `&`
  // (A & AnyRef is A: 1, it was refused), absorbing in a union (A | AnyRef is ω, an output).
  def referenceTops =
    (count("def ai(x: AnyRef, y: java.lang.Object): Boolean = true", "ai") === Count.Finite(2))
      .and(count("def mt[A](a: A): A & AnyRef = ???", "mt") === Count.Finite(1))
      .and(count("def mm[A](a: A): A & Matchable = a", "mm") === Count.Finite(1))
      .and(count("def ab[A](a: A): A | AnyRef = a", "ab") === Count.Countable)

  def shadowAlias =
    count("type Any = Boolean\ndef shadow(): Any = true", "shadow") === Count.Finite(2)

  def shadowBinder = count("def p[Any](x: Any, y: Any): Any = x", "p") === Count.Finite(2)

  // An explicit, resolved import shadows the builtin (v1.md §2): `Any` is the withheld `ext.Any`,
  // an unsupplied declaration, `?`.
  def shadowImport =
    reasonContains("import ext.Any\ndef imp(): Any = ???" + ext("class Any"), "imp", missingExt)

  // Inside O, `Any` is Base's Boolean: no absorption, no unit of `&`, no top result. Red |
  // Boolean has 4 values over Red's 2 → 4^2; a Boolean over 2 inputs → 2^2. Red & Boolean: two
  // final classes share no instance (`World.meet`), so the result is empty → 0^2 = 0.
  def shadowInherited = {
    val code = colours + "trait Base { type Any = Boolean }\nobject O extends Base { " +
      "def f(x: Red): Red | Any = x; def g(x: Red): Any = ???; def h(x: Red): Red & Any = ??? }"
    (count(code, "O.f") === Count.Finite(16))
      .and(count(code, "O.g") === Count.Finite(4))
      .and(count(code, "O.h") === Count.Finite(0))
  }

  // `Function1[Any, R]` is `Any => R`: its Any is the arrow's input, so consume(()) is the one R.
  def existential =
    (count("def m[R](consume: Function1[?, R]): R = ???", "m") === Count.Finite(0))
      .and(count("def m[R](consume: Function1[Any, R]): R = ???", "m") === Count.Finite(1))

  // Ext could declare `type Unit = Boolean` and `type Any = Boolean` (g and h would have 2), but a
  // declaration outside the sources is assumed to rebind no builtin name (the never-shadowed
  // assumption): g's Unit result is one-valued, one implementation, so is a supplied self type's
  // unsupplied parent. h's Any result is an output (ω) raised to what the receiver holds, and the
  // withheld self type's members are part of it, which nothing supplied lists: `?`, an unsupplied
  // declaration (v1.md §2). Today the front end refuses h for reading no self type yet.
  def foreignSelf = {
    val code =
      "import ext.Ext\ntrait T { self: Ext => def g(): Unit; def h(): Any }" + ext("trait Ext")
    (count(code, "T.g") === Count.Finite(1))
      .and(reasonContains(code, "T.h", missingExt))
  }

  def selfUnsuppliedParent =
    count(
      "trait Base extends ext.X\ntrait T { self: Base => def g(): Unit; def h(): Any }" +
        ext("trait X"),
      "T.g"
    ) === Count.Finite(1)

  def suppliedSelf =
    count("trait Base { def x: Int }\ntrait T { self: Base => def g(): Unit }", "T.g") ===
      Count.Finite(1)

  // `import Defs.*` brings what `Defs` inherits from `ext.X`; the withheld X declares neither `Any`
  // nor `Unit`, so the compiler binds the builtins (D3): k reads its top input as one value, a
  // Boolean, 2; f's result is Unit, 1. (With `trait X { type Any = Boolean }` k would be 4.)
  def importedObject = {
    val code =
      "object Defs extends ext.X\nobject W { import Defs.*; def k(x: Any): Boolean = true\n" +
        "  def f(s: ext.Schema): Unit = () }" + ext("trait X\nclass Schema")
    (count(code, "W.k") === Count.Finite(2)).and(count(code, "W.f") === Count.Finite(1))
  }

  // The package object's unsupplied parent rebinds no builtin name (the never-shadowed assumption):
  // k reads a top as (), so it is a Boolean, 2; r's result is an output top, ω, so ω^2 of a Boolean.
  def packageObject = {
    val code = "package p\npackage object p2 extends ext.X\npackage p2 {\n" +
      "  object M { def k(x: Any): Boolean = true; def r(b: Boolean): Any = b } }" + ext("trait X")
    (count(code, "p.p2.M.k") === Count.Finite(2)).and(count(code, "p.p2.M.r") === Count.Power)
  }

  // An unsupplied wildcard import rebinds neither `Any` nor `Unit` (the never-shadowed
  // assumption): g's Any result is an output, ω, and f's Unit one-valued, 1, whatever `Schema` is.
  // The wildcard export of the withheld `ext.defs`, which declares no `Unit`, leaves the builtin as
  // the compiler binds it (D3): 1.
  def foreignWildcard = {
    val imported = "import ext.*\ndef g(): Any = ()\ndef f(s: Schema): Unit = ()" + schema
    val exported = "object E { export ext.defs.*; def f(s: ext.Schema): Unit = () }" +
      ext("object defs\nclass Schema")
    (count(imported, "g") === Count.Countable)
      .and(count(imported, "f") === Count.Finite(1))
      .and(count(exported, "E.f") === Count.Finite(1))
  }

  // Scala 3.9.0 reads `final class E(val a: Any) extends ext.X` with `scala.Any` even when X
  // declares `type Any = Boolean`; the members inside see X's. The withheld X declares none, and an
  // unsupplied parent rebinds no root-import name (v1.md §2): k's result is `scala.Any`, an output,
  // ω. E is final and passes X nothing (owner ruling 2026-12-22), so X's members are concrete code
  // over E's fields, and k reads a (an input top, one value) and n (2): ω^2, the ωⁿ tier. Today the
  // front end refuses k for the package `ext`.
  def ctorOutsideParents = {
    val code =
      "final class E(val a: Any, val n: Boolean) extends ext.X { def k(): Any = a }" + ext(
        "trait X"
      )
    (count(code, "E.<init>") === Count.Finite(2)).and(count(code, "E.k") === Count.Power)
  }

  // Inside S2, `Any` is X's Boolean, but the field `a` is typed outside the template: scala.Any, one
  // value. get2 reads a (1) and b (2): 2^2. A body alias is out of reach of the parameters too: in
  // C, x is scala.Any and m's result is the body's Boolean, so m is 2^2 and C.<init> is 1 · 2.
  def fieldCapture = {
    val parents = "trait X { type Any = Boolean }\n" +
      "final class S2(val a: Any, val b: Boolean) extends X { def get2: Boolean = b }"
    val body =
      "final class C(val x: Any, val b: Boolean) { type Any = Boolean; def m(): Any = true }"
    (count(parents, "S2.get2") === Count.Finite(4))
      .and(count(body, "C.m") === Count.Finite(4))
      .and(count(body, "C.<init>") === Count.Finite(2))
  }

  // `package extp; package inner` opens extp's members; with no unit of extp supplied, one could be
  // `type Any = Boolean` (Scala 3.9.0 compiles `val b: Boolean = extp.inner.U.f()` beside it), but
  // none is assumed (the never-shadowed assumption): f's Any result is an output, ω; g's Unit, 1.
  def chainedPackage = {
    val chained = "package extp\npackage inner\n" +
      "object U { def f(): Any = true; def g(x: Foo): Unit = () }"
    val supplied = "package extp\ntrait Foo"
    val alone = chained + cardinality.Compiled.withheld(supplied)
    (count(alone, "extp.inner.U.f") === Count.Countable)
      .and(
        count(alone, "extp.inner.U.g") === Count.Finite(1)
      )
      .and(
        countIn("A.scala" -> chained, "B.scala" -> supplied)("extp.inner.U.f") === Count.Countable
      )
      .and(
        countIn("A.scala" -> chained, "B.scala" -> supplied)("extp.inner.U.g") === Count.Finite(1)
      )
  }

  def suppliedObject =
    count("object Defs\nobject W { import Defs.*; def k(x: Any): Boolean = true }", "W.k") ===
      Count.Finite(2)

  // `A <:< Any` (or `<:< AnyRef`) imposes nothing on A: the proof is one value, so ev is x alone,
  // 1 (it was refused). `Any <:< A` and `A =:= Any` still are.
  def evidence =
    (count("def ev[A](x: A)(using e: A <:< Any): A = x", "ev") === Count.Finite(1))
      .and(count("def er[A](x: A)(using e: A <:< AnyRef): A = x", "er") === Count.Finite(1))
      .and(
        count("def eb[A](b: Boolean)(using e: A <:< Any): Boolean = b", "eb") === Count.Finite(4)
      )
      .and(
        reasonContains(
          "def ev[A](x: A)(using e: Any <:< A): A = x",
          "ev",
          "unsupported evidence relationship"
        )
      )

  private val codec =
    "import ext.Schema\ntrait Codec[A] { def schema: Schema; def encode(a: A): Any; " +
      "def run(a: A): Unit; def both(a: A): (Unit, Any); def bad(a: A): Schema }" + schema

  // Outside its scope `Owner.Leak` counts 1 (rule F); the Unit result is one value whatever the
  // input. An Any result is an output (ω, v1.md §2), not one-valued (rule O does not apply): the
  // receiver's `schema` is the withheld `ext.Schema`, an unsupplied declaration, so `?`.
  def terminalResults =
    reasonContains(codec, "Codec.encode", missingExt)
      .and(count(codec, "Codec.run") === Count.Finite(1))
      .and(reasonContains(codec, "Codec.both", missingExt))
      .and(
        count(
          "object Owner { opaque type Leak = Boolean }\n" +
            "def consume[A](xs: Owner.Leak*): Unit = ()",
          "consume"
        ) === Count.Finite(1)
      )

  // `Nothing => Boolean` has one value, the empty function; so has `Option[Nothing]`.
  def terminalValues = {
    val code = "import ext.Schema\ncase object Green\ndef g(s: Schema): Green.type = Green\n" +
      "def h(s: Schema): Option[Nothing] = None\ndef k(s: Schema): Nothing => Boolean = x => x" +
      schema
    (count(code, "g") === Count.Finite(1))
      .and(count(code, "h") === Count.Finite(1))
      .and(count(code, "k") === Count.Finite(1))
  }

  // A Schema result, or a Boolean of a Schema, has as many values as the withheld `ext.Schema`,
  // which nothing supplied lists: `?`, an unsupplied declaration (v1.md §2).
  def nonTerminal =
    reasonContains(codec, "Codec.bad", missingExt)
      .and(
        reasonContains(
          "import ext.Schema\ndef b(s: Schema): Boolean = true" + schema,
          "b",
          missingExt
        )
      )

  // A `given` selector imports given instances, which are terms: `import x.y.{given Unit}` binds no
  // type name, so `Unit` is the root one and the goal has one value (Scala 3.9.0 compiles `def y():
  // Unit = ()` after `import Defs.{given Unit}` with `Defs.Unit = Boolean`).
  def rebinding =
    count(
      "import ext.Schema\nimport x.y.{given Unit}\ndef y(): Unit = ()" + cardinality.Compiled
        .withheld(
          "package ext { class Schema }\npackage x { object y { given Unit = () } }"
        ),
      "y"
    ) === Count.Finite(1)

  def rebindingTops =
    (count(
      "import x.y.{given Any}\ndef r(): Any = ()" + givenIn("Any = 0"),
      "r"
    ) === Count.Countable)
      .and(
        count("import x.y.{given Null}\ndef r(): Unit = ()" + givenIn("Null = null"), "r") ===
          Count.Finite(1)
      )

  // A constructor is counted like a method: its slots are inputs, and the withheld `Schema` slot
  // has a space nothing supplied lists, so `?`, an unsupplied declaration (v1.md §2).
  def constructorGoal =
    reasonContains(
      "import ext.Schema\ncase class C(s: Schema, u: Unit)" + schema,
      "C.<init>",
      missingExt
    )

  // `A | Any` is Any, an output: ω. `Red | Null | Any` is Any too, ω over Red's 2 inputs: ω^2, the
  // ωⁿ tier (the old pin ω left out the input). `Schema | Any` is Any even with `Schema` withheld
  // (rule U), and s has no input: ω; today the front end refuses it for the package `ext`.
  // `Schema | Top` is Any, but t's input is the withheld `Schema`: `?`, an unsupplied declaration
  // (v1.md §2).
  def absorbAny =
    (count("def a[A](a: A): A | Any = a", "a") === Count.Countable)
      .and(count(colours + "def b(r: Red): Red | Null | Any = r", "b") === Count.Power)
      .and(
        count("import ext.Schema\ndef s(): Schema | Any = ()" + schema, "s") === Count.Countable
      )
      .and(
        reasonContains(
          "type Top = Any\nimport ext.Schema\ndef t(s: Schema): Schema | Top = s" + schema,
          "t",
          missingExt
        )
      )

  def meetAny = count("def m[A](a: A): A & Any = a", "m") === Count.Finite(1)

  // Fail | Missing is Fail: 2 values, and f splits in 2 → 2^2.
  def absorbSubtype =
    (count(fail + "def a(f: Fail): Fail | Missing = f", "a") === Count.Finite(4))
      .and(
        count(fail + "def a(f: Fail): Fail | Missing = f", "a") === count(
          fail + "def b(f: Fail): Fail = f",
          "b"
        )
      )

  def topLikeTwice =
    count("def t(x: AnyRef): AnyRef | Object = x", "t") === Count.Countable

  def anyBoxCtor = count("case class AnyBox(x: Any)", "AnyBox.<init>") === Count.Finite(1)

  def walkCtor =
    count("final class Walk(val cur: Any, val n: Int)", "Walk.<init>") ===
      Count.Finite(BigInt(2).pow(32))

  // A parameter of a class type is an input: its fields are read as the constructor's are, so
  // `g(w: Walk)` is `g(cur: Any, n: Int)` — 1 · 2^32 inputs, 2^(2^32) Booleans — and
  // `g(b: AnyBox)` is `g(x: Any)`: one input, 2 Booleans. The type's stored ω (walkType) is not
  // the parameter's reading.
  def classParams = {
    val walk = "final class Walk(val cur: Any, val n: Int)\n"
    val box = "case class AnyBox(x: Any)\n"
    (count(walk + "def g(w: Walk): Boolean = ???", "g") ===
      count("def g(cur: Any, n: Int): Boolean = ???", "g"))
      .and(count(walk + "def g(w: Walk): Boolean = ???", "g").render === "2^(2^32)")
      .and(count(box + "def g(b: AnyBox): Boolean = ???", "g") === Count.Finite(2))
      .and(count("def g(x: Any): Boolean = ???", "g") === Count.Finite(2))
  }

  // The definition Walk stores what a value holds: Any is ω there (v1.md §2), so Walk is ω · 2^32,
  // the capacity ≤2^32·ω, the tuple (Any, Int)'s value space too (it was ε₀, then ω). Its constructor row reads cur as an
  // input: 1 · 2^32 (walkCtor). A top behind an alias is ω on the stored side too, not refused.
  def walkType = {
    def stored(code: String, name: String) =
      cardinality.Compiled
        .definitions(code)
        .find(_.name == name)
        .flatMap(_.size)
        .map(_.render)
    val walk = "final class Walk(val cur: Any, val n: Int)"
    (stored(walk, "Walk") === Some("≤2^32·ω"))
      .and(stored("type P = (Any, Int)", "P") === Some("≤2^32·ω"))
      .and(count(walk, "Walk.<init>") === Count.Finite(BigInt(2).pow(32)))
      .and(stored("type Top = Any\nfinal case class TA(x: Top, b: Boolean)", "TA") === Some("2ω"))
      .and(stored("type R = AnyRef", "R") === Some("ω"))
      .and(stored("type O = java.lang.Object", "O") === Some("ω"))
      .and(stored("type M = Matchable", "M") === Some("ω"))
      .and(stored("type S = Set[Any]", "S") === Some("ω"))
  }

  // A constructor is a method (owner ruling 2026-12-21): f: Unit => Any returns a top its body
  // cannot observe, one value, so K is 1 · 2 = 2 (it was the bound 2ω).
  def outputSlot =
    count("final case class K(f: Unit => Any, b: Boolean)", "K.<init>") === Count.Finite(2)

  // Before: the estimate read `cur: Any` as everything (ε₀). Now cur is an input top, 1; parents
  // an Array of () one per length, ω; parentsLen 2^32: 1 × lengths × 2^32, so the bound ≤2^32·ω.
  def walkResCtor = {
    val walk = count(
      "final class WalkRes(val cur: Any, val parents: Array[Any], val parentsLen: Int)",
      "WalkRes.<init>"
    )
    (walk.tier must beSome(cardinality.capacity.Tiers.Omega)).and(walk.render === "≤2^32·ω")
  }

  def nullCtor = {
    val code = colours + "case class N(x: Null)\ncase class NB(x: Boolean | Null)\n" +
      "case class R(x: Red | Blue)\ncase class T(x: Option[Any], y: Any => Boolean)"
    // T's slots are inputs: Option[Any] is 2, and `Any => Boolean` reads its Any as its own
    // arrow's input, one value, so 2^1 functions: 2 · 2 = 4 (ideal-dc read that Any positive, ε₀).
    (count(code, "N.<init>") === Count.Finite(0))
      .and(count(code, "NB.<init>") === Count.Finite(2))
      .and(count(code, "R.<init>") === Count.Finite(3))
      .and(count(code, "T.<init>") === Count.Finite(4))
  }

  // The method side reads the alias's Any as (); the estimate would read it as everything. Through
  // `Arr`, `Array[Any]` is the sequences of () — one per length, countably many: an infinite closed
  // position keeps the estimate's tier, so the row is the bound ω (`Bounded`), not a count.
  def aliasedTopCtor = {
    val code = "type Top = Any\nfinal case class TA(x: Top)\ntype Fn = Any => Boolean\n" +
      "final case class TC(f: Fn)\ntype Arr = Array[Any]\nfinal case class TB(a: Arr)"
    val slots = "type Fn[A] = Any => A\nfinal case class W[A](f: Fn[A])\n" +
      "final case class V[A](f: Any => A)"
    (count(code, "TA.<init>") === Count.Finite(1))
      // TC's f is read first: Any is f's input, one value, so 2^1 functions — 2.
      .and(count(code, "TC.<init>") === Count.Finite(2))
      .and(count(code, "TB.<init>") === Count.Bounded(EffectiveOmega))
      .and(count(slots, "W.<init>") === count(slots, "V.<init>"))
  }

  // A constructor is a method: x is an input, so the alias's top is one value, and O.type a stable
  // path's one value: (1 · 1) · 2 = 2, read on the method side (it was refused: `constructor
  // position reads a top type or Null through an alias`); so is the top spelled directly. The type
  // as a value is the stored side's: Top is ω there, ω · 1 · 2 = 2ω.
  def aliasSingletonCtor = {
    val code = "type Top = Any\nobject O\nfinal case class K(x: (Top, O.type), b: Boolean)\n" +
      "final case class D(x: (Any, O.type), b: Boolean)"
    val stored = cardinality.Compiled
      .definitions(code)
      .find(_.name == "K")
      .flatMap(_.size)
      .map(_.render)
    (count(code, "K.<init>") === Count.Finite(2))
      .and(count(code, "D.<init>") === Count.Finite(2))
      .and(stored === Some("2ω"))
  }

  def nothingBinderCtor =
    count("final case class KN[Nothing](x: Null, b: Boolean)", "KN.<init>") === Count.Finite(0)

  // An Array[Null] holds only the empty array (`new Array[Null](0)` needs no ClassTag the type
  // lacks: Scala 3.9.0 fixture), so the slot is 1 and the case class 2. A source alias named
  // `Nothing` does not reach `Null`: still 2.
  def nothingAliasCtor = {
    val slot = "final case class NA(x: Array[Null], b: Boolean)"
    (count(slot, "NA.<init>") === Count.Finite(2))
      .and(count("type Nothing = Boolean\n" + slot, "NA.<init>") === Count.Finite(2))
  }

  // A slot is an input (v1.md §2), and a Set's elements or a Map's keys and values take the
  // container's place: Any is one value there, so Set[Any] is 2 (empty or not), Map[Any, Boolean] 3,
  // Set[(Any, Boolean)] 2^2, Bag[Any]'s Set 2; a Map's values and an Option's are 1 too
  // (Map[Boolean, Any]: 2^2), and a source class the method side reads whole is 1 (Box[Any]).
  def mergingCtor = {
    val code = "final case class S1(x: Set[Any])\nfinal case class M1(m: Map[Any, Boolean])\n" +
      "final case class MV(m: Map[Boolean, Any])\nfinal case class O1(x: Option[Any])\n" +
      "final case class ST(x: Set[(Any, Boolean)])\nfinal case class Bag[A](s: Set[A])\n" +
      "final case class WBag(b: Bag[Any])\nfinal case class Box[A](a: A)\n" +
      "final case class WBox(b: Box[Any])\nfinal case class SU(x: Set[Unit])"
    (count(code, "S1.<init>") === Count.Finite(2))
      .and(count(code, "M1.<init>") === Count.Finite(3))
      .and(count(code, "ST.<init>") === Count.Finite(4))
      .and(count(code, "WBag.<init>") === Count.Finite(2))
      .and(count(code, "MV.<init>") === Count.Finite(4))
      .and(count(code, "O1.<init>") === Count.Finite(2))
      .and(count(code, "WBox.<init>") === Count.Finite(1))
      .and(count(code, "SU.<init>") === Count.Finite(2))
  }

  // The rewrite builds a new tree, which has no position of its own: the estimate reads it in the
  // scope of the slot it was rebuilt from, where Red is O's one value, not the package's two.
  def rewrittenScope = {
    val code =
      "package p\nfinal case class Red(b: Boolean)\nobject O {\n  final case class Red()\n" +
        "  final case class Box(f: (Any, Red))\n" +
        "  final case class Opt(f: Option[(Any, Red)], k: Boolean)\n}"
    (count(code, "p.O.Box.<init>") === Count.Finite(1))
      .and(count(code, "p.O.Opt.<init>") === Count.Finite(4))
  }

  // Red: 2, Blue: 1 → 3 results per branch of r.level → 3^2.
  def sumOut =
    count(colours + "def out(r: Red, b: Blue): Red | Blue = r", "out") === Count.Finite(9)

  // 3 input values → Boolean^3.
  def sumIn =
    count(colours + "def in(u: Red | Blue): Boolean = true", "in") === Count.Finite(8)

  // 1 + 4 values per branch, p splits into 4 → 5^4.
  def singletonTuple =
    count(
      "case object Green\ndef t(p: (Boolean, Boolean)): Green.type | (Boolean, Boolean) = Green",
      "t"
    ) === Count.Finite(625)

  // 2 + 1 + 2 results; r.level × f → 4 branches → 5^4.
  def nested =
    count(colours + fail + "def n(r: Red, b: Blue, f: Fail): Red | (Blue | Fail) = r", "n") ===
      Count.Finite(625)

  // r: 4 cases × fb.level 2 → 8 branches, 2 Reds each → 2^8.
  def alias =
    count(colours + fail + "type Result = Fail | Red\ndef g(r: Result, fb: Red): Red = fb", "g") ===
      Count.Finite(256)

  // Red | Blue | Green: 4 values over Red's 2 → 4^2, through a plain or a parameterised alias,
  // an alias of an application, or an application on its own (Red | Blue: 3^2).
  def aliasNested = {
    val code = colours + "case object Green\ntype RB = Red | Blue\ntype Or[A, B] = A | B\n" +
      "type ORB = Or[Red, Blue]\n"
    (count(code + "def a(r: Red): RB | Green.type = r", "a") === Count.Finite(16))
      .and(count(code + "def c(r: Red): Or[Red, Blue] | Green.type = r", "c") === Count.Finite(16))
      .and(count(code + "def e(r: Red): ORB | Green.type = r", "e") === Count.Finite(16))
      .and(count(code + "def f(r: Red): Or[RB, Green.type] = r", "f") === Count.Finite(16))
      .and(count(code + "def b(r: Red): Or[Red, Blue] = r", "b") === Count.Finite(9))
  }

  def nullMix = count(colours + "def nm(r: Red): Red | Blue | Null = r", "nm") === Count.Finite(9)

  def sameClass =
    count(
      "package p\nfinal case class Red(level: Boolean)\ndef s(r: Red): Red | p.Red = r",
      "p.s"
    ) ===
      Count.Finite(4)

  // Unit | Boolean: 3 values; Option[Boolean] | Either[Unit, Unit]: 5 values over 3 inputs.
  def builtins =
    (count("def ue(x: Unit): Unit | Boolean = x", "ue") === Count.Finite(3))
      .and(
        count("def oe(x: Option[Boolean]): Option[Boolean] | Either[Unit, Unit] = x", "oe") ===
          Count.Finite(125)
      )

  private val families =
    "sealed trait P\nsealed trait Q\ncase object P1 extends P\ncase object Q1 extends Q\n"

  def sealedApart = count(families + "def pq(p: P): P | Q = p", "pq") === Count.Finite(2)

  // Color: 2 cases, Q: 1 → 3 results over 2 inputs.
  def enumApart =
    count(
      "enum Color { case R, G }\nsealed trait Q\ncase object Q1 extends Q\n" +
        "def cq(c: Color): Color | Q = c",
      "cq"
    ) === Count.Finite(9)

  // A declaration outside the sources — named, or imported from a path not supplied — cannot
  // extend the sources that depend on it.
  def foreignParent =
    (count(
      "sealed trait P\ncase object P1 extends P with ext.Mixin\n" +
        "sealed trait Q\ncase object Q1 extends Q with ext.Other\ndef pq(p: P): P | Q = p" + mixins,
      "pq"
    ) === Count.Finite(2)).and(
      count(
        "import ext.{Mixin, Other}\nsealed trait P\ncase object P1 extends P with Mixin\n" +
          "sealed trait Q\ncase object Q1 extends Q with Other\ndef pq(p: P): P | Q = p" + mixins,
        "pq"
      ) === Count.Finite(2)
    )

  // A type parameter has no runtime class (rule U (1)): the union is not shown a sum, `?`.
  def param =
    reasonContains(colours + "def p[A](a: A, r: Red): A | Red = r", "p", detail)

  // One erased class carries both alternatives (rule U (2)): no class test tells them apart, so the
  // union is not shown a sum, `?`.
  def sameRuntimeClass =
    reasonContains(
      "final case class Box[T](t: T)\n" +
        "def b(a: Box[Boolean], c: Box[Unit]): Box[Boolean] | Box[Unit] = a",
      "b",
      detail
    ).and(
      reasonContains(
        "def l(x: (Int, Int)): (Int, Int) | (String, String) = x",
        "l",
        detail
      )
    ).and(
      reasonContains(
        "def o(x: Option[Boolean]): Option[Boolean] | Option[Unit] = x",
        "o",
        detail
      )
    )

  // Inside the scope, Age is Boolean: one alternative, 4 branches, 2 results each. Outside it, Age
  // has no runtime class of its own (rule U (1)), its erased class being Boolean's: `?`.
  def opaqueOutside = {
    val code = "object S { opaque type Age = Boolean; def mk(b: Boolean): Age = b; " +
      "def inside(a: Age, b: Boolean): Age | Boolean = b }\n" +
      "def u(a: S.Age, b: Boolean): S.Age | Boolean = b"
    reasonContains(code, "u", detail)
      .and(count(code, "S.inside") === Count.Finite(16))
  }

  // AnyRef absorbs a union as Any does (v1.md §2): AnyRef | Boolean is AnyRef, an output, ω (it
  // was refused: boxing makes a Boolean an AnyRef). AnyVal keeps its own reading: Boolean <: AnyVal,
  // so AnyVal | Boolean is AnyVal, an output top, ω. Each of a Boolean: ω^2.
  def topLike =
    (count("def t(x: AnyRef, i: Boolean): AnyRef | Boolean = i", "t") === Count.Power)
      .and(count("def m(i: Boolean): Matchable | Boolean = i", "m") === Count.Power)
      .and(count("def v(i: Boolean): AnyVal | Boolean = i", "v") === Count.Power)

  // The alternative and the input `Json` are the withheld `ext.Json`: `?`, an unsupplied
  // declaration (v1.md §2).
  def missingDecl =
    reasonContains(
      "import ext.Json\nfinal case class Red(level: Boolean)\ndef m(j: Json, r: Red): Json | Red = r" +
        ext("class Json"),
      "m",
      missingExt
    )

  // `f(a)` is eliminated once (capabilities C10): `Red(level)` splits `level` (2) and `Blue` is one
  // case, and each of the three cases answers any of the three values `Red(true)`, `Red(false)`,
  // `Blue` — 3^3 = 27.
  def callableSum =
    count(colours + "def c[A](a: A)(f: A => Red | Blue): Red | Blue = f(a)", "c") ===
      Count.Finite(27)

  // PQ is a P and a Q: the families are not disjoint (rule U (3)), so the union is not a sum, `?`.
  def sharedCase =
    reasonContains(
      "sealed trait P\nsealed trait Q\ncase object P1 extends P\ncase object PQ extends P with Q\n" +
        "def pq(p: P): P | Q = p",
      "pq",
      detail
    )

  // X extends P through the alias PA, and Q: the families are not disjoint (rule U (3)), `?`.
  def aliasChild =
    reasonContains(
      "sealed trait P\ntype PA = P\ncase object X extends PA with Q\nsealed trait Q\n" +
        "case object Q1 extends Q\ncase object P1 extends P\ndef pq(p: P): P | Q = p",
      "pq",
      detail
    )

  // G is a Color and a Q, and Q's family holds an enum case, which its enumeration does not read
  // (rule U (4), checked first): `?`.
  def enumCase =
    reasonContains(
      "sealed trait Q\ncase object Q1 extends Q\nenum Color { case R; case G extends Color with Q }\n" +
        "def cq(c: Color): Color | Q = c",
      "cq",
      "an enum case under a sealed family: Color.G"
    )

  // Inside O, `Mixin` is the withheld `ext.Base.Mixin` (scalac resolved it, rule T): a dependency's
  // class, which cannot extend the sources that depend on it, so P and Q stay apart, as in
  // foreignParent. O is an object passing Base nothing (owner ruling 2026-12-22), so Base's members
  // are concrete code that adds no choice: P | Q is P1 + Q1, 2 results over p's one value, 2. Today
  // the front end refuses for the package `ext`.
  def unreadParent =
    count(
      "import ext.Base\nobject O extends Base {\n  sealed trait P\n  case object P1 extends P with Mixin\n" +
        "  sealed trait Q\n  case object Q1 extends Q with Mixin\n  def pq(p: P): P | Q = p\n}" +
        ext("trait Base { trait Mixin }"),
      "O.pq"
    ) === Count.Finite(2)

  def anonymousBoth =
    reasonContains(
      families + "val a: P = new P {}\nval b: Q = new Q {}\ndef pq(q: Q): P | Q = q",
      "pq",
      "sealed family has local or anonymous subclasses in its file"
    )

  // P is {P1, E.A}, but its shape reads P1 alone: Q's side proves the pair apart, so only the
  // family check stops the sum from counting 2 instead of 3^2.
  def unenumeratedChild =
    reasonContains(
      "sealed trait P\ncase object P1 extends P\nenum E { case A extends E with P }\n" +
        "sealed trait Q\ncase object Q1 extends Q\ndef pq(p: P): P | Q = p",
      "pq",
      "an enum case under a sealed family: E.A"
    )

  // `type Id[X] = X; case class C() extends Id[S]` is a child of S (Scala 3.9.0 warns that a match
  // on S1 alone misses C()), so S | Q has 3 values, not 2: S1, C, Q1. A supplied class applied to
  // the family (`Visitor[R]`) cannot be dealiased: R | Q is R1 + Q1.
  def aliasApplicationChild = {
    val code = "type Id[X] = X\ntrait Visitor[A]\nsealed trait S\nfinal case class S1() extends S\n" +
      "final case class C() extends Id[S]\nsealed trait Q\nfinal case class Q1() extends Q\n" +
      "sealed trait R\nfinal case class R1() extends R\nfinal case class V() extends Visitor[R]\n" +
      "def u(): S | Q = ???\ndef w(): R | Q = ???"
    (count(code, "u") === Count.Finite(3)).and(count(code, "w") === Count.Finite(2))
  }

  // Boxed[Boolean] | Boxed[Unit] is Box[Boolean] | Crate | Box[Unit]: Crate twice is one
  // alternative, and the erased Box carries two (rule U (2)): `?`.
  def aliasTwice =
    reasonContains(
      "final case class Box[T](t: T)\nfinal case class Crate()\ntype Boxed[A] = Box[A] | Crate\n" +
        "def b(x: Crate): Boxed[Boolean] | Boxed[Unit] = x",
      "b",
      detail
    )

}
