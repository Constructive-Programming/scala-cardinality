package cardinality.capacity

import cardinality.analysis.inhabitation.Inhabitation.Count
import org.specs2.Specification

// Where a name is read decides what it means (docs/research/stored-value-names.md): an import binds
// the statements after it, an export the whole template; a wildcard over a supplied namespace
// outranks another file's package member, one over a namespace no source supplies may bind
// anything; a qualifier's first name is every term binding Scala has; a match type's case body is
// read where the match type is written; and a constructor slot the estimate refuses has no number.
// Every expected number is derived in the comment above it (fixtures checked with scalac 3.9.0).
class NamespaceScopingSpec extends Specification {

  import Rows.*
  import Definition.Kind.*

  def is = s2"""
    Clauses bind where Scala binds them
      an import binds the statements after it only                $positionalImports
      a file's wildcard outranks another file's package member, in the library too  $libraryWildcards
      a wildcard names an object or a package as an identifier would  $wildcardSources
      a library wildcard binds the names its package declares     $unsuppliedWildcard
      an export binds its template                                 $exports
      an explicitly imported or bound constructor name is not the standard one  $modelledShadowing

    Term bindings and type bindings are Scala's
      a package value, a pattern variable and a self alias are first names  $termBindings
      a class member's owner binds as any type name does          $ownerShadowing
      an abstract type member shadows an outer type               $abstractMember
      an object's abstract type member is one value               $objectMember
      a generic definition named without arguments has no value space  $typeConstructor
      a bare generic definition named without arguments           $bareConstructor
      a match type's case body reads where the match type is written  $matchTypeContext

    Families and cycles say why they have no number
      a family with a subtype outside the body is not summed      $partialFamily
      a lazy field through an alias closes a lazy cycle           $lazyAlias
      packages are solved in the order their reads need           $packageOrder

    A refused constructor slot has no number
      a ground slot the estimate refuses is the row's reason       $groundSlot
      a slot over a type parameter of a read family is counted    $declarationSlot
      a refusal names its clause, and an unreduced match type once  $refusalReasons
    """

  private val x = "x/X.scala" -> "package x\nfinal case class Obj(b: Boolean)"

  // What the TASTy front end says of a withheld declaration: the member its classpath lacks.
  private val Missing = "not read from compiled classes yet: a member the classpath does not hold: "

  // `UseBare` precedes `import x.*`, so its `Obj` is package `p`'s from P1 (1 value); `After`
  // follows it, and the wildcard (precedence 3) outranks P1's package member (4): `x.Obj`, 2.
  // Read from package `r` through the library, the same: R1 = 1, R2 = 2.
  def positionalImports = {
    val files = List(
      x,
      "p/P1.scala" -> "package p\nfinal case class Obj(u: Unit)",
      "p/P2.scala" -> "package p\nfinal case class UseBare(o: Obj)\nimport x.*\nfinal case class After(o: Obj)",
      "r/R.scala" -> "package r\ntype R1 = p.UseBare\ntype R2 = p.After",
    )
    val found = rowsOf(files*)
    (found(("p.UseBare", Class)) === "1")
      .and(found(("p.After", Class)) === "2")
      .and(found(("r.R1", Alias)) === "1")
      .and(found(("r.R2", Alias)) === "2")
      .and(constructor("p.UseBare.<init>", files*) === Count.Finite(1))
      .and(constructor("p.After.<init>", files*) === Count.Finite(2))
  }

  // P2 imports `q.*`: `x.T` and `Obj` are `q`'s (Unit, 1 value each), not P1's (Boolean, 2) — a
  // wildcard outranks another file's package member. Read from package `r` through the library,
  // the same 1 (before, the library solved the package's files in one map and read P1's: 2).
  def libraryWildcards = {
    val files = List(
      "q/Q.scala" -> "package q\nobject x { type T = Unit }\nfinal case class Obj(u: Unit)",
      "p/P1.scala" -> "package p\nobject x { type T = Boolean }\nfinal case class Obj(b: Boolean)",
      "p/P2.scala" -> "package p\nimport q.*\ntype Y = x.T\nfinal case class UseBare(o: Obj)",
      "r/R.scala" -> "package r\ntype RY = p.Y\ntype RU = p.UseBare\nfinal case class HoldsU(u: p.UseBare)",
    )
    val found = rowsOf(files*)
    (found(("p.Y", Alias)) === "1")
      .and(found(("p.UseBare", Class)) === "1")
      .and(found(("r.RY", Alias)) === "1")
      .and(found(("r.RU", Alias)) === "1")
      .and(found(("r.HoldsU", Class)) === "1")
      .and(constructor("r.HoldsU.<init>", files*) === Count.Finite(1))
  }

  // `import Scanner.*` names the object of another file: its `Span(b: Boolean)` (2) outranks the
  // package's `Span(u: Unit)` (1). `import x.*` inside package `p` names `p.x`, the package's own
  // object (an identifier finds it before the root package `x`): `Obj(u: Unit)`, 1.
  def wildcardSources = {
    val scanner = List(
      "pw/A.scala" -> "package pw\nfinal case class Span(u: Unit)",
      "pw/B.scala" -> "package pw\nobject Scanner { final case class Span(b: Boolean) }",
      "pw/C.scala" -> "package pw\nimport Scanner.*\nfinal case class Use(s: Span)\ntype Y = Span",
    )
    val shadowed = List(
      x,
      "p/P1.scala" -> "package p\nobject x { final case class Obj(u: Unit) }",
      "p/P2.scala" -> "package p\nimport x.*\nfinal case class Use(o: Obj)",
    )
    (rowsOf(scanner*)(("pw.Use", Class)) === "2")
      .and(rowsOf(scanner*)(("pw.Y", Alias)) === "2")
      .and(constructor("pw.Use.<init>", scanner*) === Count.Finite(2))
      .and(rowsOf(shadowed*)(("p.Use", Class)) === "1")
      .and(constructor("p.Use.<init>", shadowed*) === Count.Finite(1))
  }

  // A wildcard outranks another file's package member and the root `scala.Int` alike: scalac binds
  // `StringBuilder` to `scala.collection.mutable.StringBuilder`, on the classpath, whose values are
  // the state of a `java.lang.StringBuilder` field its signature does not show. Counting it needs a
  // rule for a dependency class's hidden state (v1.md §1, required work, owner decision), so it is
  // `?` under the not-read-yet prefix, on both sides. The standard library's wildcards bind the
  // root names they declare by their rooted names, and mutable declares no `Int`: N is the root
  // Int's, ≤2^32. A name the file defines itself still outranks the wildcard (scalac reports an
  // outer definition and an inner import as ambiguous): `Own()` holds one value.
  def unsuppliedWildcard = {
    val files = List(
      "px/A.scala" -> "package px\nfinal case class StringBuilder(b: Boolean)",
      "px/B.scala" -> "package px\nimport scala.collection.mutable.*\nfinal case class UseSB(s: StringBuilder)\nfinal case class N(i: Int)\nfinal case class Own()\nfinal case class UseOwn(o: Own)",
    )
    val found = rowsOf(files*)
    val builder = "scala.collection.mutable.StringBuilder"
    (found(("px.UseSB", Class)) ===
      s"unresolved[not read from compiled classes yet: a class the algebra does not model: $builder]")
      .and(found(("px.N", Class)) === "≤2^32")
      .and(found(("px.UseOwn", Class)) === "1")
      .and(
        constructor("px.UseSB.<init>", files*) === Count.Unresolved(
          List(s"not read from compiled classes yet: a class of a dependency: $builder")
        )
      )
  }

  // `export x.Obj` makes `Obj` a member of `O`: inside `O` it is the export's, followed to
  // `x.Obj(b: Boolean)` (2), never the package's `Obj(u: Unit)` (1); an export of a name no source
  // supplies (the withheld `zz.Obj`) is `?`, an unsupplied declaration (v1.md §2), named by the
  // package the classpath lacks. `export Src.*` makes `Src.Obj(b: Boolean)` a member of `O2`, which
  // outranks the package's `Obj`: 2. The method side reads `O2`'s exported `Src.Obj` for `O2.U`'s
  // slot too, so the constructor's readings agree: 2.
  def exports = {
    val files = List(
      x,
      cardinality.Compiled.withheldFile("package zz\nclass Obj"),
      "p/P.scala" -> "package p\nfinal case class Obj(u: Unit)\nobject O { export x.Obj; final case class U(o: Obj); type Y = Obj }\nobject Src { final case class Obj(b: Boolean) }\nobject O2 { export Src.*; final case class U(o: Obj) }\nobject O3 { export zz.Obj; type Y = Obj }",
    )
    val found = rowsOf(files*)
    (found(("p.O.U", Class)) === "2")
      .and(found(("p.O.Y", Alias)) === "2")
      .and(found(("p.O3.Y", Alias)) === s"unresolved[${Missing}zz]")
      .and(found(("p.O2.U", Class)) === "2")
      // The method side reads `O2`'s exported `Src.Obj` too, so the two readings agree.
      .and(constructor("p.O2.U.<init>", files*) === Count.Finite(2))
  }

  // A bare `Option` or `List` the sources bind is that binding's: an explicit import of the
  // withheld `zz.Option`, an unsupplied declaration, `?` (v1.md §2); `java.util.List`, a sequence
  // (v1.md §2), whose `List[Nothing]` is only the empty one, 1; a source open trait with no
  // members, one value (closed world: the tuple of no members), a source sealed `Option` summed
  // through its slots — `Some[Boolean](a, b)` (4) plus `None` (1): 5. Unbound, `Option[Boolean]` is
  // the standard one: 1 + 2 = 3.
  def modelledShadowing = {
    val imported = rows(
      "import zz.Option\nimport java.util.List\nfinal case class UsesO(o: Option[Boolean])\nfinal case class J(xs: List[Nothing])" +
        cardinality.Compiled.withheld("package zz\nclass Option[A]")
    )
    val source = rows(
      "trait List[A]\nfinal case class UsesL(xs: List[Boolean])\nsealed trait Option[+A]\nfinal case class Some[+A](a: A, b: A) extends Option[A]\ncase object None extends Option[Nothing]\nfinal case class UsesO(o: Option[Boolean])"
    )
    (imported(("UsesO", Class)) === s"unresolved[${Missing}zz]")
      .and(imported(("J", Class)) === "1")
      .and(source(("UsesL", Class)) === "1")
      .and(source(("UsesO", Class)) === "5")
      .and(rows("final case class Plain(o: Option[Boolean])")(("Plain", Class)) === "3")
  }

  // `x` under `package a; package b` is the inner package's `val x: Foo` (Foo's `T = Boolean`, 2),
  // not package `a`'s object (Unit). `val (p, n) = (new Prism, 1)` binds `p`, which scalac types a
  // `Prism` (the compiled fixture supplies it, rule T): `p.X` is `Prism`'s `X = Boolean`, 2, never
  // the object `p`'s Unit (uncompiled, `p` had no type and `p.X` was its own reason). `self: Pr =>`
  // binds `self` to a `Pr`, whose
  // `X = Boolean` (2), not the object `self`'s Unit. scalac accepts `true` for each. The method side's
  // lookup refuses a path through the value `x` rather than read package `a`'s object (1), and the
  // constructor counts the estimate's 2.
  def termBindings = {
    val pkg = List(
      "A.scala" -> "package a\nobject x { type T = Unit }",
      "B.scala" -> "package a.b\nfinal class Foo { type T = Boolean }\nval x: Foo = new Foo",
      "C.scala" -> "package a\npackage b\ntype Y = x.T\nfinal case class UsesT(t: x.T)",
    )
    val local = rows(
      "object p { type X = Unit }\nfinal class Prism { type X = Boolean }\nfinal class H { val (p, n) = (new Prism, 1); type Y = p.X }\nobject self { type X = Unit }\nclass Pr { type X = Boolean }\ntrait T { self: Pr => type Y = self.X }"
    )
    (rowsOf(pkg*)(("a.b.Y", Alias)) === "2")
      .and(rowsOf(pkg*)(("a.b.UsesT", Class)) === "2")
      .and(constructor("a.b.UsesT.<init>", pkg*) === Count.Finite(2))
      .and(local(("H#Y", Alias)) === "2")
      .and(local(("T#Y", Alias)) === "2")
  }

  // `p: Prism` reads `p.X` through whatever `Prism` binds where `p` is: `O`'s alias `Prism =
  // Other`, or `Holder2`'s type parameter `Prism <: Other`, whose `X` is Other's concrete alias (no
  // subtype may override it) — never the package's class `Prism` (`X = Unit`, 1). Boolean, 2, both.
  def ownerShadowing = {
    val found = rows(
      "final class Prism { type X = Unit }\nclass Other { type X = Boolean }\nobject O { type Prism = Other; final class Holder(val p: Prism) { type Y = p.X } }\nfinal class Holder2[Prism <: Other](val p: Prism) { type Y = p.X }"
    )
    (found(("O.Holder#Y", Alias)) === "2").and(found(("Holder2#Y", Alias)) === "2")
  }

  // `U(w: W)` inside `Holder` holds `Holder`'s abstract `W` — `this.W`, which each instance
  // chooses (`Impl` puts Ints in it): a function of that choice, as of a parameter, never the outer
  // `W(b: Boolean)` (2). No code defines an object's abstract
  // member, so it is one value (owner ruling 2026-12-23; it was `open[V]`): `UV(v: V)` is 1.
  private val members =
    "final case class W(b: Boolean)\ntrait Holder { type W; final case class U(w: W) }\nobject Impl extends Holder { type W = Int }\nobject O { type V; final case class UV(v: V) }"

  def abstractMember = rows(members)(("Holder#U", Class)) === "instantiation[member W]"

  def objectMember = rows(members)(("O.UV", Class)) === "1"

  // `O.Pair2`, `O.One` and `Pair3` are type constructors: |Pair2[Nothing]| = 0, |Pair2[Boolean]|
  // = 4, so no one number is theirs (before: the template's placeholder ω, and 1).
  private val constructors =
    "object O { final case class Pair2[A](a: A, b: A); final case class One[A](u: Unit) }\ntype Qual = O.Pair2\ntype Qual1 = O.One\nfinal case class Pair3[A](a: A, b: A)\ntype Bare = Pair3"

  def typeConstructor = {
    val found = rows(constructors)
    (found(("Qual", Alias)) === "unresolved[type constructor: Pair2]")
      .and(found(("Qual1", Alias)) === "unresolved[type constructor: One]")
  }

  // `Bare = Pair3` is written as its eta-expansion (`[A] =>> Pair3[A]`), the constructor itself.
  def bareConstructor =
    rows(constructors)(("Bare", Alias)) === "unresolved[type constructor: Pair3]"

  // `O.M[Int]` takes `case Int => Span`, and that `Span` is bound where `M` is written: `O.Span(b:
  // Boolean)`, 2 — never the reader's `Span(u: Unit)` (1). Inside `P.Inner[Span]`, `M[Int]` is
  // `P.Span` too, never `Inner`'s type parameter. scalac accepts `O.Span(true)` and `P.Span(true)`.
  def matchTypeContext = {
    val code =
      "final case class Span(u: Unit)\nobject O { final case class Span(b: Boolean); type M[X] = X match { case Int => Span } }\ntype Y = O.M[Int]\nfinal case class UsesY(y: O.M[Int])\nobject P { final case class Span(b: Boolean); type M[X] = X match { case Int => Span }; final class Inner[Span](val s: Span) { type Z = M[Int] } }"
    val found = rows(code)
    (found(("Y", Alias)) === "2")
      .and(found(("UsesY", Class)) === "2")
      .and(found(("P.Inner#Z", Alias)) === "2")
      .and(constructor("UsesY.<init>", "M.scala" -> code) === Count.Finite(2))
  }

  // `P`'s subtypes are `D` (1) and the companion's `C(b: Boolean)` (2): 3, summed across the
  // companion. `A`'s are `X` (1) and the sealed `B`, whose own sum is `C(b: Boolean)` (2): 3. `Q`
  // has an anonymous instance in its file, a value no subtype enumerates: not summed, `?`, nor its
  // readers or constructor rows — whose method side names that cause once, in its own words.
  def partialFamily = {
    val code =
      "sealed trait P\ncase object D extends P\nobject P { final case class C(b: Boolean) extends P }\nfinal case class UsesP(p: P)\nsealed trait A\ncase object X extends A\nsealed trait B extends A\nfinal case class C(b: Boolean) extends B\nfinal case class UsesA(a: A)\nsealed trait Q\ncase object Q1 extends Q\nobject Make { val q: Q = new Q {} }\nfinal case class UsesQ(q: Q)"
    val found = rows(code)
    val anonymous = "not read from compiled classes yet: a family with an anonymous instance: Q"
    (found(("P", Abstract)) === "3")
      .and(found(("UsesP", Class)) === "3")
      .and(found(("UsesA", Class)) === "3")
      .and(found(("UsesQ", Class)) === s"unresolved[$anonymous]")
      .and(constructor("UsesP.<init>", "S.scala" -> code) === Count.Finite(3))
      .and(
        constructor("UsesQ.<init>", "S.scala" -> code) === Count.Unresolved(
          List(
            "not read from compiled classes yet: a constructor position the method side refuses: " +
              "sealed family has local or anonymous subclasses in its file: Q"
          )
        )
      )
  }

  // `tail: Thunk` with `type Thunk = () => Cell` is a lazy field: `Cell(s: S)` and `S` form a lazy
  // cycle through the strict `s: S`, tied by `lazy val c: Cell = Cell(new S(true, () => c))`: per
  // lap 2 × 1, 2^ω = ω, the alias read again at the lap's values. `Pair(p: (Boolean, Next))` holds
  // the alias inside a tuple: Pair = νX. 2·X = ω. So is `Node(b: Boolean, next: Next)`.
  def lazyAlias = {
    val found = rows(
      "type Thunk = () => Cell\nfinal class S(val head: Boolean, val tail: Thunk)\nfinal case class Cell(s: S)\nfinal case class UsesCell(c: Cell)\ntype Next = () => Node\nfinal case class Node(b: Boolean, next: Next)\ntype Later = () => Pair\nfinal case class Pair(p: (Boolean, Later))"
    )
    (found(("Cell", Class)) === "ω")
      .and(found(("S", Class)) === "ω")
      .and(found(("UsesCell", Class)) === "ω")
      .and(found(("Pair", Class)) === "ω")
      .and(found(("Node", Class)) === "ω")
  }

  // A chain of seven packages, each class holding the next, ends in `C7(b: Boolean)`: 2 all the
  // way up, however long the chain (before: four rounds, so `p1.C1` named `p6.C6`). Two packages
  // whose classes hold each other are one least fixed point: A = 1 + B, B = 1 + A (an Option each),
  // every finite alternation of Somes, countably many: ω.
  def packageOrder = {
    val chain = (1 to 6).toList.map(i =>
      s"C$i.scala" -> s"package p$i\nfinal case class C$i(x: p${i + 1}.C${i + 1})"
    ) :+ ("C7.scala" -> "package p7\nfinal case class C7(b: Boolean)")
    val cycle = List(
      "A.scala" -> "package p\nfinal case class A(b: Option[q.B])",
      "B.scala" -> "package q\nfinal case class B(a: Option[p.A])",
    )
    (rowsOf(chain*)(("p1.C1", Class)) === "2")
      .and(constructor("p1.C1.<init>", chain*) === Count.Finite(2))
      .and(rowsOf(cycle*)(("p.A", Class)) === "ω")
  }

  // `U(w: W)` with `W` imported from a supplied package: the estimate follows the import to `a.W(b:
  // Boolean)`, 2, as `V(w: a.W)` reads it; with `W` imported from a namespace no source supplies,
  // the shape model would count `W` as an argument (|U|^|W|), not the values `U` holds, so `?`, an
  // unsupplied declaration (v1.md §2), naming the package `zz` the classpath lacks. `U(l: L)` with
  // `L`'s cases `R`, `G` in its companion: 2; with a plain class `O` beside `R`, which no template
  // extends (final in the closed world, no state): R or an O, 2 as well.
  def groundSlot = {
    val imported = List(
      "a/W.scala" -> "package a\nfinal case class W(b: Boolean)",
      "b/U.scala" -> "package b\nimport a.W\nfinal case class U(w: W)\nfinal case class V(w: a.W)",
      "c/U.scala" -> "package c\nimport zz.W\nfinal case class U(w: W)",
      cardinality.Compiled.withheldFile("package zz\nclass W"),
    )
    val family = "F.scala" ->
      "package f\nsealed trait L\nobject L { case object R extends L; case object G extends L }\nfinal case class U(l: L)"
    val open = "G.scala" ->
      "package g\nsealed trait L\nobject L { case object R extends L; class O extends L }\nfinal case class U(l: L)"
    (constructor("b.U.<init>", imported*) === Count.Finite(2))
      .and(constructor("b.V.<init>", imported*) === Count.Finite(2))
      .and(
        constructor("c.U.<init>", imported*) === Count.Unresolved(List(s"${Missing}zz"))
      )
      .and(constructor("f.U.<init>", family) === Count.Finite(2))
      .and(
        constructor("g.U.<init>", open) === Count.Finite(2)
      )
  }

  // `focus: Fam[A]` is over `A`, the shape model's to count; the family is read: `Leaf[A](a: A)`
  // and the plain `Open[A]`, final in the closed world and stateless, A + 1. Beside it `steps:
  // List[Boolean]`, whose slot is filled from countably many definable functions of the
  // parameters: ω; 2 · ω = 2ω.
  def declarationSlot =
    constructor(
      "f.P.<init>",
      "F.scala" -> "package f\nsealed trait Fam[A]\nobject Fam { final case class Leaf[A](a: A) extends Fam[A]; class Open[A] extends Fam[A] }\nfinal class P[A](steps: List[Boolean], focus: Fam[A])",
    ).render === "2ω"

  // An imported `Int` is the withheld `zz.Int`: `?`, an unsupplied declaration (v1.md §2), named by
  // the package the classpath lacks (the estimate's refusal of the same name is not repeated); a
  // match type stuck on a concrete scrutinee (`Fst[Int]`, no case matches) is `?`, the stuck type
  // named once.
  def refusalReasons = {
    val g = "G.scala" ->
      "package g\ntype Fst[T] = T match { case (a, b) => a }\nfinal case class G(x: Fst[Int])"
    (constructor(
      "i.N.<init>",
      "N.scala" -> "package i\nimport zz.Int\nfinal case class N(n: Int)",
      cardinality.Compiled.withheldFile("package zz\nclass Int")
    ) ===
      Count.Unresolved(List(s"${Missing}zz")))
      .and(
        constructor("g.G.<init>", g) === Count.Unresolved(
          List("not read from compiled classes yet: a type: (Int match { case Tuple2[a, b] => a })")
        )
      )
  }

}
