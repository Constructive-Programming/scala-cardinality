package cardinality.analysis.inhabitation

import org.specs2.Specification

class InhabitationSpec extends Specification with cardinality.Tables {
  import Inhabitation.*
  import Shape.*
  import Count.*

  def is = s2"""
    Inhabitation should
      count constructions and preserve provenance                                   $constructions
      use the least productive fixed point before considering cycles                $cycles
      ignore irrelevant producers and collapse Unit extensionally                   $irrelevant
      introduce fresh binders and count multi-parameter and curried applications    $applications
      split finite input sums and construct output sums                             $sums
      retain exact arithmetic and bound its representation, not its magnitude       $arithmetic
      split transparent ground values uniformly                                     $grounds
      eliminate a sum or ground result of a supplied callable by its cases          $results
      expose unsupported operations and resource limits                             $limits

    The rule graph should
      be walked once per goal                                                       $walkedOnce
      be as deep as the state budget lets it                                        $deep

    A shape should
      list its children in the written order, and stay itself over unchanged ones   $children
  """

  private val a = Atom("A")
  private val b = Atom("B")
  private val c = Atom("C")
  private val unit = Product(Nil)
  private val empty = Sum(Nil)
  private val x = Binding("x", a)
  private val y = Binding("y", a)
  private val int = Ground("Int", Card.exact(BigInt(2).pow(32)))
  private val long = Ground("Long", Card.exact(BigInt(2).pow(64)))
  private val string = Ground("String", Card.Omega)

  private def fn(id: String, args: List[Shape], out: Shape) =
    Binding(id, Function(args, out))

  // `base^(2^height)`.
  private def tower(base: Int, height: BigInt): Count =
    Symbolic(NaturalSyntax.pow(base, NaturalSyntax.pow(2, height)))

  def constructions = {
    val f = fn("f", List(a), b)
    (count(List(x, y), a) === Finite(2))
      .and(count(List(x, x), a) === Finite(1))
      .and(count(List(x, y), Product(List(a, a))) === Finite(4))
      .and(count(List(Binding("pair", Product(List(a, a)))), a) === Finite(2))
      .and(count(List(x, f, f), b) === Finite(1))
      .and(count(List(x, f, fn("g", List(a), b)), b) === Finite(2))
      .and(count(List(Binding("pair", Product(List(a, b)))), Product(List(a, b))) === Finite(1))
  }

  def cycles = {
    val step = fn("step", List(a), a)
    val cycle = List(fn("ab", List(a), b), fn("ba", List(b), a))
    (count(List(step), a) === Finite(0))
      .and(count(List(x, step), a) === Countable)
      .and(count(cycle, b) === Finite(0))
      .and(count(x :: cycle, b) === Countable)
      .and(count(x :: cycle, c) === Finite(0))
      .and(count(List(x, fn("blocked", List(a, b), a)), a) === Finite(1))
      .and(count(x :: cycle, Product(List(a, c))) === Finite(0))
      .and(count(List(x, fn("blocked", List(Product(List(a, empty))), a)), a) === Finite(1))
  }

  def irrelevant =
    (count(List(x, fn("loop", List(b), b)), a) === Finite(1))
      .and(count(List(x, fn("loop", List(a), a)), unit) === Finite(1))
      .and(count(Nil, Function(List(a), unit)) === Finite(1))
      .and(count(Nil, empty) === Finite(0))

  def applications = {
    val composed = List(fn("ab", List(a), b), fn("bc", List(b), c))
    (count(Nil, Function(List(a), a)) === Finite(1))
      .and(count(List(Binding("bound", a)), Function(List(a), a)) === Finite(2))
      .and(count(composed, Function(List(a), c)) === Finite(1))
      .and(count(List(x, y, fn("f", List(a, a), b)), b) === Finite(4))
      .and(count(List(x, y, fn("f", List(a), Function(List(a), b))), b) === Finite(4))
      .and(count(List(x, fn("pair", List(a), Product(List(b, b)))), b) === Finite(2))
  }

  def sums = {
    val bool = Sum(List(unit, unit))
    (count(List(x, y, Binding("flag", bool)), a) === Finite(4))
      .and(count(List(x), Sum(List(a, a))) === Finite(2))
      .and(count(List(Binding("impossible", empty)), a) === Finite(1))
      .and(count(List(x, Binding("pair", Product(List(unit, a)))), a) === Finite(2))
  }

  // 1,100 Long inputs: |Int|^(2^70400) = 2^(2^70405) is still a two-level tower. Each closed arrow
  // adds a level: seven fit the tower budget, eight exceed it.
  def arithmetic = {
    val longs = List.tabulate(1100)(i => Binding(s"l$i", long))
    def arrows(levels: Int): Shape =
      (1 to levels).foldLeft(int: Shape)((acc, _) => Function(List(acc), int))
    (count(List(x, y), Product(List.fill(100)(a))) === Finite(BigInt(2).pow(100)))
      .and(
        count(List(x, y), Product(List.fill(65537)(a))) === Symbolic(NaturalSyntax.pow(2, 65537))
      )
      .and(count(longs, int) === tower(2, 70405))
      .and(count(List(Binding("g", arrows(7))), int) must beAnInstanceOf[Symbolic])
      .and(
        refused(
          count(List(Binding("g", arrows(8))), int),
          "arithmetic budget exceeded (symbolic form: power tower"
        )
      )
  }

  // A closed callable is a value: split, never applied as a producer.
  def grounds = {
    val applied = List(fn("g", List(int), int), Binding("n", int))
    (count(List(Binding("x", int)), int) === tower(2, 37))
      .and(count(List(x, Binding("n", int)), a) === Finite(1))
      .and(count(List(Binding("n", int)), a) === Finite(0))
      .and(count(List(Binding("s", string), x, y), a) === Countable)
      .and(count(List(Binding("s", string), x), a) === Finite(1))
      .and(count(Nil, string) === Countable)
      .and(count(applied, int) === tower(2, BigInt(2).pow(37) + 37))
      .and(count(List(fn("never", List(int), empty)), a) === Finite(1))
  }

  // A sum result is cased once per argument (capabilities C10), and a ground result is a closed
  // sum of literals, eliminated the same way: the goal is a function of g's values.
  //   - `opaque()`'s `B` case has no `A`: 0.
  //   - An Int function of g(x): (2^32)^(2^32). A choice of x or y per pair (g(x), g(y)): 2^(2^64).
  //   - Case analysis of g's result cannot prove the context absurd, so the absurdity check of a
  //     goal that never applies g carries no reason.
  //   - p(s) and, under the binder, p(a): None, Some(s), Some(a) per pair of values, 3^(2^64); a
  //     functional argument over a ground domain is not certified.
  def results = {
    val g = fn("g", List(a), int)
    val p = List(Binding("s", a), fn("p", List(a), int))
    (count(List(fn("opaque", Nil, Sum(List(a, b)))), a) === Finite(0))
      .and(count(List(g, x), int) === tower(2, 37))
      .and(count(List(g, x, y), a) === tower(2, 64))
      .and(count(List(g, x), Singleton("s", None)) === Finite(1))
      .and(count(List(fn("g", List(int), a)), a) === Finite(BigInt(2).pow(32)))
      .and(count(p, Function(List(a), Sum(List(unit, a)))) === tower(3, 64))
      .and(
        refused(
          count(List(fn("h", List(Function(List(int), a)), a)), a),
          "Higher-order application is unsupported"
        )
      )
  }

  // A sum-producing callable of a higher-order argument (`opaque`) is not eliminated.
  def limits = {
    val higher = fn("higher", List(Function(List(a), b)), b)
    val opaque = fn("opaque", List(Function(List(a), a)), Sum(List(a, b)))
    (count(List(higher), b) must beAnInstanceOf[Unresolved])
      .and(count(List(opaque), a) must beAnInstanceOf[Unresolved])
      .and(count(Nil, a, maxStates = 0) must beAnInstanceOf[Unresolved])
      .and(count(Nil, Product(List(a, b)), maxStates = 1) must beAnInstanceOf[Unresolved])
      .and(Finite(BigInt(123)).render === "123")
      .and(Countable.render === "ω")
      .and(Unresolved(List("reason")).render === "?")
  }

  // `f_i: A_i => A_(i+1)` from `x: A_0`: one `A_300`, every one of them in turn. No depth bounds the
  // search, so a reader's thread holds the recursion the state budget allows.
  def deep = {
    val steps = (0 until 300).toList.map(i => fn(s"f$i", List(Atom(s"A$i")), Atom(s"A${i + 1}")))
    val found = cardinality.types.Workers.map(List(Binding("x", Atom("A0")) :: steps))(() => ())(
      (_, bindings) => count(bindings, Atom("A300"))
    )
    found === List(Finite(1))
  }

  // `f_i: (A_i, A_i) => A_(i+1)` from `x: A_0`: one `A_40`, f_39(…, …) all the way down, 1. The
  // rule graph has 40 goals but 2^40 paths; each walk reads a goal once.
  def walkedOnce = {
    val atoms = (0 to 40).map(i => Atom(s"A$i"))
    val steps = (0 until 40).map(i => fn(s"f$i", List(atoms(i), atoms(i)), atoms(i + 1)))
    var reads = 0
    val found =
      count(
        Binding("x", atoms(0)) :: steps.toList,
        atoms(40),
        inspect = s => if (s == "solver reasons") reads += 1
      )
    (found === Finite(1)).and(reads must beLessThan(1000))
  }

  // The plate is derived: its order is the fields', which `rebuild` and each fold of it rely on.
  def children = {
    val nodes = List(
      Singleton("s", Some(a)) -> List(a),
      Product(List(a, b)) -> List(a, b),
      Sum(List(a, b)) -> List(a, b),
      Function(List(a, b), c) -> List(a, b, c),
      Repeated(a, b) -> List(a, b),
      Evidence(a, b, equality = true) -> List(a, b),
      Existential(List("W"), a) -> List(a),
      Applied(Head.Rigid("F"), List(a)) -> List(a),
      Poly(List(Binder("m", "M")), a) -> List(a),
      a -> Nil
    )
    forall(nodes) { (node, kids) =>
      val fresh = kids.indices.map(i => Atom(s"N$i")).toList
      (Shape.children(node) === kids)
        .and(Shape.children(Shape.rebuild(node, fresh)(identity)) === fresh)
        .and(Shape.descend(node)(identity) must be(node))
    }
  }

}
