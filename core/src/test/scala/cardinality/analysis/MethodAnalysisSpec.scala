package cardinality.analysis

import cardinality.Pending
import cardinality.analysis.inhabitation.*
import cardinality.capacity.EffectiveOmega
import cardinality.reporting.Report
import org.specs2.Specification

class MethodAnalysisSpec extends Specification with InventoryFixtures {
  import Inhabitation.Count

  def is = s2"""
    Generic implementations
      choose between two supplied values                         $choose
      construct four pairs rather than one or two                 $pairs
      multiply a constructor's parameter spaces                  $constructorSpaces
      build products using independent type parameters            $independent
      reapply an endomorphism only with a starting inhabitant     $iteration
      compose a path from inputs to outputs                      $composition
      do not invent an inhabitant in an unproductive cycle        $unproductive
      keep a shadowed receiver field as its own choice            $shadowedField
      widen a method body's type aliases into their own scope     $bodyAlias
      keep a known identity from becoming an opaque omega         $knownIdentity
      fold a forward alias chain onto the value it names          $aliasChain
      read an open class's overridable members as capabilities    $openMembers
    Source-set environment
      capture enclosing values and callable producers             $captures
      preserve type binder identity under shadowing               $shadowing
      normalize a captured alias rather than inventing a value    $aliases
      resolve forward and cross-file aliases in two passes        $twoPass
      preserve qualification when simple names collide            $qualification
      do not claim a number for an incomplete environment         $incomplete
      stop type-resolution cycles with an unresolved diagnostic   ${Pending.rejectedFixture(
      recursive
    )}
      do not project a second constructor parameter list          ${Pending.knownLoss(
      hiddenField
    )}
      do not construct through a private constructor              $privateConstructor
      read an abstract case class as the record of its members    $abstractCase
      count a module's concrete producers as no implementation    $concreteProducers
      count a declared slot as a supplied value                   $declaredSlot
      let a declared callable be applied repeatedly               $declaredCallable
      count an inherited declared slot                            $inheritedSlot
      ignore a concrete method whose value the scope already has  $concreteMethod
      read an enum the source set defines                         $sourceEnum
      read a sealed family as the sum it enumerates               $sealedSum
      read a sealed family's covariant pin and mirror binders     $sealedFamilyWithBinder
      read an empty sealed enumeration as no values               $sealedEmpty
      leave unread a sealed subtype something extends             $sealedOpenSubtype
      leave unread a sealed family's abstract intermediate        $sealedOpenIntermediate
      refuse a builtin an import could shadow                     $shadowedBuiltin
      bind an imported type from a sibling package               $importedType
      anchor a package-relative import prefix                    $relativeImport
      bind a renamed import, not the name it leaves behind        $renamedImport
      bind the types a wildcard import opens                     $wildcardImport
      bind a companion wildcard across files                     $companionImport
      deny the builtin a type import shadows                     $importedBuiltin
      bind names inside a transparent alias at its use site       $aliasImportPosition
      read the import the compiler binds, wherever it is written  $importOrder
      keep a nested module's binders in scope                     $nestedModule
      let a subpackage sit inside its parent's grant              $packagePrivateSubpackage
      read a package-private abstraction as its record            $packagePrivateType
      read a top-level private type from a sibling file           $filePrivateType
      read a package-private product from a sibling file          $packagePrivateProduct
  """

  private def entry(code: String, name: String): Report.Entry =
    cardinality.Compiled.analyze(inputs("Example.scala" -> code)).find(_.name == name).get

  def choose =
    entry("def choose[A](x: A, y: A): A = x", "choose").count === Count.Finite(2)

  def pairs = {
    val constructor = entry("case class Pair[A](x: A, y: A)", "Pair.<init>")
    val application = entry(
      "case class Pair[A](x: A, y: A)\ndef make[A](x: A, y: A): Pair[A] = Pair(x, y)",
      "make"
    )
    (constructor.count === Count.Finite(4)).and(application.count === Count.Finite(4))
  }

  def constructorSpaces = {
    // A constructor's count is the product of its parameters' value spaces: an `Int` is exactly
    // 2^32 values, a sealed family the sum of its cases. `Nat` is μX. 1 + X, ω: the row reads the
    // recursive position through the estimate (a recursive position takes the estimate's size,
    // `TastyFrontEndSpec.constructors`), whose bound is that ω. A parameter neither reading can
    // take whole keeps the shape model's diagnostic instead of a number resting on an unknown
    // name.
    val holder = entry("case class Holder[A](value: A, count: Int)", "Holder.<init>")
    val succ = entry(
      "sealed trait Nat\ncase object Zero extends Nat\ncase class Succ(n: Nat) extends Nat",
      "Succ.<init>"
    )
    val gate =
      entry(
        "case class Gate(q: Quorum)" + cardinality.Compiled.withheld("class Quorum"),
        "Gate.<init>"
      )
    (holder.count === Count.Finite(BigInt(2).pow(32)))
      .and(holder.count.render === "2^32")
      .and(succ.count === Count.Bounded(EffectiveOmega))
      .and(gate.count must beLike {
        case Count.Unresolved(reasons) =>
          reasons.exists(_.contains("Quorum")) must beTrue
      })
  }

  def independent =
    entry("def pair[A, B](x: A, y: B): (A, B) = (x, y)", "pair").count === Count.Finite(1)

  def iteration =
    entry("def use[A](x: A, step: A => A): A = step(x)", "use").count === Count.Countable

  def composition =
    entry(
      "def compose[A, B, C](f: A => B, g: B => C): A => C = a => g(f(a))",
      "compose"
    ).count === Count.Finite(1)

  def shadowedField =
    entry("class Env[A](val x: A) { def pick(x: A): A = x }", "Env.pick").count === Count.Finite(2)

  def bodyAlias =
    entry(
      "class E[A] { type T = A; def pick(x: T, y: T): T = { type T = Unit; x } }",
      "E.pick"
    ).count === Count.Finite(2)

  def knownIdentity = {
    // `step` is an inhabitant of `A => A`, and a total parametric inhabitant of that type is the
    // identity (the free theorem): applying it yields values the scope already has, so the choices
    // are still just `seed`. Not ω, and no longer unknown.
    val pick = entry(
      "final class E[A](seed: A) { def id(x: A): A = x; val step: A => A = id; " +
        "def pick(): A = seed }",
      "E.pick"
    )
    (pick.count === Count.Finite(1)).and(pick.count !== Count.Countable)
  }

  def aliasChain =
    // `alias` and `later` name the same value as `seed`, so the choices are x, y and seed.
    entry(
      "final class E[A](seed: A) { lazy val alias: A = later; lazy val later: A = seed; " +
        "def pick(x: A, y: A): A = x }",
      "E.pick"
    ).count === Count.Finite(3)

  def hiddenField =
    // The second parameter list is not part of the product, so `extract` has no accessible field:
    // `Hidden` is a final case class (closed world) whose public primary builds it, and `secret`
    // is no member nothing reads, one value (rule B). A `Hidden[A]` gives no A: `extract` has no
    // body, 0, as the reviewed `CanGet.get`. The front end refuses on the parameter that is no
    // public field.
    cardinality.Compiled
      .analyze(
        inputs(
          "Example.scala" ->
            "case class Hidden[A]()(secret: A)\ndef extract[A](h: Hidden[A]): A = ???"
        )
      )
      .find(_.name == "extract")
      .get
      .count === Count.Finite(0)

  def privateConstructor =
    // The private constructor stays internal to the class, so an outside caller has no way to
    // build one: `make` has no construction available and must not claim a number (rule B: no
    // constructor or factory the site may call).
    cardinality.Compiled
      .analyze(
        inputs(
          "Example.scala" ->
            "case class Secret[A] private (value: A)\ndef make[A](x: A): Secret[A] = ???"
        )
      )
      .find(_.name == "make")
      .get
      .count === Count.Unresolved(
      List("a capability record with no constructor or factory the site may call: Secret")
    )

  // The class's own rows count as any abstract class's: its constructor builds nothing from no
  // parameters (1), and its declared `value` has no `A` to delegate to (0). A Holder is no product
  // of constructor fields (it has none) but the record of its abstract member: extract reads
  // h.value, its one A — 1.
  def abstractCase = {
    val found = cardinality.Compiled
      .analyze(
        inputs(
          "Example.scala" ->
            "abstract case class Holder[A]() { val value: A }\ndef extract[A](h: Holder[A]): A = h.value"
        )
      )
      .map(entry => entry.name -> entry.count)
      .toMap
    (found("extract") === Count.Finite(1))
      .and(found("Holder.<init>") === Count.Finite(1))
      .and(found("Holder.value") === Count.Finite(0))
  }

  def declaredSlot =
    // `seed` is not implemented here: the caller supplies it, so it is a value this scope has.
    entry("abstract class Env[A] { def seed: A\ndef pick(): A = seed }", "Env.pick").count === Count
      .Finite(1)

  def declaredCallable =
    // `step` is supplied too, and nothing in its type says it is the identity: it can be applied
    // to its own result, which is a countable family.
    entry(
      "abstract class Env[A] { def step(a: A): A\ndef pick(x: A): A = step(x) }",
      "Env.pick"
    ).count === Count.Countable

  def inheritedSlot =
    entry(
      "trait Base[A] { val seed: A }\nabstract class Env[A] extends Base[A] " +
        "{ def pick(x: A): A = x }",
      "Env.pick"
    ).count === Count.Finite(2)

  def concreteMethod =
    // A total parametric method no instance replaces is a specific inhabitant of its type, and what
    // it can compute is already in the environment: `id` adds nothing that x and y do not supply.
    entry(
      "final class Env[A](x: A, y: A) { def id(a: A): A = a\ndef pick(): A = x }",
      "Env.pick"
    ).count === Count.Finite(2)

  // The open twins of the final fixtures above (capabilities C5): a subclass (each F) overrides a
  // concrete member — in the closed world one no supplied template overrides is final — and may do
  // so with any behavior its type allows — `class G extends E[Int](0) { override def id(x: Int)
  // = x + 1 }` tells seed, id(seed), id(id(seed)) apart — so each is a capability, as an abstract
  // member is: pick is ω through id or step, the alias chain adds alias and later (x, y, seed,
  // alias, later — 5), the captured alias adds alias (x, captured, alias — 3).
  def openMembers = {
    val identity = entry(
      "class E[A](seed: A) { def id(x: A): A = x; val step: A => A = id; def pick(): A = seed }\n" +
        "class F[A](s: A) extends E[A](s) { override def id(x: A): A = s; override val step: A => A = id }",
      "E.pick"
    )
    val chain = entry(
      "class E[A](seed: A) { lazy val alias: A = later; lazy val later: A = seed; " +
        "def pick(x: A, y: A): A = x }\nclass F[A](s: A) extends E[A](s) " +
        "{ override lazy val alias: A = s; override lazy val later: A = s }",
      "E.pick"
    )
    val captured = entry(
      "class Env[A](captured: A) { val alias: A = captured; def choose(x: A): A = x }\n" +
        "class F[A](c: A) extends Env[A](c) { override val alias: A = c }",
      "Env.choose"
    )
    val method =
      entry(
        "class Env[A](x: A, y: A) { def id(a: A): A = a\ndef pick(): A = x }\n" +
          "class F[A](a: A) extends Env[A](a, a) { override def id(b: A): A = a }",
        "Env.pick"
      )
    (identity.count === Count.Countable)
      .and(chain.count === Count.Finite(5))
      .and(captured.count === Count.Finite(3))
      .and(method.count === Count.Countable)
  }

  def sourceEnum =
    entry("enum Unit { case One, Two, Three }\ndef pick(): Unit = Unit.One", "pick").count === Count
      .Finite(3)

  def shadowedBuiltin =
    // `import Types.Option` puts a different type behind the name: the binding resolves, and
    // the model never reads the builtin it shadows. Here the alias is `(A, A)`, so `pick`
    // counts its two projections — the answer the import, not the builtin, implies.
    cardinality.Compiled
      .analyze(
        inputs(
          "types.scala" -> "object Types { type Option[A] = (A, A) }",
          "use.scala" -> "import Types.Option\ndef pick[A](x: Option[A]): A = x._1"
        )
      )
      .find(_.name == "pick")
      .get
      .count === Count.Finite(2)

  def nestedModule =
    entry(
      "class Env[A](seed: A) { object Inner { val get: A = seed }\ndef pick(): A = Inner.get }",
      "Env.pick"
    ).count === Count.Finite(1)

  def concreteProducers = {
    val boolean = cardinality.Compiled
      .analyze(
        inputs(
          "Example.scala" ->
            "object Defaults { val flag: Boolean = true }\ndef pick(b: Boolean): Boolean = b"
        )
      )
      .find(_.name == "pick")
      .get
    val generic = cardinality.Compiled
      .analyze(
        inputs(
          "Example.scala" ->
            "object Defaults { val flag: Boolean = true }\ndef pick[A](x: A, y: A): A = x"
        )
      )
      .find(_.name == "pick")
      .get
    // `Defaults.flag` is one fixed Boolean, already among the four functions of `b`.
    (boolean.count === Count.Finite(4)).and(generic.count === Count.Finite(2))
  }

  def unproductive =
    entry("def impossible[A](step: A => A): A = ???", "impossible").count === Count.Finite(0)

  def captures = {
    val choose = entry("class Env[A](captured: A) { def choose(x: A, y: A): A = x }", "Env.choose")
    val step = entry("class Env[A](step: A => A) { def use(x: A): A = step(x) }", "Env.use")
    (choose.count === Count.Finite(3))
      .and(choose.captures === List("captured"))
      .and(step.count === Count.Countable)
  }

  def shadowing =
    entry(
      "class Env[A](captured: A) { def choose[A](x: A, y: A): A = x }",
      "Env.choose"
    ).count === Count.Finite(2)

  def aliases =
    entry(
      "final class Env[A](captured: A) { val alias: A = captured; def choose(x: A): A = x }",
      "Env.choose"
    ).count === Count.Finite(2)

  def twoPass = {
    val source = inputs(
      "a.scala" -> "package p\ndef select[A](x: Twice[A]): A = x._1",
      "z.scala" -> "package p\ntype Twice[A] = (A, A)"
    )
    val forward = cardinality.Compiled.analyze(source).find(_.name == "p.select").get
    (forward.count === Count.Finite(2))
      .and(cardinality.Compiled.analyze(source.reverse) === cardinality.Compiled.analyze(source))
  }

  def qualification = {
    val source = inputs(
      "a.scala" -> "package a\ntype Choice[A] = A",
      "b.scala" -> "package b\ntype Choice[A] = (A, A)",
      "m.scala" -> "package c\ndef select[A](x: b.Choice[A]): A = x._1"
    )
    cardinality.Compiled.analyze(source).find(_.name == "c.select").get.count === Count.Finite(2)
  }

  def packagePrivateProduct = {
    // `private[example]` on a top-level class is the package's own: a sibling file of that
    // package builds and projects through it, so the count is the projection, not a blocker.
    val source = inputs(
      "Wrapper.scala" -> "package example\nprivate[example] case class Wrapper[A](value: A)",
      "Use.scala" -> "package example\ndef unwrap[A](w: Wrapper[A]): A = w.value"
    )
    cardinality.Compiled.analyze(source).find(_.name == "example.unwrap").get.count === Count
      .Finite(1)
  }

  def packagePrivateSubpackage = {
    // Chained clauses: `package example.sub` alone would not open `example`, and Scala would not
    // find `Wrapper` there at all.
    val source = inputs(
      "Wrapper.scala" -> "package example\nprivate[example] case class Wrapper[A](value: A)",
      "Sub.scala" -> "package example\npackage sub\ndef unwrap[A](w: Wrapper[A]): A = w.value"
    )
    cardinality.Compiled.analyze(source).find(_.name == "example.sub.unwrap").get.count === Count
      .Finite(
        1
      )
  }

  def packagePrivateType = {
    // Resolved across files through the package grant, and every subclass of it is written in
    // `example`, where `loop` is: the open abstract class is the record of its member (capabilities
    // C3) — `f.get` is the one A.
    val source = inputs(
      "Focus.scala" -> "package example\nprivate[example] abstract class Focus[A] { def get: A }",
      "Use.scala" -> "package example\ndef loop[A](f: Focus[A]): A = loop(f)"
    )
    cardinality.Compiled.analyze(source).find(_.name == "example.loop").get.count === Count.Finite(
      1
    )
  }

  def filePrivateType = {
    // A top-level `private` class is private to its enclosing package, so the sibling file of that
    // package reaches it (scalac compiles the fixture): peek reads h.value, its one A — 1.
    val source = inputs(
      "Hidden.scala" -> "package example\nprivate case class Hidden[A](value: A)",
      "Use.scala" -> "package example\ndef peek[A](h: Hidden[A]): A = h.value"
    )
    cardinality.Compiled.analyze(source).find(_.name == "example.peek").get.count === Count
      .Finite(1)
  }

  def sealedSum = {
    // `sealed` is the compiler's promise that the file enumerates every direct subtype: the
    // family reads as the sum of its leaves, and a Boolean-valued observation over two unit
    // cases is the four functions two-values-to-two-values admits.
    val code =
      """sealed trait Bool
         |case object True extends Bool
         |case object False extends Bool
         |def bit(b: Bool): Boolean = ???""".stripMargin
    entry(code, "bit").count === Count.Finite(4)
  }

  def sealedFamilyWithBinder = {
    // The mirror pattern eo's carriers use: the child's binder pins the parent's slot by the
    // same name, and `Nothing` pins a covariant slot bottom-up — `Missing` belongs to every
    // `Opt[A]`. The family resolves; an `A` has no producer, which is the reviewed `CanGet.get`
    // zero: splitting on the case leaves the `Missing` branch with no A. The sealed family and
    // its enum twin answer alike.
    val code =
      """sealed trait Opt[+A]
         |case class Have[A](value: A) extends Opt[A]
         |case object Missing extends Opt[Nothing]
         |def use[A](o: Opt[A]): A = ???""".stripMargin
    val sealedResult = entry(code, "use").count
    val enumTwin =
      entry(
        "enum Opt[+A] { case Have(value: A); case Missing }\ndef use[A](o: Opt[A]): A = ???",
        "use"
      ).count
    (sealedResult === Count.Finite(0)).and(sealedResult === enumTwin)
  }

  def sealedEmpty = {
    // A sealed family that enumerates no subtype has none anywhere: the empty sum is 0 values,
    // and an observation from 0 values has exactly one implementation.
    val code =
      "sealed trait Never\ndef f(n: Never): Boolean = ???"
    entry(code, "f").count === Count.Finite(1)
  }

  def sealedOpenSubtype = {
    // A plain class leaf a supplied class extends (Grown) holds Grown's values beside its own: the
    // enumeration is no longer the space, and that reading is not taken yet (`?`, not read yet).
    // With none, the closed world makes it final, and its hidden parameter `x` is read by nothing
    // at `side`: Variant is one value (owner ruling 2026-12-21), Shape = Variant + Flat = 2, and
    // side 2^2 = 4.
    val code =
      """sealed trait Shape
         |class Variant(x: Int) extends Shape
         |case object Flat extends Shape
         |def side(s: Shape): Boolean = ???""".stripMargin
    (entry(code + "\nclass Grown extends Variant(1)", "side").count must beLike {
      case Count.Unresolved(reasons) =>
        reasons.exists(_.contains("a sealed subtype something extends")) must beTrue
    }).and(entry(code, "side").count === Count.Finite(4))
  }

  def sealedOpenIntermediate = {
    // An abstract subtype that is no sealed level holds the values of the supplied classes below
    // it (the closed world); that reading is not taken yet, so the count stays `?` (not read yet).
    val code =
      """sealed trait Tree
         |abstract class Branch extends Tree
         |case object Leaf extends Tree
         |def size(t: Tree): Boolean = ???""".stripMargin
    entry(code, "size").count must beLike {
      case Count.Unresolved(reasons) =>
        reasons.exists(_.contains("a sealed family with an abstract subtype")) must beTrue
    }
  }

  def importedType = {
    // The import carries the name across packages: `Vec` reads as the sibling package's own
    // product, and the count is the two projections the declaration supplies.
    val source = inputs(
      "Vec.scala" -> "package example.data\ncase class Vec[A](head: A, tail: A)",
      "Use.scala" -> "package example\nimport example.data.Vec\ndef half[A](v: Vec[A]): A = v.head"
    )
    cardinality.Compiled.analyze(source).find(_.name == "example.half").get.count === Count.Finite(
      2
    )
  }

  def relativeImport = {
    // `package example\npackage data` is how eo nests its clauses, and `import data.Vec` is
    // how it reaches them: the prefix is anchored at the enclosing scopes, nearest first, the
    // way the compiler reads it.
    val source = inputs(
      "Vec.scala" -> "package example\npackage data\ncase class Vec[A](head: A, tail: A)",
      "Use.scala" -> "package example\nimport data.Vec\ndef half[A](v: Vec[A]): A = v.head"
    )
    cardinality.Compiled.analyze(source).find(_.name == "example.half").get.count === Count.Finite(
      2
    )
  }

  def renamedImport = {
    // `as` binds the new name only: through `V` the product reads, while the original name is
    // left behind in the using file's scope: `Vec` there is the withheld `example.Vec`, `?` for the
    // unsupplied declaration (v1.md §2), which the front end words as the name it does not hold.
    val source = inputs(
      "Vec.scala" -> "package example.data\ncase class Vec[A](head: A, tail: A)",
      "Use.scala" -> (
        "package example\nimport example.data.{Vec as V}\ndef half[A](v: V[A]): A = v.head\n" +
          "def other[A](v: Vec[A]): A = v.head" +
          cardinality.Compiled.withheld("package example\nclass Vec[A] { def head: A = ??? }")
      )
    )
    val entries = cardinality.Compiled.analyze(source)
    (entries.find(_.name == "example.half").get.count === Count.Finite(2)).and {
      entries.find(_.name == "example.other").get.count must beLike {
        case Count.Unresolved(reasons) =>
          reasons.exists(_.contains("a member the classpath does not hold: Vec")) must beTrue
      }
    }
  }

  def wildcardImport = {
    val source = inputs(
      "Vec.scala" -> "package example.data\ncase class Vec[A](head: A, tail: A)",
      "Use.scala" -> "package example\nimport example.data.*\ndef half[A](v: Vec[A]): A = v.head"
    )
    cardinality.Compiled.analyze(source).find(_.name == "example.half").get.count === Count.Finite(
      2
    )
  }

  def companionImport = {
    // `import optics.Optic.*` — the shape eo's sources lean on — opens the companion's own
    // members: the nested case class reads through the wildcard's full path.
    val source = inputs(
      "Optic.scala" ->
        "package example\nobject Optic { case class Lens[A](focus: A) }",
      "Use.scala" ->
        "package other\nimport example.Optic.*\ndef id[A](l: Lens[A]): A = l.focus"
    )
    cardinality.Compiled.analyze(source).find(_.name == "other.id").get.count === Count.Finite(1)
  }

  def importedBuiltin = {
    // Unreadable but bound: the import names the builtin's slot and its target lives outside
    // the sources (an unsupplied declaration, `?`, worded by the package the classpath does not
    // hold), so the model's own `Option` must not answer for it. Without the clause the
    // same result type reads as the builtin sum, inhabited by `None` alone.
    val plain = entry("def none[A]: Option[A] = ???", "none").count
    val imported = cardinality.Compiled
      .analyze(
        inputs(
          "Use.scala" -> ("package example\nimport io.circe.Option\ndef none[A]: Option[A] = ???" +
            cardinality.Compiled.withheld("package io.circe\nclass Option[A]"))
        )
      )
      .find(_.name == "example.none")
      .get
      .count
    (plain === Count.Finite(1)).and {
      imported must beLike {
        case Count.Unresolved(reasons) =>
          reasons.exists(
            _.contains("a member the classpath does not hold: io")
          ) must beTrue
      }
    }
  }

  def aliasImportPosition = {
    // A transparent alias body, reconstructed under substitution, carries no position of its
    // own. Inside the caller's file the caller's reference position decides the import scope:
    // `Vec` in the body reaches the imported product, and `take` counts its two projections.
    val source = inputs(
      "Vec.scala" -> "package example.data\ncase class Vec[A](head: A, tail: A)",
      "Use.scala" -> (
        "package example\nimport example.data.Vec\nobject Schemes:\n" +
          "  type Pair2[A] = Vec[A]\n  def take[A](p: Pair2[A]): A = p.head"
      )
    )
    cardinality.Compiled.analyze(source).find(_.name == "example.Schemes.take").get.count ===
      Count.Finite(2)
  }

  def importOrder = {
    // The fixture compiles, so scalac bound both references to example.data.Vec, and its binding
    // wins (decision D3): each reads the product's head or tail — 2.
    val source = inputs(
      "Vec.scala" -> "package example.data\ncase class Vec[A](head: A, tail: A)",
      "Use.scala" -> (
        "package example\ndef early[A](v: Vec[A]): A = v.head\nimport example.data.Vec\n" +
          "def late[A](v: Vec[A]): A = v.head"
      )
    )
    val entries = cardinality.Compiled.analyze(source)
    (entries.find(_.name == "example.late").get.count === Count.Finite(2))
      .and(entries.find(_.name == "example.early").get.count === Count.Finite(2))
  }

  def incomplete = {
    val representation = entry(
      "object Hidden { opaque type Id[A] = A }\ndef choose[A](x: Hidden.Id[A]): A = ???",
      "choose"
    )
    val context = entry("def choose[A: Ordering](x: A, y: A): A = x", "choose")
    val capability = entry(
      "def choose[A](x: A)(using ev: Unknown[A]): A = x" +
        cardinality.Compiled.withheld("class Unknown[A]"),
      "choose"
    )
    // Outside `Hidden`, `Id[A]` is one value (rule F): no `A` to return. `Ordering` is a class of
    // a dependency the front end does not read yet; `Unknown` is not supplied (v1.md §2).
    (representation.count === Count.Finite(0))
      .and(
        context.count === Count.Unresolved(
          List("not read from compiled classes yet: a class of a dependency: scala.math.Ordering")
        )
      )
      .and(
        capability.count === Count.Unresolved(
          List("not read from compiled classes yet: a member the classpath does not hold: Unknown")
        )
      )
  }

  def recursive =
    entry(
      "type Loop[A] = Loop[A]\ndef choose[A](x: Loop[A]): A = ???",
      "choose"
    ).count must beLike {
      case Count.Unresolved(reasons) =>
        reasons.exists(_.contains("recursive type")) must beTrue
    }

}
