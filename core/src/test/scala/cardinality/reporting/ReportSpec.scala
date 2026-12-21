package cardinality.reporting

import scala.jdk.CollectionConverters.*

import cardinality.Pending
import cardinality.capacity.*
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path}
import java.util.zip.{ZipEntry, ZipOutputStream}
import org.specs2.Specification

// The definitions a source introduces and the report over them: what a reader sees, and what the
// walk has to keep straight to make the numbers mean anything — nested definitions, enum cases
// counted once, aliases that name a size without holding one.
class ReportSpec extends Specification {

  def is = s2"""
    Definitions
      packages qualify the names they hold      $qualifiedNames
      kinds carry their own sizes               $kinds
      nested definitions are their own rows     $nested
      enum cases are counted by their enum      $enumCases
      values inside a body add nothing          $bodyValues
      unresolved names are the reason           ${Pending.knownLoss(unresolved)}
      a definition resolves inside its body     $enclosing
      a forward reference resolves through the body  $forward
      package objects qualify their members     $packageObjects
      enum bodies contribute their cases        $enumBodies
      a companion object keeps its own value    $companions
      signatures carry their parameters         $signatures
      an applied user type substitutes arguments  $appliedType
      a parameterised recursion keeps its fixed point  $parameterisedRecursion
      a match type reduces on a known scrutinee  $matchType
      a match type that does not reduce stays unread  ${Pending.knownLoss(matchTypeStuck)}
      a higher-kinded parameter names its arity  $higherKinded
      the top and the bottom of the lattice   $latticeEnds

    Report
      reads a directory of sources              ${Pending.uncompiled(directory)}
      reads a library's sources jar             ${Pending.uncompiled(jar)}
      reads a library's binary jar beside its sources jar, under TASTy  $binaryJar
      reads a single file                       ${Pending.uncompiled(singleFile)}
      reports a path it cannot read             $missing
      reports a source it cannot parse          ${Pending.uncompiled(unparsable)}
      renders the numbers it found              $renders
      counts an exact symbolic row as finite    $symbolicRow
      prints an estimate with its marker and reason $estimatedRow
      orders rows by cardinality                $orders
      renders an empty report                   $empty

    Counting the branch gained since the report was cut
      a solved recursion reports its fixed point  $recursiveRows
      a lazy hole counts ω, and is no question    $lazyRow
      the ε₀ tier arrives through modelled types  $tierRow
      a function space over an unmodelled type names it  ${Pending.knownLoss(blockedRow)}
      an open trait is its members' tuple        $openAbstraction
      a type constructor is a shape, not a gap    $constructorRow
      a named member resolves                     $memberByName
      an instance-qualified member resolves       $memberByValue
      an abstract member through a path is open   $memberAbstract
      a member the sources do not give reads as written  ${Pending.knownLoss(memberUnknown)}
      a refinement is read as the type it refines $refinementRow
      an open abstraction reads as one in a report  $openRow

    Reading a library's sources as one set
      a type from another file resolves          $crossSource
      an argument from another file substitutes  $crossSourceArgument
      a qualified name resolves                  $crossSourceQualified
      the file's own package wins over another's $crossSourcePackage
      a name two packages define stays unresolved  ${Pending.rejectedFixture(crossSourceAmbiguous)}
      an imported name is left to the import     $crossSourceImported
      a sealed hierarchy sums across files       $crossSourceSealed
      an opaque type is refused outside its scope $crossSourceOpaque
    """

  // `Quorum`, a class the fixtures name and no source declares: compiled against, then withheld.
  private val quorum = cardinality.Compiled.withheld("class Quorum")

  private def definitions(code: String): List[Definition] =
    cardinality.Compiled.definitions(code)

  private def definition(code: String, name: String): Definition =
    definitions(code)
      .find(_.name == name)
      .getOrElse(throw new AssertionError(s"no definition $name"))

  // What a row's reasons render as, for the tests that read them as names.
  private def reasons(code: String, name: String): List[String] =
    definition(code, name).unbound.map(_.render)

  private def temporary(files: (String, String)*): Path = {
    val root = cardinality.Compiled.temporary("report")
    files.foreach {
      case (name, content) =>
        val file = root.resolve(name)
        Files.createDirectories(file.getParent)
        Files.writeString(file, content)
    }
    root
  }

  def qualifiedNames = {
    val found = definitions("package a\npackage b\nobject O { case class C(x: Boolean) }")
    found.map(_.name) === List("a.b.O", "a.b.O.C")
  }

  def kinds = {
    val found = definitions(
      """|sealed trait Light
         |case object Red extends Light
         |case class Dot(on: Boolean) extends Light
         |enum Color { case Red, Green, Blue }
         |object Module
         |type Flag = Boolean
         |opaque type Id = Byte
         |val top: Boolean = true
         |""".stripMargin,
    )
    found.map(d => (d.name, d.kind, d.size)) === List(
      // A sealed parent sums the cases the body defines, so its row carries the sum.
      ("Light", Definition.Kind.Abstract, Some(TinySize(3))),
      ("Red", Definition.Kind.Object, Some(UnitSize)),
      ("Dot", Definition.Kind.Class, Some(BooleanSize)),
      ("Color", Definition.Kind.Enum, Some(TinySize(3))),
      ("Module", Definition.Kind.Object, Some(UnitSize)),
      ("Flag", Definition.Kind.Alias, Some(BooleanSize)),
      // An opaque row is read where its representation is visible.
      ("Id", Definition.Kind.Opaque, Some(ByteSize)),
      ("top", Definition.Kind.Value, Some(UnitSize)),
    )
  }

  def nested = {
    val found = definitions(
      "sealed trait Light {\n  case object Red extends Light\n  case object Green extends Light\n}",
    )
    (found.map(_.name) === List("Light", "Light#Red", "Light#Green"))
      .and(found.map(_.size) === List(None, Some(UnitSize), Some(UnitSize)))
  }

  def enumCases = definitions("enum Color { case Red, Green, Blue }").map(_.name) === List("Color")

  def bodyValues =
    definitions("class Derived(a: Boolean) { val b: Boolean = !a }").map(_.name) === List(
      "Derived"
    )

  def unresolved = {
    (reasons("case class Holder(a: Quorum, b: Boolean)" + quorum, "Holder") === List("Quorum"))
      .and(reasons("case class Generic[A](a: A)", "Generic") === List("A"))
      .and(
        reasons("case class Wrapped(a: Option[Quorum])" + quorum, "Wrapped") === List("Quorum")
      )
      .and(
        // A modelled collection is no longer a reason: since the solver counts unbounded
        // lengths, `List[Boolean]` is ω exactly, and an unresolved element type reports itself.
        reasons("case class Counted(a: List[Boolean])", "Counted") === Nil
      )
      .and(
        reasons("case class Elements(a: List[Quorum])" + quorum, "Elements") === List(
          "Quorum"
        )
      )
      .and(
        // A modelled base type is no longer one either: `String` is the article's `ω`, so a
        // function space over it answers the ε₀ tier with nothing left to name.
        reasons("case class Text(run: String => String)", "Text") === Nil
      )
      .and(
        // A match type stuck only on the definition's own parameter is that parameter's to decide.
        reasons("type Fst[T] = T match { case (a, b) => a }", "Fst") === List("T")
      )
  }

  def enclosing = {
    val found = definition("class Outer(a: Boolean) { case class Inner(o: Outer) }", "Outer#Inner")
    found.size === Some(BooleanSize)
  }

  def companions = {
    val found = definitions(
      """|sealed trait Light
         |case class Spot(on: Boolean) extends Light
         |object Spot
         |case class Uses(s: Spot)
         |""".stripMargin,
    )
    // A companion object shares its name with its class but not its value space: the type claims
    // the name — `Uses` reads `Spot` as the class — while the module is one value of its own.
    (found.map(d => (d.name, d.kind, d.size)) === List(
      ("Light", Definition.Kind.Abstract, Some(BooleanSize)),
      ("Spot", Definition.Kind.Class, Some(BooleanSize)),
      ("Spot", Definition.Kind.Object, Some(UnitSize)),
      ("Uses", Definition.Kind.Class, Some(BooleanSize)),
    ))
      .and(found.flatMap(_.unbound.map(_.render)) === Nil)
  }

  def packageObjects =
    definitions("package object p { case class X(a: Boolean) }").map(_.name) === List("p.X")

  def signatures = {
    val found = definitions("case class Pair[A, B](a: A, b: B)")
    found.map(Definition.signature) === List("Pair[A, B]")
  }

  def enumBodies = {
    val found = definitions("enum E[A] { case One(a: A)\n  def flag: Boolean = true }")
    found.map(d => (d.name, d.params, d.size)) === List(("E", List("A"), Some(EffectiveOmega)))
  }

  def forward = {
    // Since the branch point the solver replaced the walk's read-as-you-go names: a body's
    // definitions are solved together, so a forward reference resolves instead of falling back to
    // ω. Both classes read two values, and no name is left unresolved.
    val code = "case class A(b: B)\ncase class B(b: Boolean)"
    (definition(code, "A").size === Some(BooleanSize))
      .and(reasons(code, "A") === Nil)
      .and(definition(code, "B").size === Some(BooleanSize))
  }

  def directory = {
    val root = temporary(
      "Holder.scala" -> "package p\ncase class Holder(a: String)",
      "Light.scala" -> "package p\nenum Light { case Red, Green }",
    )
    val report = Report.of(List(root))
    (report.sources.map(_.path) === List(
      root.resolve("Holder.scala").toString,
      root.resolve("Light.scala").toString
    ))
      .and(report.definitions.map(_.name) === List("p.Holder", "p.Light"))
      .and(report.errors === Nil)
  }

  def jar = {
    val archive = zipped(
      List(
        "README.md" -> "not a source".getBytes(UTF_8),
        "p/Light.scala" -> "package p\nenum Light { case Red, Green }".getBytes(UTF_8)
      )
    )
    val report = Report.of(List(archive))
    (report.sources.map(_.path) === List("p/Light.scala"))
      .and(report.definitions.map(_.name) === List("p.Light"))
      .and(report.errors === Nil)
  }

  // A jar of the given entries, each a path and its bytes.
  private def zipped(entries: List[(String, Array[Byte])]): Path = {
    val archive =
      Files.createTempFile(cardinality.Compiled.temporary("report"), "cardinality", ".jar")
    val out = new ZipOutputStream(Files.newOutputStream(archive))
    try
      entries.foreach { (name, bytes) =>
        out.putNextEntry(new ZipEntry(name))
        out.write(bytes)
        out.closeEntry()
      }
    finally out.close()
    archive
  }

  def binaryJar = {
    val code = "package p\ncase class Pair(a: Boolean, b: Boolean)"
    val compiled = cardinality.Compiled.classesOf("p/Pair.scala" -> code)
    val classes = compiled.output.head
    val held = Files.walk(classes)
    val compiledEntries =
      try
        held.iterator.asScala
          .filter(Files.isRegularFile(_))
          .map(file => classes.relativize(file).toString -> Files.readAllBytes(file))
          .toList
      finally held.close()
    val source = "p/Pair.scala" -> code.getBytes(UTF_8)
    val binary = zipped(compiledEntries)
    val sources = zipped(List(source))
    val dependencies = Some(cardinality.tasty.CompiledClasses(Nil, compiled.classpath))
    val read = Report.of(List(binary, sources), dependencies)
    val alone = Report.of(List(binary), dependencies)
    // A jar of both is its own sources jar.
    val both = Report.of(List(zipped(source :: compiledEntries)), dependencies)
    (read.errors === Nil)
      .and(read.sources.map(_.path) === List("p/Pair.scala"))
      .and(read.methods.map(m => m.name -> m.count.render) === List("p.Pair.<init>" -> "4"))
      .and(both.methods.map(m => m.name -> m.count.render) === List("p.Pair.<init>" -> "4"))
      .and(
        alone.errors.map(_.message) === List(
          "no sources beside the compiled classes: give the sources jar too"
        )
      )
  }

  def singleFile = {
    val root = temporary("Light.scala" -> "enum Light { case Red, Green }")
    Report.of(List(root.resolve("Light.scala"))).definitions.map(_.name) === List("Light")
  }

  def missing = {
    val path = cardinality.Compiled.temporary("report").resolve("missing.scala")
    val report = Report.of(List(path))
    (report.sources === Nil).and(report.errors.map(_.path) === List(path.toString))
  }

  def unparsable = {
    val root = temporary(
      "Broken.scala" -> "case class Broken(a: Boolean",
      "Fine.scala" -> "case class Fine(a: Boolean)",
    )
    val report = Report.of(List(root))
    (report.definitions.map(_.name) === List("Fine"))
      .and(report.errors.map(_.path) === List(root.resolve("Broken.scala").toString))
      .and(report.errors.map(_.message).mkString must contain("line"))
      .and(report.render must contain("could not read Broken.scala: "))
  }

  def orders = {
    val report = cardinality.Compiled.report(
      "Types.scala" ->
        """|case class Huge(f: String => String)
           |case class Many(xs: List[Boolean])
           |case class Partial[A, B](a: A, b: Boolean)
           |case class Lossy(d: Double)
           |case class Big(n: Int)
           |type Zero = Nothing
           |""".stripMargin,
    )
    val rendered = report.render
    val table = rendered.linesIterator.toList
      .dropWhile(
        _ != "Stored-value estimates (values a definition's state can hold; `?` = no number)"
      )
      .drop(2)
    // What the calculator could not bound leads the table — `Partial`, whose size is the `A` it
    // leaves open, the formula 2·|A| — then the bounded sizes from the largest down: `Huge` (`String => String` is
    // ε₀ now that `String` is a modelled space), the countable `Many`, the lossy `Lossy`, the
    // capacity `Big`, and the empty `Zero` last. A size whose tier is known is not a question.
    (table(0) must contain("Partial"))
      .and(table(1) must contain("Huge"))
      .and(table(2) must contain("Many"))
      .and(table(3) must contain("Lossy"))
      .and(table(4) must contain("Big"))
      .and(table(5) must contain("Zero"))
      .and(table(0) must contain("2·|A|"))
      .and(table(1) must contain("ε₀"))
      .and(table(2) must contain("ω"))
      .and(rendered must contain("1 with no values"))
  }

  def empty = {
    val rendered = Report.of(Nil).render
    rendered === """scala-cardinality — 0 sources, 0 definitions
                  |  stored-value estimates: values a definition's state can hold; a finite capacity prints as the bound ≤2^b, marked (lossy) when it holds floating point
                  |  ?: no single number here — the reason after the row says what would give one""".stripMargin
  }

  def renders = {
    val report = cardinality.Compiled.report(
      "Types.scala" ->
        """|package p
           |sealed trait Shape
           |case class Dot(on: Boolean) extends Shape
           |case class Box[A](a: A) extends Shape
           |object Shape
           |type Flag = Boolean
           |""".stripMargin,
    )
    val rendered = report.render
    val lines = rendered.linesIterator.toList
    val estimate = lines
      .dropWhile(
        _ != "Stored-value estimates (values a definition's state can hold; `?` = no number)"
      )
      .drop(2)
    (lines.head === "Generic method / constructor implementation cardinalities")
      .and(rendered must contain("scala-cardinality — 1 source, 5 definitions"))
      .and(rendered must contain("stored-value estimates: values a definition's state can hold"))
      .and(rendered must contain("1  p.Box.<init>  Box[A](a: A)  Types.scala:4  [constructor]"))
      .and(rendered must contain("?    p.Shape"))
      // `Box[A]` stores its A: the formula |A| in place of `?` (docs/plans/estimates.md, slice 8).
      .and(rendered must contain("|A|  p.Box[A]  class"))
      .and(rendered must contain("  abstract  Types.scala:2"))
      .and(rendered must contain("depends on its instantiation (A)"))
      .and(estimate.last must contain("1    p.Shape   object"))
  }

  // (2^32)^(2^32) is above the literal budget, so the row is a symbolic exact count: it prints in
  // its normal form and the headline tallies it with the finite rows, not the unresolved ones.
  def symbolicRow = {
    val report = cardinality.Compiled.report("Ints.scala" -> "package p\ndef f(x: Int): Int = x")
    val rendered = report.render
    (rendered must contain("2^(2^37)  p.f  f(x: Int): Int  Ints.scala:2  [method]"))
      .and(rendered must contain("1 signature: 1 finite · 0 unresolved"))
  }

  // `p.X` over a record whose member `mk` may supply X is estimated (docs/plans/estimates.md):
  // one opaque value, `p.mk`, ~1. The row prints `~1` with how it was obtained, the triage counts
  // it, and its tier merges with the exact finite rows.
  def estimatedRow = {
    val report = cardinality.analysis.Estimates.estimating(
      cardinality.Compiled.report(
        "Mk.scala" -> "package p\ntrait Mk { type X; def mk: X }\ndef k(m: Mk): m.X = m.mk"
      )
    )
    val rendered = report.render
    (rendered must contain("~1  p.k  k(m: Mk): m.X  Mk.scala:3  [method]"))
      .and(rendered must contain("    estimated: a type member read as one opaque value: m.X"))
      .and(rendered must contain("  1 estimated on: a type member read as one opaque value"))
      // `mk` (abstract, 0) and `k` (~1): both finite.
      .and(rendered must contain("2 signatures: 2 finite · 0 unresolved"))
  }

  def appliedType = {
    val found = definitions(
      """|case class Pair[A](a: A, b: A)
         |enum Opt[+A] { case None; case Some(a: A) }
         |type TwoBools = Pair[Boolean]
         |case class Use(p: Pair[Boolean], o: Opt[Boolean], t: TwoBools)
         |""".stripMargin,
    )
    // A reference to a generic definition supplies its arguments: `Pair[Boolean]` is `Pair`'s
    // equation read with `A` bound to 2, and an alias' body substitutes the same way. The
    // definition's own row keeps its parameters free — `Pair` as a template is `ω · ω`, the ωⁿ
    // tier (each free parameter ω; it read ω), with `A` as the reason — while a use site multiplies what the instantiation is worth.
    // A row whose reasons are its own parameters says so instead of listing names, and the
    // summary counts it apart from what the calculator could not read.
    (found.map(d => (d.name, d.size, d.unbound.map(_.render))) === List(
      ("Pair", Some(EffectivePower), List("A")),
      ("Opt", Some(EffectiveOmega + UnitSize), List("A")),
      ("TwoBools", Some(TinySize(4)), Nil),
      ("Use", Some(TinySize(48)), Nil),
    ))
      .and(
        found.map(d => Definition.gap(d).contains(Definition.Gap.Instantiation)) === List(
          true,
          true,
          false,
          false
        )
      )
  }

  def parameterisedRecursion = {
    val found = definitions(
      "case class Node[A](value: A, next: Option[Node[A]])",
    )
    // `Node[A]` inside `Node`'s own equation is the definition's own parameters: it borrows the
    // fixed point the solver gives the name, so the parameterised recursion keeps its reading and
    // reports the parameter, not the name. With `A` at ω, Node = ω × (1 + Node) is a list of ω
    // values, its degree rising every lap: ε₀ (it read ω before the ωⁿ tier).
    found.map(d => (d.name, d.size, d.unbound.map(_.render))) === List(
      ("Node", Some(EffectiveEpsilon0), List("A"))
    )
  }

  private def rowsOf(files: (String, String)*): List[(String, Option[Size], List[String])] =
    cardinality.Compiled
      .report(files*)
      .definitions
      .map(d => (d.name, d.size, d.unbound.map(_.render)))

  def crossSource = {
    val found = rowsOf(
      "Box.scala" -> "package p\ncase class Box(a: Boolean)",
      "Use.scala" -> "package p\ncase class Use(b: Box)",
    )
    // A report reads the supplied sources as one set: `Box` is in a sibling file, and `Use` is
    // worth what a reference to it is worth.
    found === List(
      ("p.Box", Some(BooleanSize), Nil),
      ("p.Use", Some(BooleanSize), Nil),
    )
  }

  def crossSourceArgument = {
    val found = rowsOf(
      "Pair.scala" -> "package p\ncase class Pair[A](a: A, b: A)",
      "Use.scala" -> "package p\ncase class Use(p: Pair[Boolean])",
    )
    found === List(
      ("p.Pair", Some(EffectivePower), List("A")),
      ("p.Use", Some(TinySize(4)), Nil),
    )
  }

  def crossSourceQualified = {
    val found = rowsOf(
      "Box.scala" -> "package p\ncase class Box(a: Boolean)",
      "Use.scala" -> "package p\ncase class Use(b: p.Box)",
    )
    found === List(
      ("p.Box", Some(BooleanSize), Nil),
      ("p.Use", Some(BooleanSize), Nil),
    )
  }

  def crossSourcePackage = {
    val found = rowsOf(
      "a/Widget.scala" -> "package a\ncase class Widget(x: Boolean)",
      "b/Widget.scala" -> "package b\ncase class Widget(x: Boolean)",
      "a/Use.scala" -> "package a\ncase class Use(w: Widget)",
    )
    // A package member needs no import: inside `a`, `Widget` is `a.Widget`, whatever `b` defines.
    found.filter(_._1 == "a.Use") === List(("a.Use", Some(BooleanSize), Nil))
  }

  def crossSourceAmbiguous = {
    val found = rowsOf(
      "a/Widget.scala" -> "package a\ncase class Widget(x: Boolean)",
      "b/Widget.scala" -> "package b\ncase class Widget(x: Boolean)",
      "c/Use.scala" -> "package c\ncase class Use(w: Widget)",
    )
    // From a third package, `Widget` could only be an import of either: the report says so rather
    // than picking one.
    found.filter(_._1 == "c.Use") === List(("c.Use", Some(EffectiveOmega), List("Widget")))
  }

  def crossSourceImported = {
    val found = rowsOf(
      "a/Widget.scala" -> "package a\ncase class Widget(x: Boolean)",
      "c/Use.scala" -> "package c\nimport a.Widget\ncase class Use(w: Widget)",
    )
    // The import decides what the name means, and it names a supplied declaration: `a.Widget`.
    found.filter(_._1 == "c.Use") === List(("c.Use", Some(BooleanSize), Nil))
  }

  def crossSourceSealed = {
    val found = rowsOf(
      "Nat.scala" -> "package p\nsealed trait Nat\ncase object Zero extends Nat\ncase class Succ(n: Nat) extends Nat",
      "Use.scala" -> "package p\ncase class Use(n: Nat)",
    )
    // Scala keeps a sealed parent's subtypes in its own file ("Cannot extend sealed trait Nat in a
    // different source file"), where the parent sums them; a sibling file reads the sum, recursion
    // included, through the package's system.
    (found.map(_._1) === List("p.Nat", "p.Zero", "p.Succ", "p.Use"))
      .and(
        found === List(
          ("p.Nat", Some(EffectiveOmega), Nil),
          ("p.Zero", Some(UnitSize), Nil),
          ("p.Succ", Some(EffectiveOmega), Nil),
          ("p.Use", Some(EffectiveOmega), Nil),
        )
      )
  }

  def crossSourceOpaque = {
    val found = rowsOf(
      "Id.scala" -> "package p\nopaque type Id = Byte",
      "User.scala" -> "package p\ncase class User(id: Id, active: Boolean)",
    )
    // An opaque row reads its representation (`Id` is 2^8). A reference from another file is
    // outside the scope that defines it, where the opaque type is one value (rule F): `User` is 2.
    (found.filter(_._1 == "p.User") === List(("p.User", Some(TinySize(2)), Nil)))
      .and(found.filter(_._1 == "p.Id") === List(("p.Id", Some(ByteSize), Nil)))
  }

  def matchType = {
    val found = definitions(
      """|type Fst[T] = T match { case (f, s) => f }
         |type Snd[T] = T match { case (f, s) => s }
         |type Pick[T] = T match
         |  case Int => Boolean
         |  case _ => T
         |type Two = Fst[(Boolean, Boolean)]
         |type Second = Snd[(Int, Boolean)]
         |type ANumber = Pick[Int]
         |type Other = Pick[String => String]
         |""".stripMargin,
    )
    // A match type reduces on the argument's syntax: `Fst[(Boolean, Boolean)]` is `Boolean` because
    // the case pattern is that tuple and its body is the first binder. A concrete pattern matches
    // by spelling and falls through to the wildcard case, whose body is the scrutinee, when it does
    // not. The definitions' own rows
    // are stuck only on their parameter `T`: each instantiation decides them, and the reason names
    // the unreduced match type beside `T` (slice 8, docs/plans/estimates.md).
    found.map(d => (d.name, d.size, d.unbound.map(_.render))) === List(
      ("Fst", Some(EffectiveOmega), List("T", "unreduced match type Fst[T]")),
      ("Snd", Some(EffectiveOmega), List("T", "unreduced match type Snd[T]")),
      ("Pick", Some(EffectiveOmega), List("T", "unreduced match type Pick[T]")),
      ("Two", Some(BooleanSize), Nil),
      ("Second", Some(BooleanSize), Nil),
      ("ANumber", Some(BooleanSize), Nil),
      ("Other", Some(EffectiveEpsilon0), Nil),
    )
  }

  def matchTypeStuck = {
    val found = definitions(
      """|type Fst[T] = T match { case (f, s) => f }
         |type Stuck = Fst[String]
         |""".stripMargin,
    )
    // No case matches a `String` scrutinee: the match type stays unreduced, which a report names
    // rather than guessing what it might be worth. The scrutinee is a modelled space, so the
    // unreduced match type is the row's only reason.
    found.find(_.name == "Stuck").map(d => (d.size, d.unbound.map(_.render))) ===
      Some((Some(EffectiveOmega), List("a match type")))
  }

  def openAbstraction = {
    val found = definitions(
      """|trait Open { def b: Boolean }
         |sealed trait Closed
         |case object Only extends Closed
         |case class Uses(o: Open, c: Closed)
         |""".stripMargin,
    )
    // An unsealed trait is a capability someone else implements: a value of it is any tuple of
    // its members (closed world, v1.md §2), so `Open` is its `b`, 2. A sealed parent is the sum
    // of its children, so `Closed` is worth 1 through `Only`: `Uses` is 2 × 1.
    found.map(d => (d.name, d.size, d.unbound.map(_.render))) === List(
      ("Open", None, Nil),
      ("Closed", Some(UnitSize), Nil),
      ("Only", Some(UnitSize), Nil),
      ("Uses", Some(BooleanSize), Nil),
    )
  }

  def constructorRow = {
    val found = definitions("type Forget[F[_]] = [X, A] =>> F[(X, A)]")
    // The alias names a function on types: no value space of its own, so the row is a shape rather
    // than a question, and applying the constructor is where a size would come from.
    found.map(d => (d.name, d.kind, d.size, d.unbound)) === List(
      ("Forget", Definition.Kind.Constructor, None, Nil)
    )
  }

  def memberByName = {
    val found = definitions(
      """|object Outer { type B = Boolean }
         |trait Foo[A] { type B = A }
         |case class C(x: Outer.B)
         |""".stripMargin,
    )
    // A qualified reference is a member the object's body declares: `Outer.B` is `Boolean`. A
    // trait's member `Foo#B` is read through a value of the trait (`memberByValue`): `Foo.B` with no
    // `object Foo` is not Scala, and `NamespaceSpec` keeps it a reason.
    found.map(d => (d.name, d.size, d.unbound.map(_.render))) === List(
      ("Outer", Some(UnitSize), Nil),
      ("Outer.B", Some(BooleanSize), Nil),
      ("Foo", None, Nil),
      ("Foo#B", Some(EffectiveOmega), List("A")),
      ("C", Some(BooleanSize), Nil),
    )
  }

  def memberByValue = {
    val found = definitions(
      """|trait Foo[A] { type B = A }
         |class D(x: Foo[Boolean]) { type Y = x.B }
         |""".stripMargin,
    )
    // An instance-qualified member reads the value's declared type, which is what makes `x.B` a
    // member of `Foo[Boolean]`. `Foo` has no term member: `D` stores one value.
    found.map(d => (d.name, d.size, d.unbound.map(_.render))) === List(
      ("Foo", None, Nil),
      ("Foo#B", Some(EffectiveOmega), List("A")),
      ("D", Some(UnitSize), Nil),
      ("D#Y", Some(BooleanSize), Nil),
    )
  }

  def memberAbstract = {
    val found = definitions(
      """|trait O { type Z }
         |class C(val x: O) { type Y = x.Z }
         |""".stripMargin,
    )
    // A member a body declares abstract is supplied by whoever implements it: reached through the
    // value x, no instantiation of C gives it, so the row is open, named as written (`x.Z`), rather
    // than an unknown name. `O`'s values each pick their own `Z` (`∃Z`), which the open-class
    // reading does not take yet: `C`'s reason, under the front end's not-read-yet prefix (CMB-4;
    // still ω with a reason, no size changes).
    (found.map(d => (d.name, d.size, d.unbound.map(_.render))) === List(
      ("O", None, Nil),
      (
        "C",
        Some(EffectiveOmega),
        List("not read from compiled classes yet: open class with an abstract type member: O.Z")
      ),
      ("C#Y", Some(EffectiveOmega), List("x.Z")),
    ))
      .and(found.find(_.name == "C#Y").flatMap(Definition.gap) === Some(Definition.Gap.Open))
  }

  def memberUnknown = {
    val found = definitions(
      """|class C(val x: NotSupplied) { type Y = x.Z }
         |""".stripMargin + cardinality.Compiled.withheld("class NotSupplied { type Z }"),
    )
    // The sources do not say what `x` is, so the reference is the reason, as it was written.
    found.find(_.name == "C#Y").map(d => (d.size, d.unbound.map(_.render))) ===
      Some((Some(EffectiveOmega), List("x.Z")))
  }

  def refinementRow = {
    val found = definitions(
      """|trait Open
         |case class Value(a: Boolean)
         |case class Use(o: Open { type X = Boolean }, v: Value { type X = Boolean })
         |""".stripMargin,
    )
    // A refinement's base type is what a reference means: `Value { type X = Boolean }` is worth 2,
    // and `Open { type X = Boolean }` is `Open`, the tuple of its members, none: one value. `Use`
    // is 1 × 2.
    found.map(d => (d.name, d.size, d.unbound.map(_.render))) === List(
      ("Open", None, Nil),
      ("Value", Some(BooleanSize), Nil),
      ("Use", Some(BooleanSize), Nil),
    )
  }

  def openRow = {
    val report = cardinality.Compiled.report(
      "Types.scala" -> "package p\ncase class Uses(e: Exception)"
    )
    // An `Exception` is an open class of the JDK: any subclass's values are its own.
    val rendered = report.render
    (rendered must contain("open to implementations (Exception)"))
      .and(rendered must contain("1 unbounded by an open abstraction"))
  }

  def higherKinded = {
    val found = definitions(
      """|class Box[F[_]](f: F[Boolean])
         |class Pairish[F[_, _]](f: F[Int, Int])
         |case class Mixed[A, F[_]](value: A, wrapped: F[A])
         |""".stripMargin,
    )
    // A parameter that takes parameters of its own is a value space only the instantiation decides,
    // and the row names its arity the way eo's triage list does: `F[_]`, `F[_, _]`.
    (found.map(d => (d.name, d.unbound.map(_.render))) === List(
      ("Box", List("F[_]")),
      ("Pairish", List("F[_, _]")),
      ("Mixed", List("A", "F[_]")),
    ))
      .and(found.forall(d => Definition.gap(d).contains(Definition.Gap.Instantiation)))
  }

  def latticeEnds = {
    val found = definitions(
      """|case class MaybeNull(x: Null)
         |case class Anything(x: Any)
         |case class Elements(xs: Array[Any])
         |case class Nullable(xs: Array[Int] | Null)
         |""".stripMargin,
    )
    // `Null` has the one value `null`; `Any` holds every value a finite program builds, ω (v1.md
    // §2; it was ε₀) — and an `Array[Any]` holds each array, `Σₙ ωⁿ`, a degree without bound, ε₀
    // (ω before the ωⁿ tier).
    // eo's `PSVec.Slice` is that shape.
    found.map(d => (d.name, d.size, d.unbound.map(_.render))) === List(
      ("MaybeNull", Some(UnitSize), Nil),
      ("Anything", Some(EffectiveOmega), Nil),
      ("Elements", Some(EffectiveEpsilon0), Nil),
      ("Nullable", Some(EffectiveOmega + UnitSize), Nil),
    )
  }

  def recursiveRows = {
    val found = definitions(
      "sealed trait Nat\ncase object Zero extends Nat\ncase class Succ(n: Nat) extends Nat",
    )
    // The body's equations are solved together, so `Succ` is worth what a reference to it is worth:
    // `Nat` is the sum of its cases and the family is countably infinite. The row carries the same
    // number as the reference, and nothing about it is unresolved.
    (found.map(d => (d.name, d.kind, d.size)) === List(
      // A sealed parent's sum is the value a reference to it reads.
      ("Nat", Definition.Kind.Abstract, Some(EffectiveOmega)),
      ("Zero", Definition.Kind.Object, Some(UnitSize)),
      ("Succ", Definition.Kind.Class, Some(EffectiveOmega)),
    ))
      .and(found.flatMap(_.unbound.map(_.render)) === Nil)
  }

  def lazyRow = {
    val report = cardinality.Compiled.report(
      "Timeline.scala" ->
        "package p\nfinal class Timeline(head: Boolean, tail: => Timeline)",
    )
    val rendered = report.render
    val table = rendered.linesIterator.toList
      .dropWhile(
        _ != "Stored-value estimates (values a definition's state can hold; `?` = no number)"
      )
      .drop(2)
    // A hole the constructor never demands counts its infinite values as well, so `ω` is an
    // answer: the row shows the size, and the summary does not count it as unresolved.
    (definition("final class Timeline(head: Boolean, tail: => Timeline)", "Timeline").size ===
      Some(EffectiveOmega))
      .and(table(0) must contain("ω  p.Timeline"))
      .and(rendered must contain("1 with more than one value"))
  }

  def tierRow = {
    val grid = definition("case class Grid(cells: LazyList[LazyList[Unit]])", "Grid")
    // ω^ω lands on the analysis' ε₀ tier, and every step of that route is a type the calculator
    // models: the row is a size, not a question.
    (grid.size === Some(EffectiveEpsilon0)).and(grid.unbound.map(_.render) === Nil)
  }

  def blockedRow = {
    val reducer = definition("case class Reducer(run: String => String)", "Reducer")
    val blocked = definition("case class Blocked(step: Quorum => Quorum)" + quorum, "Blocked")
    // `String` is a modelled space — countably many — so a function space over it answers ε₀ with
    // nothing left to name. A name the sources do not define still carries its own reason.
    (reducer.size === Some(EffectiveEpsilon0))
      .and(reducer.unbound.map(_.render) === Nil)
      .and(blocked.unbound.map(_.render) === List("Quorum"))
  }

}
