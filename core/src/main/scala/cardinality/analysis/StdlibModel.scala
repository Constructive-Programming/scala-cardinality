package cardinality.analysis

import cardinality.analysis.inhabitation.{Card, ClosedSpaces, Inhabitation}
import cardinality.analysis.resolution.TopTypes
import cardinality.capacity.BaseTypes

import Inhabitation.Shape

/** The standard-library declarations the model reads without their sources: a small table keyed by
  * fully qualified name, versioned with the library API it describes.
  *
  * Each entry reads its declaration one way. A product, sum or function is the shape its values
  * have: a `final case class` with a public total constructor and public fields holds exactly the
  * product of its fields (`Left[A, B]` its `A`, `Some[A]` its `A`), `NamedTuple[N, V]` is an opaque
  * alias with total conversions to and from `V`. A sequence — `List`, `Vector`, `IndexedSeq`,
  * `ArraySeq`, `Seq`, an `Array` — is `μX. 1 + E × X`: pure, total programs observe only its length
  * and its elements by position (identity and mutation are outside the contract), so the shared
  * `Repeated` shape loses nothing. `Seq` also admits an infinite `LazyList`, which changes no
  * count: a total program reads a finite prefix of it (continuity), and a goal of one needs an
  * element, with which the finite sequences already give ω. An array is built only with its
  * element's `ClassTag`, so one over a type parameter is refused. Reading is no effect (the
  * no-side-effects assumption), so a single-pass `Iterator` or `IterableOnce` is the sequence it
  * yields, and an `InputStream` or `ByteBuffer` the bytes it yields. Key equality is lawful (the
  * lawful-equality assumption), so a `Map` or `Set` is its abstract value: the finite partial
  * function or finite subset it holds, read over closed arguments as the total function it
  * tabulates (`K => Option[V]`, `E => Boolean`, the same value space, counted in the four tiers:
  * over an infinite key a finite value space gives ω, `Set[String]` `2^ω` and `Map[String, Int]`
  * `(2^32 + 1)^ω`, and an infinite one ε₀, `Map[String, String]` `(1 + ω)^ω`). Over an open
  * argument its keys are tested for an equality no parametric program has, so it is refused. An
  * excluded entry is outside the counting model for good: `scala.quoted` is compile-time
  * reflection, and a `ClassTag`, `TypeTest` or `Mirror` reveals the type it is evidence for. A
  * throwable is data (register D26): its pure members read strings and throwables, and its
  * constructors build infinitely many values they tell apart, so it is an ω transparent value, as
  * `String` is; so is an arbitrary-precision number (`BigInt`, `BigDecimal`): countably many finite
  * values, each a literal of a total equality; and so is a class whose value is the text it is
  * written as (`Symbol`, `java.nio.file.Path`). An unmodelled entry is a class or interface whose
  * members the model does not hold (`Product`, `java.lang.CharSequence`). The stored-value algebra
  * reads the same table (`Algebra.read`). It answers for a declaration's fully qualified name
  * (Scala 3.10.1).
  */
private[cardinality] object StdlibModel {

  /** A declaration's fully qualified name, as the table spells it: text outside the model. */
  opaque type Fqn <: String = String

  /** How the model reads an entry. */
  enum Reading {

    /** The shape the arguments give its values. */
    case Structural(shape: List[Shape] => Shape)

    /** A finite sequence of its argument; an array needs its element's class to be built. */
    case Sequence(tagged: Boolean)

    /** A finite map or set under lawful key equality: over closed arguments, the total function it
      * tabulates. One that is `filled` has an entry.
      */
    case Tabulated(shape: List[Shape] => Shape, filled: Boolean = false)

    /** Outside the counting model, for the reason given. */
    case Excluded(reason: Exclusion)

    /** An open class or interface whose members the model does not hold. */
    case Unmodelled

    /** A throwable (register D26) or an arbitrary-precision number: an ω transparent value. */
    case Transparent
  }

  /** Why an entry is outside the counting model: a closed set of reasons. */
  enum Exclusion(val why: String) {
    case Reflection extends Exclusion("compile-time reflection")

    case Revealing
        extends Exclusion("type-revealing evidence: it tells instantiations apart at run time")

    case Collected extends Exclusion("garbage-collector state")
  }

  import Reading.*
  import Exclusion.{Collected, Reflection, Revealing}

  /** One declaration: its fully qualified name, its type parameters, its reading, and the shape its
    * values have spelled over those parameters (the body of the type lambda an unapplied spelling
    * denotes; empty for an entry the model does not read).
    */
  final case class Entry(fqn: Fqn, parameters: List[String], reading: Reading, body: String) {

    /** The type constructor an unapplied spelling denotes. */
    def lambda: String = parameters.mkString("[", ", ", s"] =>> $body")
  }

  private def numbered(count: Int): List[String] = (1 to count).map(i => s"T$i").toList

  private def tuple(n: Int): Entry = {
    val parameters = numbered(n)
    Entry(s"scala.Tuple$n", parameters, Structural(Shape.Product(_)), parameters.mkString(" × "))
  }

  private def function(n: Int): Entry = {
    val parameters = numbered(n) :+ "R"
    val domain = parameters.init.mkString("(", ", ", ")")
    Entry(
      s"scala.Function$n",
      parameters,
      Structural(types => Shape.Function(types.init, types.last)),
      s"$domain => R"
    )
  }

  // An optional value: none, or one of its argument.
  private def optional(fqn: Fqn): Entry =
    Entry(fqn, List("A"), Structural(types => Shape.Sum(Shape.Product(Nil) :: types)), "1 + A")

  // A case class whose values are one of its arguments: `Left[A, B]` holds an `A`.
  private def wrapper(fqn: Fqn, parameters: List[String], field: Int): Entry =
    Entry(
      fqn,
      parameters,
      Structural(types => Shape.Product(List(types(field)))),
      parameters(field)
    )

  private def sequence(fqn: Fqn): Entry =
    Entry(fqn, List("E"), Sequence(fqn == "scala.Array"), "Σₙ Eⁿ")

  private def excluded(reason: Exclusion)(fqn: Fqn, arity: Int): Entry =
    Entry(fqn, numbered(arity), Excluded(reason), "")

  private def unmodelled(fqn: Fqn): Entry = Entry(fqn, Nil, Unmodelled, "")

  // The declarations outside the model's own whose values are a sequence, a finite map or set, or
  // a scalar the model already reads (JDK 25 and scala-library 3.10.1).
  private object Equivalent {

    val sequences: List[Fqn] = List(
      "scala.collection.Seq",
      "scala.collection.IndexedSeq",
      "scala.collection.Iterable",
      "scala.collection.immutable.Iterable",
      "scala.collection.mutable.Seq",
      "scala.collection.mutable.IndexedSeq",
      "scala.collection.mutable.Iterable",
      "scala.collection.mutable.Buffer",
      "scala.collection.mutable.ArrayBuffer",
      "scala.collection.mutable.ListBuffer",
      "scala.collection.mutable.Queue",
      "scala.collection.mutable.Stack",
      "scala.collection.mutable.ArrayDeque",
      "scala.collection.LinearSeq",
      "scala.collection.immutable.LinearSeq",
      "scala.collection.immutable.LazyList",
      "scala.collection.immutable.Stream",
      "scala.collection.immutable.Queue",
      "java.lang.Iterable",
      "java.util.Collection",
      "java.util.List",
      "java.util.ArrayList",
      "java.util.LinkedList",
      "java.util.Vector",
      "java.util.Queue",
      "java.util.Deque",
      "java.util.ArrayDeque",
      "java.util.stream.Stream"
    )

    val maps: List[Fqn] = List(
      "scala.collection.immutable.Map",
      "scala.collection.Map",
      "scala.collection.mutable.Map",
      "scala.collection.concurrent.Map",
      "scala.collection.concurrent.TrieMap",
      "scala.collection.SortedMap",
      "scala.collection.immutable.HashMap",
      "scala.collection.immutable.ListMap",
      "scala.collection.immutable.SeqMap",
      "scala.collection.immutable.VectorMap",
      "scala.collection.immutable.SortedMap",
      "scala.collection.immutable.TreeMap",
      "scala.collection.mutable.HashMap",
      "scala.collection.mutable.LinkedHashMap",
      "scala.collection.mutable.SortedMap",
      "scala.collection.mutable.TreeMap",
      "java.util.Map",
      "java.util.SortedMap",
      "java.util.HashMap",
      "java.util.LinkedHashMap",
      "java.util.TreeMap",
      "java.util.concurrent.ConcurrentMap",
      "java.util.concurrent.ConcurrentHashMap"
    )

    val sets: List[Fqn] = List(
      "scala.collection.immutable.Set",
      "scala.collection.Set",
      "scala.collection.mutable.Set",
      "scala.collection.SortedSet",
      "scala.collection.immutable.HashSet",
      "scala.collection.immutable.ListSet",
      "scala.collection.immutable.SortedSet",
      "scala.collection.immutable.TreeSet",
      "scala.collection.mutable.HashSet",
      "scala.collection.mutable.LinkedHashSet",
      "scala.collection.mutable.SortedSet",
      "scala.collection.mutable.TreeSet",
      "java.util.Set",
      "java.util.SortedSet",
      "java.util.HashSet",
      "java.util.LinkedHashSet",
      "java.util.TreeSet"
    )

    // The scalar each boxes (`null` is outside the model).
    val boxed: List[(Fqn, Shape, String)] = List(
      "java.lang.Boolean" -> "Boolean",
      "java.lang.Byte" -> "Byte",
      "java.lang.Short" -> "Short",
      "java.lang.Character" -> "Char",
      "java.lang.Integer" -> "Int",
      "java.lang.Long" -> "Long",
      "java.lang.Float" -> "Float",
      "java.lang.Double" -> "Double"
    ).map((fqn, scalar) => (fqn, BuiltinTypes.scalarShape(scalar), scalar))

  }

  // A finite partial function from its key, read as the function it tabulates.
  private def map(fqn: Fqn): Entry =
    Entry(
      fqn,
      List("K", "V"),
      Tabulated(types => Shape.Function(List(types.head), Shape.Sum(List(unit, types(1))))),
      "K => 1 + V"
    )

  // A finite subset of its element, read as its indicator function.
  private def set(fqn: Fqn): Entry =
    Entry(
      fqn,
      List("E"),
      Tabulated(types => Shape.Function(types, Shape.Sum(List(unit, unit)))),
      "E => 2"
    )

  // A sequence of at least one element.
  private def sequenced(fqn: Fqn): Entry =
    Entry(fqn, List("E"), Structural(types => Shape.filled(types.head)), "E × Σₙ Eⁿ")

  // A finite map, or with one parameter a set, that has an entry.
  private def filled(fqn: Fqn, parameters: List[String]): Entry =
    Entry(
      fqn,
      parameters,
      Tabulated(
        types => Shape.Entries(types.head, types.lift(1).getOrElse(unit), several = true, true),
        filled = true
      ),
      if (parameters.size == 1) "(E => 2) - 1" else "(K => 1 + V) - 1"
    )

  // A trait its one abstract member decides, a function of `arity` of its argument to a scalar.
  private def observed(fqn: Fqn, arity: Int, scalar: String): Entry =
    Entry(
      fqn,
      List("T"),
      Structural(types =>
        Shape.Function(List.fill(arity)(types.head), BuiltinTypes.scalarShape(scalar))
      ),
      s"${List.fill(arity)("T").mkString("(", ", ", ")")} => $scalar"
    )

  private def transparent(fqn: Fqn): Entry = Entry(fqn, Nil, Transparent, "ω")

  // A declaration without type parameters whose values are those of a shape.
  private def constant(fqn: Fqn, shape: Shape, body: String): Entry =
    Entry(fqn, Nil, Structural(_ => shape), body)

  private val unit = Shape.Product(Nil)

  // The bytes a single-pass stream or buffer yields.
  private val bytes = Shape.Repeated(BuiltinTypes.byte)

  private val throwable = Shape.Ground("java.lang.Throwable", Card.Omega)

  // What its public constructor is given: a length and one of the seven units.
  private val finiteDuration =
    Shape.Product(List(BuiltinTypes.scalarShape("Long"), Shape.Sum(List.fill(7)(unit))))

  // A set of the integers that are not negative.
  private val bits =
    Shape.Function(
      List(Shape.Ground("a bit's index", Card.exact(BigInt(2).pow(31)))),
      Shape.Sum(List(unit, unit))
    )

  // Evidence whose methods test a value's class or enumerate a type's cases and fields: a body
  // holding `ClassTag[A]` (or a `Manifest`) can match `case a: A` and so tell `A = Int` from
  // `A = String`, which no parametric body can (Scala 3 reference, "TypeTest"); every
  // `scala.deriving.Mirror` names its type's cases or fields, and `Mirror.Sum.ordinal` tells them
  // apart.
  private val Revealed = List(
    "scala.reflect.ClassTag" -> 1,
    "scala.reflect.TypeTest" -> 2,
    "scala.reflect.Typeable" -> 1,
    "scala.reflect.Manifest" -> 1,
    "scala.deriving.Mirror" -> 0,
    "scala.deriving.Mirror.Product" -> 0,
    "scala.deriving.Mirror.Sum" -> 0,
    "scala.deriving.Mirror.Singleton" -> 0,
    "scala.deriving.Mirror.Of" -> 1,
    "scala.deriving.Mirror.ProductOf" -> 1,
    "scala.deriving.Mirror.SumOf" -> 1
  )

  // The `scala.quoted` types and their arity (scala-library 3.10.1).
  private val Quoted: List[(String, Int)] =
    List("Expr" -> 1, "ExprMap" -> 0, "FromExpr" -> 1, "Quotes" -> 0, "ToExpr" -> 1, "Type" -> 1)

  // The throwables the root imports bind. Their API and why it reads as data:
  // docs/research/pure-code.md §3.
  private val Exceptions: List[String] = BaseTypes.throwables.values.toList.sorted

  // The arbitrary-precision numbers, and the classes whose value is the text it is written as.
  private val Literals = List(
    "scala.math.BigInt",
    "scala.math.BigDecimal",
    "java.math.BigInteger",
    "java.math.BigDecimal",
    "scala.Symbol",
    "java.io.File",
    "java.net.URI",
    "java.nio.file.Path"
  )

  /** The traits their one abstract member decides, how many of its argument the member takes and
    * the scalar it gives: what else they declare agrees with it, a library override included
    * (register D47).
    */
  val Observed: Map[String, (Int, String)] = Map(
    "scala.math.Ordering" -> (2, "Int"),
    "java.util.Comparator" -> (2, "Int"),
    "scala.math.Equiv" -> (2, "Boolean"),
    "scala.util.hashing.Hashing" -> (1, "Int"),
    "java.lang.Comparable" -> (1, "Int")
  )

  // What the model reads of cats, by name. An `Eval` is its value, computed now, later or at every
  // read, which purity does not tell apart (register D58). The collections it keeps from being
  // empty by a check at run time or a private constructor have an element (register D59).
  private val Cats: List[Entry] =
    Entry("cats.Eval", List("A"), Structural(_.head), "A") ::
      List(
        "cats.data.NonEmptySeq",
        "cats.data.NonEmptyVector",
        "cats.data.NonEmptyChainImpl$.Type",
        "cats.data.NonEmptyLazyList$.Type"
      ).map(sequenced) ++ List(
        filled("cats.data.NonEmptyMapImpl$.Type", List("K", "V")),
        filled("cats.data.NonEmptySetImpl$.Type", List("E"))
      )

  /** The names of the only declarations outside the standard library the model reads. */
  val Foreign: Set[String] = Cats.map(_.fqn).toSet

  private val entries: List[Entry] =
    (1 to 22).map(tuple).toList ++ (0 to 22).map(function) ++ List(
      Entry("scala.EmptyTuple", Nil, Structural(_ => Shape.Product(Nil)), "1"),
      Entry(
        "scala.NamedTuple.NamedTuple",
        List("N", "V"),
        Structural(types => types(1)),
        "V"
      ),
      wrapper("scala.Some", List("A"), 0),
      wrapper("scala.util.Left", List("A", "B"), 0),
      wrapper("scala.util.Right", List("A", "B"), 1),
      optional("scala.Option"),
      Entry("scala.util.Either", List("L", "R"), Structural(Shape.Sum(_)), "L + R"),
      wrapper("scala.util.Success", List("T"), 0),
      Entry("scala.util.Failure", List("T"), Structural(_ => throwable), "Throwable"),
      Entry(
        "scala.util.Try",
        List("T"),
        Structural(types => Shape.Sum(throwable :: types)),
        "Throwable + T"
      )
    ) ++ List(
      "scala.collection.immutable.List",
      "scala.collection.immutable.Vector",
      "scala.collection.immutable.IndexedSeq",
      "scala.collection.immutable.Seq",
      "scala.collection.immutable.ArraySeq",
      "scala.Array",
      "scala.collection.Iterator",
      "scala.collection.IterableOnce",
      "java.util.Iterator"
    ).map(sequence) ++
      // Declarations of other packages that hold the same value space (v1.md §2): mutability is a
      // `var` read as a `val`, and ordering or representation is not observed — each keeps its own
      // name, so a rigid constructor's argument still tells them apart.
      Equivalent.sequences.map(sequence) ++ Equivalent.maps.map(map) ++
      Equivalent.sets.map(set) ++ Equivalent.boxed.map(constant) ++ List(
        optional("java.util.Optional"),
        Entry(
          "java.util.concurrent.Callable",
          List("V"),
          Structural(types => Shape.Function(Nil, types.head)),
          "() => V"
        ),
        // Where it is not defined it gives nothing: `isDefinedAt` and `apply` are one `A => Option[B]`.
        Entry(
          "scala.PartialFunction",
          List("A", "B"),
          Structural(types =>
            Shape.Function(types.init, Shape.Sum(List(Shape.Product(Nil), types.last)))
          ),
          "A => 1 + B"
        ),
        Entry(
          "java.util.function.Function",
          List("T", "R"),
          Structural(types => Shape.Function(types.init, types.last)),
          "T => R"
        )
      ) ++ Observed.map { case (fqn, (arity, scalar)) => observed(fqn, arity, scalar) } ++ List(
        constant("scala.concurrent.duration.FiniteDuration", finiteDuration, "Long × 7"),
        constant("scala.concurrent.duration.Deadline", finiteDuration, "Long × 7"),
        // The two infinities and the undefined one, beside the finite ones.
        constant(
          "scala.concurrent.duration.Duration",
          Shape.Sum(List.fill(3)(unit) :+ finiteDuration),
          "3 + Long × 7"
        ),
        constant(
          "java.util.UUID",
          Shape.Ground("java.util.UUID", Card.exact(BigInt(2).pow(128))),
          "2^128"
        ),
        constant("scala.collection.BitSet", bits, "2^(2^31)"),
        constant("scala.collection.immutable.BitSet", bits, "2^(2^31)"),
        constant("scala.collection.mutable.BitSet", bits, "2^(2^31)"),
        constant("java.nio.ByteBuffer", bytes, "Σₙ Byteⁿ"),
        constant("java.io.InputStream", bytes, "Σₙ Byteⁿ"),
        constant("java.io.DataInputStream", bytes, "Σₙ Byteⁿ"),
        excluded(Collected)("java.lang.ref.WeakReference", 1),
        excluded(Collected)("java.lang.ref.ReferenceQueue", 1)
      ) ++ Quoted.map((name, arity) => excluded(Reflection)(s"scala.quoted.$name", arity)) ++
      Revealed.map((fqn, arity) => excluded(Revealing)(fqn, arity)) ++
      (Exceptions ++ Literals).map(transparent) ++
      List("scala.Product", "scala.Equals", "java.lang.CharSequence").map(unmodelled) ++ Cats

  private val byName: Map[String, Entry] = entries.map(entry => entry.fqn -> entry).toMap

  /** The entry of a fully qualified name. */
  def entry(name: String): Option[Entry] = byName.get(name)

  /** Estimate: code as the value it computes, `Expr[T]` as `T`, and a `Type[T]` or `Quotes` as
    * carrying nothing, a lower bound (a quote may build any code of its type, and a macro may read
    * its arguments' syntax and types; docs/plans/estimates.md).
    */
  private def staged(fqn: Fqn, args: List[Shape]): Option[Shape] =
    (fqn, args) match {
      case ("scala.quoted.Expr", List(value)) => Estimates.fallback(Staged)(value)
      case ("scala.quoted.Type", List(_)) | ("scala.quoted.Quotes", Nil) =>
        Estimates.fallback(Staged)(Shape.Product(Nil))
      case _ => None
    }

  val Staged =
    "a lower bound, code read as the value it computes and its types and quotes as carrying nothing"

  private def outside(entry: Entry, reason: Exclusion): String =
    s"outside the counting model: ${entry.fqn} (${reason.why})"

  private def unmodelled(entry: Entry): String =
    s"open stdlib type with unmodelled members: ${entry.fqn}"

  /** What a model spelling applied to these arguments denotes, or why it is not counted. */
  def read(entry: Entry, args: List[Shape]): Either[String, Shape] = entry.reading match {
    case Excluded(reason) =>
      Option
        .when(reason == Reflection)(staged(entry.fqn, args))
        .flatten
        .toRight(outside(entry, reason))
    case Unmodelled                                     => Left(unmodelled(entry))
    case _ if args.isEmpty && entry.parameters.nonEmpty =>
      Left(
        s"higher-kinded argument: ${entry.fqn} (type constructor ${entry.lambda}, " +
          "needs higher-kinded instantiation)"
      )
    case _ if args.size != entry.parameters.size =>
      Left(s"type argument arity: ${entry.fqn} takes ${entry.parameters.size}, given ${args.size}")
    case Structural(shape) => Right(shape(args))
    // Estimate: over an open key or value, a map or set the body builds is one optional value for
    // each key it can make. One it is given is read as the list of its entries, an upper bound, or
    // as the one entry it may hold, a lower bound that confirms it (docs/plans/estimates.md).
    case Tabulated(_, filled) if !args.forall(ClosedSpaces.closed) =>
      def entries(several: Boolean) =
        Shape.Entries(args.head, args.lift(1).getOrElse(unit), several, filled)
      def bound(way: String, reading: String) =
        s"$way, a map or set over an open type read as $reading: ${entry.fqn}" ->
          Estimates.Site.Confirmed
      Estimates
        .directed(
          bound(Estimates.Upper, "the list of its entries"),
          bound(Estimates.Lower, "holding at most one entry")
        )(entries(several = true), entries(several = false))
        .toRight(
          s"${entry.fqn} over an open type is not read (its keys are tested for an equality no " +
            "parametric program has)"
        )
    // Keys and values are content, as a sequence's elements are: the function the container
    // tabulates is no arrow of the program, so their tops take the container's place.
    case Tabulated(shape, _) => Right(shape(args.map(TopTypes.keyed)))
    case Transparent         => Right(Shape.Ground(entry.fqn, Card.Omega))
    // `new Array[E](0)` needs a `ClassTag[E]`, which Scala 3.10.1 synthesizes for every element
    // type but a type parameter, an abstract type member or a singleton of one — `Nothing`, `Null`,
    // an object, a singleton of a class type, an opaque type and `F[A]` included (fixtures) — so
    // only a rigid element is refused. The reading has no polarity: an input array is refused too.
    case Sequence(tagged) if tagged && rigid(args.head) =>
      Left(
        s"Array of an abstract element type is not read: ${entry.fqn} " +
          "(building one needs ClassTag evidence, and the reading has no polarity)"
      )
    case Sequence(_) => Right(Shape.Repeated(args.head))
  }

  // A type parameter or abstract member, read through an existential's opening and a singleton's
  // widened type (`x.type` for `x: A` has no `ClassTag` either). An object's singleton has one.
  private def rigid(element: Shape): Boolean = element match {
    case _: Shape.Atom                     => true
    case Shape.Existential(_, opened)      => rigid(opened)
    case Shape.Singleton(_, Some(widened)) => rigid(widened)
    case _                                 => false
  }

}
