# Omega-power tier: output audit against the eo 1.1.1 corpora

Issue #39 adds the `ωⁿ` tier to both counting algebras, so a count is `a·ε₀ + b·ωⁿ + c·ω + n`
(docs/plans/omega-polynomials.md). This file accounts for every count the change moved in the
two corpus runs: `cats-eo_3:1.1.1` (core) and `cats-eo-jsoniter_3:1.1.1`, measured with
`scripts/measure-corpus.sh` at `6c0dce5` (before) and on `kryptt/omega-power-tier` (after).

## Summary

| Corpus | Before | After |
| --- | --- | --- |
| core, methods | 668: 213 finite · 56 countably infinite · 399 unresolved | 668: 213 finite · 12 ω · 17 ωⁿ · 27 ε₀ · 399 unresolved |
| jsoniter, methods | 132: 18 finite · 51 countably infinite · 63 unresolved | 132: 18 finite · 3 ω · 19 ωⁿ · 29 ε₀ · 63 unresolved |

- No method row moved to or from `?`, and no finite row moved. Every moved method row was ω
  before, the saturated reading of a method count, and is now ω (a bound), ωⁿ or ε₀.
- Core: 46 method rows and 2 definition rows moved. Jsoniter: 49 method rows and 2 definition
  rows moved. The ω count after includes the rows that moved from ω to a bound in ω
  (`≤2^64·ω`, `≤2^32·ω`).
- The C11 change (option 1) decides no row in either corpus: a probe run on the baseline with
  only that change produced reports identical to the baseline.

## Derivation classes

Each moved row belongs to one of these classes. The class gives the derivation; the row lists
below give the members.

**A. An integer result over an infinite argument space: ωⁿ.** A method whose result is a finite
type `R` (`Int`, `Byte`, `Long`, `Boolean`) and whose argument space is `cω + n`, with `c ≥ 2`,
counts `R^(cω + n) = ω^c · R^n`, reported in the ωⁿ tier with coefficient `R^n`. The argument
space holds an `Array[Byte]` (ω: a list over a finite element) times two or more `Int`s, so
`c ≥ 2^32`. Before, the power saturated at ω. Examples: `JsonPathScanner.skipWs`
(`Int^(2^64·ω)` = ωⁿ), `PSVec.isEmpty` (`2^(2^64·ω + 2)` = `4ωⁿ`), `PSVec.length`
(`2^64·ωⁿ`), `JsonSlice.hashCode`, the `IntArrBuilder` members.

**B. A `String`, a list over an infinite element, or a product of infinite spaces in the
exponent: ε₀.** An argument space whose ωⁿ or ε₀ coordinate is nonzero raises any base `≥ 2` to
ε₀ (`Tiers.overInfinite`). `matches(bytes, until, pos, target: String): Boolean` has the
argument space `ω · 2^64 · ω`, ωⁿ, so it is `2^ωⁿ` = ε₀. The `PathParser` members (a `String`
and a `List[PathStep]`), `JsonPathScanner.find*`/`walk` (a `List[PathStep]`), `JsonSlice.apply`,
`toString` and `toArray` (an infinite base over an infinite exponent) and the
`MultiFocusFromList.fromList` rows (`List[A]` in, a list result) are in this class.

**C. `Array[Any]` in an output: ε₀.** A top type in an output is ω (v1.md §2), so an
`Array[Any]` result or field is a list over an infinite element, ε₀ (the strict-collection rule,
counting-data.md §4). Before, every strict collection was ω. Examples: `PSVec.toAnyArray`,
`unsafeShareableArray`, `ObjArrBuilder.freezeArr`, `TraverseBuf.put`. A result that builds a
`PSVec` sums its cases: `PSVec.empty` is `Slice`'s `2^64·ε₀` (an `Array[Any]` and two `Int`s)
plus `Empty`'s 1, and `singleton` and `of` add one `Single` per value of `B` they hold (`+ 2`,
`+ 3`). `pSVecFunctor.map` and `MultiFocusK.mfAssocPSVec.maybeHitTo` keep their exact
coefficients over the same summands.

**D. Two productive cycles in one result: ωⁿ.** A result built from two independent fields, each
a productive cycle, is `ω · ω` = ωⁿ. `Lens.apply[S, A](get: S => A, enplace: (S, A) => S)`
builds a lens whose `get` may return `get(s)`, `get(enplace(s, get(s)))`, … (ω) and whose
`replace` may return `s`, `enplace(s, a)`, `enplace(enplace(s, a), a)`, … (ω). `Lens.curried`,
`SimpleLens.<init>`, `SimpleLens.transformEvidence` and `MultiFocusK.AssocSndZ.<init>` are the
same shape. Before, the product saturated at ω.

**E. A coefficient past the exact budget: a bound.** When an exact `Natural` coefficient
exceeds its budget, the same Kleene iteration runs over the stored side's capacity arithmetic
and reports the bound `≤…` (omega-polynomials.md, "Implementation notes"). The class A or C
reading gives the tier. Examples: `PSVec.slice` and its case overrides
(`≤2^…·ε₀ + ≤2^…`), `ObjArrBuilder.freezeAsPSVec`, `TraverseBuf`'s secondary constructor
(`≤2^(2^37)·ε₀`, class C), and the constructors `PSVec.Slice.<init>` (`≤2^64·ω`),
`TraverseBuf.<init>` (`≤2^32·ω`) and `JsonSlice.<init>` (`≤2^64·ω`): a constructor's top input is
one value, so `Array[Any]` there is ω, times the `Int` fields.

**F. Definitions (stored side).**

- `PSVec.Slice[B]`: ω becomes `≤2^64·ε₀`. Its `Array[Any]` field is a stored top, ω per
  element, so the array is ε₀ (class C), times two `Int`s.
- `TraverseBuf`: ω becomes `?`. Its `Array[Any]` field is now ε₀. The class has no public
  constructor that builds that space, and the `put` builder's body is not read, so Rule B leaves
  the space open. Before, the field was read as ω, which every builder reached.
- `JsoniterPrism#X = (Array[Byte], (Array[Byte], Int, Int))`: ω becomes `≤2^64·ωⁿ`. Two byte
  arrays (ω each, lists over a finite element) and two `Int`s: `ω · ω · 2^64`.
- `JsoniterTraversal#X = (Array[Byte], List[JsonPathScanner.Span])`: ω becomes ωⁿ. A byte array
  and a list over the finite `Span`: `ω · ω`.

## Rows

Format: before -> after, then the row. Generated by comparing the two reports row by row.

### core

```
    ω -> ωⁿ   dev.constructive.eo.data.IntArrBuilder.arr  var arr: Array[Int]
    ω -> ωⁿ   dev.constructive.eo.data.IntArrBuilder.freeze  freeze: Array[Int]
    ω -> ε₀   dev.constructive.eo.data.MultiFocusFromList.forList.fromList  fromList[A](xs: List[A]): List[A]
    ω -> ε₀   dev.constructive.eo.data.MultiFocusFromList.forPSVec.fromArraySlice  fromArraySlice[A](arr: Array[Any], from: Int, size: Int): PSVec[A]
    ω -> ε₀   dev.constructive.eo.data.MultiFocusFromList.forPSVec.fromList  fromList[A](xs: List[A]): PSVec[A]
    ω -> ε₀   dev.constructive.eo.data.MultiFocusFromList.forVector.fromList  fromList[A](xs: List[A]): Vector[A]
    ω -> ωⁿ   dev.constructive.eo.data.MultiFocusK.AssocSndZ.<init>  AssocSndZ[Xo, Xi](val xo: Xo, val lens: Array[Int] | Null, val ys: Array[Any])
    ω -> 340282366920938463500268095579187314689ε₀   dev.constructive.eo.data.MultiFocusK.mfAssocPSVec.maybeHitTo  maybeHitTo[A, B, C, D](xo: Xo, va: PSVec[A], mh: MultiFocusPSMaybeHit[A, B, C, D]): MultiFocus[PSVec][Z, C]
    ω -> ε₀   dev.constructive.eo.data.ObjArrBuilder.arr  var arr: Array[Any]
    ω -> ε₀   dev.constructive.eo.data.ObjArrBuilder.freezeArr  freezeArr: Array[Any]
    ω -> ≤2^279172874240·ε₀ + ≤2^279172874240   dev.constructive.eo.data.ObjArrBuilder.freezeAsPSVec  freezeAsPSVec[A]: PSVec[A]
    ω -> ≤2^1199038364791120855040·ε₀ + ≤2^1199038364791120855040   dev.constructive.eo.data.PSVec.Empty.slice  slice(from: Int, until: Int): PSVec[Nothing]
    ω -> ε₀   dev.constructive.eo.data.PSVec.Empty.toAnyArray  val toAnyArray: Array[Any]
    ω -> ≤2^1199038364791120855040·ε₀ + ≤2^1199038364791120855040   dev.constructive.eo.data.PSVec.Single.slice  slice(from: Int, until: Int): PSVec[B]
    ω -> ε₀   dev.constructive.eo.data.PSVec.Single.toAnyArray  toAnyArray: Array[Any]
    ω -> ≤2^64·ω   dev.constructive.eo.data.PSVec.Slice.<init>  Slice[+B]
    ω -> ε₀   dev.constructive.eo.data.PSVec.Slice.slice  slice(from: Int, until: Int): PSVec[B]
    ω -> ε₀   dev.constructive.eo.data.PSVec.Slice.toAnyArray  toAnyArray: Array[Any]
    ω -> ε₀   dev.constructive.eo.data.PSVec.Slice.unsafeShareableArray  unsafeShareableArray: Array[Any]
    ω -> 18446744073709551616ε₀ + 1   dev.constructive.eo.data.PSVec.empty  empty[B]: PSVec[B]
    ω -> 4ωⁿ   dev.constructive.eo.data.PSVec.equals  equals(that: Any): Boolean
    ω -> ε₀   dev.constructive.eo.data.PSVec.from  from[B](xs: IterableOnce[B]): PSVec[B]
    ω -> 18446744073709551616ωⁿ   dev.constructive.eo.data.PSVec.hashCode  hashCode(): Int
    ω -> (2^(2^70))·ωⁿ   dev.constructive.eo.data.PSVec.hashCode.loop  loop(i: Int, h: Int): Int
    ω -> 4ωⁿ   dev.constructive.eo.data.PSVec.isEmpty  isEmpty: Boolean
    ω -> 4ωⁿ   dev.constructive.eo.data.PSVec.iterator.<new#1>.hasNext  hasNext: Boolean
    ω -> 18446744073709551616ωⁿ   dev.constructive.eo.data.PSVec.iterator.<new#1>.i  var i
    ω -> 18446744073709551616ωⁿ   dev.constructive.eo.data.PSVec.knownSize  knownSize: Int
    ω -> 18446744073709551616ωⁿ   dev.constructive.eo.data.PSVec.length  length: Int
    ω -> 18446744073709551616ε₀ + 3   dev.constructive.eo.data.PSVec.of  of[B](b0: B, b1: B): PSVec[B]
    ω -> (2^(2^32))·ωⁿ   dev.constructive.eo.data.PSVec.pSVecFoldable.foldLeft.loop  loop(i: Int, acc: B): B
    ω -> 340282366920938463463374607431768211456ωⁿ   dev.constructive.eo.data.PSVec.pSVecFoldable.size  size[A](fa: PSVec[A]): Long
    ω -> 340282366920938463518714839652896866306ε₀   dev.constructive.eo.data.PSVec.pSVecFunctor.map  map[A, B](fa: PSVec[A])(f: A => B): PSVec[B]
    ω -> 18446744073709551616ε₀ + 2   dev.constructive.eo.data.PSVec.singleton  singleton[B](b: B): PSVec[B]
    ω -> ≤2^2398076729582241710083·ε₀   dev.constructive.eo.data.PSVec.slice  slice(from: Int, until: Int): PSVec[B]
    ω -> ε₀   dev.constructive.eo.data.PSVec.toAnyArray  toAnyArray: Array[Any]
    ω -> ε₀   dev.constructive.eo.data.PSVec.toString  toString(): String
    ω -> ε₀   dev.constructive.eo.data.PSVec.unsafeShareableArray  unsafeShareableArray: Array[Any]
    ω -> ε₀   dev.constructive.eo.data.PSVec.unsafeWrap  unsafeWrap[B](arr: Array[Any]): PSVec[B]
    ω -> ≤2^32·ω   dev.constructive.eo.data.TraverseBuf.<init>  TraverseBuf
    ω -> ≤2^137438953472·ε₀   dev.constructive.eo.data.TraverseBuf.<init>  this(n: Int, b0: Any)
    ω -> ε₀   dev.constructive.eo.data.TraverseBuf.put  put(idx: Int, b: Any): TraverseBuf
    ω -> ωⁿ   dev.constructive.eo.optics.Lens.apply  apply[S, A](get: S => A, enplace: (S, A) => S)
    ω -> ωⁿ   dev.constructive.eo.optics.Lens.curried  curried[S, A](get: S => A, replace: A => S => S)
    ω -> ωⁿ   dev.constructive.eo.optics.SimpleLens.<init>  SimpleLens[S, A, XA](get: S => A, split: S => (XA, A), combine: (XA, A) => S)
    ω -> ωⁿ   dev.constructive.eo.optics.SimpleLens.transformEvidence  given transformEvidence[S, A, XA](using o: SimpleLens[S, A, XA]): (S => (o.X, A))
    ω -> ≤2^64·ε₀   dev.constructive.eo.data.PSVec.Slice[B]
    ω -> ?   dev.constructive.eo.data.TraverseBuf
```

### jsoniter

```
    ω -> ε₀   dev.constructive.eo.jsoniter.<extension@63>.jsonSlice  jsonSlice(offset: Int, length: Int): JsonSlice
    ω -> ε₀   dev.constructive.eo.jsoniter.InPlaceFocus.raw.<new#1>.encode  encode(a: JsonSlice): JsonSlice
    ω -> ε₀   dev.constructive.eo.jsoniter.InPlaceFocus.raw.<new#1>.read  read(bytes: Array[Byte], start: Int, end: Int): JsonSlice
    ω -> ε₀   dev.constructive.eo.jsoniter.InPlaceFocus.raw.<new#1>.standalone  standalone(a: JsonSlice): JsonSlice
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.find  find(bytes: Array[Byte], from: Int, until: Int, path: List[PathStep]): Span
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.find  find(bytes: Array[Byte], path: List[PathStep]): Span
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.findAll  findAll(bytes: Array[Byte], from: Int, until: Int, path: List[PathStep]): List[Span]
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.findAll  findAll(bytes: Array[Byte], path: List[PathStep]): List[Span]
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.findArrayElement  findArrayElement(bytes: Array[Byte], until: Int, pos0: Int, targetIdx: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.findArrayElementLoop  findArrayElementLoop(bytes: Array[Byte], until: Int, pos: Int, idx: Int, targetIdx: Int): Int
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.findFieldValue  findFieldValue(bytes: Array[Byte], until: Int, pos0: Int, target: String): Int
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.findFieldValueLoop  findFieldValueLoop(bytes: Array[Byte], until: Int, pos: Int, target: String): Int
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.matches  matches(bytes: Array[Byte], until: Int, pos: Int, target: String): Boolean
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.matches.<block#1>.loop  loop(i: Int): Boolean
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.peek  peek(bytes: Array[Byte], until: Int, pos: Int): Byte
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipArray  skipArray(bytes: Array[Byte], until: Int, pos0: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipArray.loop  loop(pos: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipDigits  skipDigits(bytes: Array[Byte], until: Int, i: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipLiteral  skipLiteral(bytes: Array[Byte], until: Int, pos: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipNumber  skipNumber(bytes: Array[Byte], until: Int, pos: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipObject  skipObject(bytes: Array[Byte], until: Int, pos0: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipObjectLoop  skipObjectLoop(bytes: Array[Byte], until: Int, pos: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipString  skipString(bytes: Array[Byte], until: Int, pos: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipString.loop  loop(i: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipValue  skipValue(bytes: Array[Byte], until: Int, pos: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipWs  skipWs(bytes: Array[Byte], until: Int, pos: Int): Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonPathScanner.skipWs.loop  loop(i: Int): Int
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.stringEqualsAscii  stringEqualsAscii(bytes: Array[Byte], until: Int, from: Int, to: Int, target: String): Boolean
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonPathScanner.walk  walk(bytes: Array[Byte], until: Int, pos: Int, path: List[PathStep]): Span
    ω -> ≤2^64·ω   dev.constructive.eo.jsoniter.JsonSlice.<init>  JsonSlice
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonSlice.apply  apply(buf: ByteBuffer): JsonSlice
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonSlice.apply  apply(bytes: Array[Byte]): JsonSlice
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonSlice.apply  apply(bytes: Array[Byte], offset: Int, length: Int): JsonSlice
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonSlice.equals  equals(that: Any): Boolean
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonSlice.hashCode  hashCode: Int
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonSlice.hashCode.loop  loop(i: Int, h: Int): Int
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonSlice.toArray  toArray: Array[Byte]
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonSlice.toString  toString: String
    ω -> ε₀   dev.constructive.eo.jsoniter.JsonSlice.unchecked  unchecked(bytes: Array[Byte], offset: Int, length: Int): JsonSlice
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsonSlice.until  until: Int
    ω -> ε₀   dev.constructive.eo.jsoniter.JsoniterPrism.scanRange  scanRange[A, R](bytes: Array[Byte], from: Int, until: Int, steps: List[PathStep])(inline decode: (Int, Int) => A, inline miss: R, inline hit: (Int, Int, A) => R): R
    ω -> ε₀   dev.constructive.eo.jsoniter.JsoniterPrism.spliceRange  spliceRange(src: Array[Byte], from: Int, until: Int, start: Int, end: Int, enc: Array[Byte], encFrom: Int, encLength: Int): Array[Byte]
    ω -> ε₀   dev.constructive.eo.jsoniter.JsoniterTraversal.spliceAll  spliceAll(bytes: Array[Byte], from: Int, until: Int, replacements: List[(JsonPathScanner.Span, Array[Byte])]): Array[Byte]
    ω -> ε₀   dev.constructive.eo.jsoniter.PathParser.parse  parse(input: String): Either[String, List[PathStep]]
    ω -> ε₀   dev.constructive.eo.jsoniter.PathParser.parseField  parseField(s: String, pos: Int, acc: List[PathStep]): Either[String, List[PathStep]]
    ω -> ε₀   dev.constructive.eo.jsoniter.PathParser.parseField.<block#1>.scanEnd  scanEnd(end: Int): Int
    ω -> ε₀   dev.constructive.eo.jsoniter.PathParser.parseIndex  parseIndex(s: String, pos: Int, acc: List[PathStep]): Either[String, List[PathStep]]
    ω -> ε₀   dev.constructive.eo.jsoniter.PathParser.parseIndex.<block#1>.scanEnd  scanEnd(end: Int): Int
    ω -> ε₀   dev.constructive.eo.jsoniter.PathParser.parseSteps  parseSteps(s: String, pos: Int, acc: List[PathStep]): Either[String, List[PathStep]]
    ω -> ≤2^64·ωⁿ   dev.constructive.eo.jsoniter.JsoniterPrism#X
    ω -> ωⁿ   dev.constructive.eo.jsoniter.JsoniterTraversal#X
```
