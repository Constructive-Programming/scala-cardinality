//> using scala 3.10.1

// Total program cardinality before and after a pass, as one polynomial a·ε₀ + b·ωⁿ + c·ω + n.
//
// Usage: scala-cli run report-diff.scala -- <before report.txt> <after report.txt> [--rows]
// Native: scala-cli --power package --native report-diff.scala -o report-diff
// Every row of both sections (implementations and stored values) is summed. `?` rows have no
// size and are counted beside the polynomial, as are formulas in type parameters (`2^|A|`); `—` rows
// have none of their own. A bound `≤2^k`
// counts as 2^k, a coefficient too (`≤2^64·ω`, `(2^(2^70))·ωⁿ`). The finite part is exact up to 2^53, otherwise printed as a tower of twos
// (≈2^(2^103.00)). `--rows` also lists every row whose size changed, appeared (`·`) or left;
// `--check` runs the arithmetic's self-check.

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** A finite size as a tower of `height` twos over `top`: 2^(2^(…^top)). Sizes here reach
  * 2^(2^(2^37)), far past a Double and past any BigInt worth building. Canonical form: `top` at
  * most 2^53 (so an integer is exact), and above 53 when `height` is positive.
  */
final case class Tower(height: Int, top: Double):
  def isZero: Boolean = height == 0 && top == 0
  def log2: Tower     = if height > 0 then Tower(height - 1, top) else Tower(0, lg(top))
  def exp2: Tower     = Tower.normal(height + 1, top)

  def +(that: Tower): Tower =
    val (hi, lo) = if Tower.ordering.gteq(this, that) then (this, that) else (that, this)
    hi.height match
      case 0 => Tower.normal(0, hi.top + lo.top)
      // 2^x + 2^y = 2^(x + log2(1 + 2^(y - x)))
      case 1 => Tower.normal(1, hi.top + lg(1 + math.pow(2, (if lo.height == 1 then lo.top else lg(lo.top)) - hi.top)))
      // ponytail: above 2^(2^53) the smaller summand moves no printed digit, so it is dropped
      case _ => hi

  def *(that: Tower): Tower = if isZero || that.isZero then Tower.Zero else (log2 + that.log2).exp2
  def ^(that: Tower): Tower = if that.isZero then Tower.One else if isZero then Tower.Zero else (that * log2).exp2

  def render: String =
    if height == 0 then BigDecimal(top).setScale(0, BigDecimal.RoundingMode.HALF_EVEN).toString
    else "≈" + "2^(" * (height - 1) + f"2^$top%.2f" + ")" * (height - 1)

object Tower:
  val Zero: Tower = Tower(0, 0)
  val One: Tower  = Tower(0, 1)
  private val Cap = math.pow(2, 53)

  private val Elided = """…\d+\((\d+)digits\).*""".r

  given ordering: Ordering[Tower] = Ordering.by(t => (t.height, t.top))

  def normal(height: Int, top: Double): Tower =
    if top > Cap then normal(height + 1, lg(top))
    else if height > 0 && top <= 53 then normal(height - 1, math.pow(2, top))
    else Tower(height, top)

  /** A finite size as the report prints it: numbers, `^`, `·`, `+` and parentheses; `≤` and
    * `(lossy)` are ignored.
    */
  def parse(text: String): Tower =
    val src = text.replace("≤", "").replace("(lossy)", "").filterNot(_.isWhitespace)
    var at  = 0
    def eat(c: Char): Boolean = at < src.length && src(at) == c && { at += 1; true }
    def sum(): Tower =
      var left = product()
      while eat('+') do left = left + product()
      left
    def product(): Tower =
      var left = power()
      while eat('·') do left = left * power()
      left
    def power(): Tower =
      val base = atom()
      if eat('^') then base ^ power() else base
    def atom(): Tower =
      if eat('(') then
        val inner = sum()
        if !eat(')') then sys.error(s"unread size: $text")
        inner
      else
        val digits = src.drop(at).takeWhile(_.isDigit)
        if digits.isEmpty then sys.error(s"unread size: $text")
        at += digits.length
        // A number past 300 digits leaves Double's range: read its first 300 and the power of ten left.
        val (lead, rest) = digits.splitAt(300)
        // One past 100 digits is printed short: `121505395106…648510764813 (19729 digits)`.
        val left = src.drop(at) match
          case Elided(length) => at = src.indexOf("digits)", at) + 7; length.toInt - lead.length
          case _              => rest.length
        val first = normal(0, lead.toDouble)
        if left == 0 then first else first * Tower(0, left * lg(10)).exp2
    val result = sum()
    if at != src.length then sys.error(s"unread size: $text")
    result

def lg(x: Double): Double = math.log(x) / math.log(2)

/** Coefficients per tier, highest first: ε₀, ωⁿ, ω, then the finite part. */
final case class Polynomial(terms: Map[String, Tower], finite: Tower, unresolved: Int, formulas: Int = 0):
  def add(tier: String, coefficient: Tower): Polynomial =
    copy(terms = terms.updated(tier, terms.getOrElse(tier, Tower.Zero) + coefficient))

val Tiers = List("ε₀", "ωⁿ", "ω")

/** (section:name, size) per row; a repeated name is numbered in report order. */
def rows(path: String): List[(String, String)] =
  val lines = Files.readAllLines(Path.of(path)).asScala.toList
  val (_, _, out) = lines.foldLeft((Option.empty[String], Map.empty[String, Int], Vector.empty[(String, String)])) {
    case ((section, seen, out), line) =>
      if line.startsWith("Stored-value estimates") then (Some("stored"), seen, out)
      else if line.startsWith("Generic method") then (Some("signature"), seen, out)
      else
        section.filter(_ => line.nonEmpty && !line.startsWith(" ")).map(s => (s, line.split(" {2,}"))) match
          case Some((s, cols)) if cols.length >= 3 =>
            val key = s"$s:${cols(1)}"
            val n   = seen.getOrElse(key, 0) + 1
            (section, seen.updated(key, n), out :+ ((if n > 1 then s"$key #$n" else key), cols(0)))
          case _ => (section, seen, out)
  }
  out.toList

// A term of a tier: `ω`, `3ω`, `18446744073709551616ωⁿ`, `≤2^64·ε₀`, `(2^(2^70))·ωⁿ`.
val Transfinite = """(.*?)·?(ε₀|ωⁿ|ω)""".r

def term(p: Polynomial, text: String): Polynomial = text match
  case Transfinite(k, tier) => p.add(tier, if k.isEmpty then Tower.One else Tower.parse(k))
  case finite               => p.copy(finite = p.finite + Tower.parse(finite))

def polynomial(path: String): Polynomial =
  rows(path).map(_._2).foldLeft(Polynomial(Map.empty, Tower.Zero, 0)) {
    case (p, "?")  => p.copy(unresolved = p.unresolved + 1)
    case (p, "—")  => p
    case (p, size) if size.contains('|') => p.copy(formulas = p.formulas + 1)
    // An estimate (`~`) counts in the totals like an exact row (docs/plans/estimates.md).
    case (p, size) => size.stripPrefix("~").split(" \\+ ").map(_.trim).foldLeft(p)(term)
  }

def coefficient(k: Tower): String =
  if k == Tower.One then "" else if k.height == 0 then k.render else s"(${k.render})·"

def render(p: Polynomial): String =
  val parts = Tiers.flatMap(t => p.terms.get(t).filterNot(_.isZero).map(k => coefficient(k) + t)) :+ p.finite.render
  parts.mkString(" + ") + s"   (${p.unresolved} rows ?${if p.formulas == 0 then "" else s", ${p.formulas} formulas"})"

// The smallest check that fails if the tower arithmetic breaks.
def selfCheck(): Unit =
  def shows(size: String, rendered: String): Unit =
    val got = Tower.parse(size).render
    assert(got == rendered, s"$size renders $got, not $rendered")
  shows("2^32 + 2", "4294967298")
  shows("3·4", "12")
  shows("2^320", "≈2^320.00")
  shows(BigInt(2).pow(4000).toString, "≈2^4000.00")
  shows("131820409343…706910949376 (1205 digits)·2", "≈2^4001.00")
  shows("(131820409343…706910949376 (1205 digits))", "≈2^4000.00")
  shows("2^(2^103)", "≈2^(2^103.00)")
  shows("2^(2^33)·4294967297^(2^32)", "≈2^146028888065.44")
  shows("2^(2^32·3^(2^32)·4294967297^(2^32))", "≈2^(2^144246315611.43)")
  shows("2^(2^103) + 2^(2^102)", "≈2^(2^103.00)")
  def sums(sizes: List[String], rendered: String): Unit =
    val got = render(sizes.foldLeft(Polynomial(Map.empty, Tower.Zero, 0))((p, s) => s.split(" \\+ ").foldLeft(p)(term)))
    assert(got == rendered, s"$sizes sum to $got, not $rendered")
  sums(List("ω", "3ω + 4", "ωⁿ + 2ω", "ε₀"), "ε₀ + ωⁿ + 6ω + 4   (0 rows ?)")
  sums(List("3ωⁿ", "4ωⁿ"), "7ωⁿ + 0   (0 rows ?)")
  sums(List("≤2^64·ε₀ + ≤2^64", "(2^(2^70))·ωⁿ"), "(≈2^64.00)·ε₀ + (≈2^(2^70.00))·ωⁿ + ≈2^64.00   (0 rows ?)")

@main def reportDiff(args: String*): Unit =
  args.filterNot(_ == "--rows") match
    case Seq("--check") => selfCheck()
    case Seq(before, after) =>
      println("before: " + render(polynomial(before)))
      println("after:  " + render(polynomial(after)))
      if args.contains("--rows") then
        val (old, now) = (rows(before).toMap, rows(after).toMap)
        (old.keySet ++ now.keySet).toList.sorted.foreach { key =>
          val (a, b) = (old.getOrElse(key, "·"), now.getOrElse(key, "·"))
          if a != b then
            val Array(section, name) = key.split(":", 2)
            println(f"  $section%-9s $a%16s → $b%-16s $name")
        }
    case _ => sys.exit { System.err.println("usage: report-diff <before report.txt> <after report.txt> [--rows]"); 2 }
