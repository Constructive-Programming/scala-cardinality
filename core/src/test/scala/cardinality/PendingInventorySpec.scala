package cardinality

import scala.jdk.CollectionConverters.*

import java.nio.file.{Files, Path}
import org.specs2.mutable.Specification

/** The hand-kept inventories against the specs they name: pending.txt lists every `Pending.*`
  * example (reason | spec | title, sorted), and every example rejected-fixtures.txt names exists.
  */
class PendingInventorySpec extends Specification {

  private val PendingList = "docs/plans/compiled-own-types/pending.txt"

  private lazy val root: Path = Iterator
    .iterate(Path.of("").toAbsolutePath)(_.getParent)
    .takeWhile(_ != null)
    .find(dir => Files.exists(dir.resolve(PendingList)))
    .get

  // Every test source but this one, whose text names the markers it looks for.
  private lazy val specs: List[(Path, String)] = {
    val files = Files.walk(root.resolve("core/src/test/scala"))
    try
      files.iterator.asScala
        .filter(file =>
          file.toString.endsWith(".scala") && !file.endsWith("PendingInventorySpec.scala")
        )
        .map(file => file -> Files.readString(file))
        .toList
    finally files.close()
  }

  private val Use = """Pending\s*\.\s*(knownLoss|rejectedFixture|uncompiled)\b""".r
  private val Interpolated = """(?:^|\n)[ \t]*([^\n]*?)[ \t]*\$\{\s*\z""".r
  private val Named = """"([^"\n]*)"\s*in\s*\z""".r
  private val Owner = """(?m)^(?:final\s+)?class\s+(\w+)""".r

  /** A use's line as pending.txt spells it: an `s2` line's text before `${`, or the string before
    * `in`. A use in neither style is listed as unread, so the inventory never drops it.
    */
  private def line(file: Path, text: String, use: scala.util.matching.Regex.Match): String = {
    val before = text.substring(0, use.start)
    val spec = Owner.findAllMatchIn(before).toList.lastOption.fold("?")(_.group(1))
    val title = Interpolated
      .findFirstMatchIn(before)
      .orElse(Named.findFirstMatchIn(before))
      .fold(s"unread use in $file at offset ${use.start}")(_.group(1))
    s"${Pending.reasons(use.group(1))} | $spec | $title"
  }

  /** What is wrong with `listed` as the inventory of `found`: missing and stale lines, else the
    * first pair out of order.
    */
  private def drift(listed: List[String], found: List[String]): List[String] = {
    val missing = found.diff(listed).map("missing: " + _)
    val stale = listed.diff(found).map("stale: " + _)
    val order =
      listed.zip(listed.drop(1)).find(_ > _).map { case (a, b) => s"out of order: $a / $b" }
    if (missing.nonEmpty || stale.nonEmpty) missing ++ stale else order.toList
  }

  "pending.txt" should {
    "list every Pending example, sorted, and nothing else" in {
      val found = specs.flatMap((file, text) => Use.findAllMatchIn(text).map(line(file, text, _)))
      val listed = Files.readAllLines(root.resolve(PendingList)).asScala.toList.filter(_.nonEmpty)
      drift(listed, found).mkString("\n") === ""
    }

    "read both spec styles" in {
      def read(body: String) = {
        val text = s"class TSpec {\n  $body }"
        line(Path.of("T.scala"), text, Use.findFirstMatchIn(text).get)
      }
      (read(
        "s2\"\"\"\n  a title  ${Pending\n  .knownLoss(x)}"
      ) === "(c) known loss | TSpec | a title")
        .and(
          read(
            "\"a title\" in Pending.uncompiled(x)"
          ) === s"${Pending.reasons("uncompiled")} | TSpec | a title"
        )
    }
  }

  // Column 2 of rejected-fixtures.txt, `Spec.example`: a `def` or `val` of that spec.
  "rejected-fixtures.txt" should {
    "name only examples that exist" in {
      val list = Files.readAllLines(root.resolve("core/src/test/resources/rejected-fixtures.txt"))
      val named = list.asScala.toList.filterNot(_.startsWith("#")).map(_.split("  ")(1))
      val dead = named.filterNot { name =>
        val (spec, example) = name.splitAt(name.indexOf('.'))
        specs.exists((_, text) =>
          s"\\bclass\\s+$spec\\b".r.findFirstIn(text).nonEmpty &&
            s"\\b(def|val)\\s+${example.drop(1)}\\b".r.findFirstIn(text).nonEmpty
        )
      }
      dead must beEmpty
    }
  }
}
