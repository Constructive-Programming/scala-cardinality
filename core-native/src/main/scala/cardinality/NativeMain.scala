package cardinality

import cardinality.reporting.Report
import cardinality.tasty.CompiledClasses
import java.io.File
import java.nio.file.{Path, Paths}

/** Entry point of the native binary (experimental): prints `Report.of`'s report of the sources.
  *
  * {{{
  * scala-cardinality-native --jdk <paths> --classes <paths> [--classpath <paths>] <source>...
  * }}}
  *
  *   - `--jdk`: the JDK's classes, directories or jars. A native binary holds no JDK to read them
  *     from. Extract them once from a JDK with `jimage extract --dir jdk $JAVA_HOME/lib/modules`
  *     and pass every module directory it makes (`jdk/java.base`, …), path-separated.
  *   - `--classes`: the sources' compiled output (rule T: a source without it is refused).
  *   - `--classpath`: the classpath it was compiled against, the Scala library jar included.
  *   - `<source>`: a Scala source, a directory of them or a sources jar.
  *
  * `<paths>` are separated by the platform's path separator (`:`). Exits with 1 when the report has
  * errors.
  */
object NativeMain {

  def main(args: Array[String]): Unit = {
    val (options, sources) = parse(args.toList, Map.empty)
    options.get("--jdk").foreach(System.setProperty("cardinality.jdk", _))
    val classes = options
      .get("--classes")
      .map(output => CompiledClasses(paths(output), options.get("--classpath").fold(Nil)(paths)))
    val found = Report.of(sources.map(Paths.get(_)), classes)
    println(found.render)
    if (found.errors.nonEmpty) sys.exit(1)
  }

  private val Options = Set("--jdk", "--classes", "--classpath")

  private def parse(
      args: List[String],
      options: Map[String, String]
  ): (Map[String, String], List[String]) =
    args match {
      case option :: value :: rest if Options(option) => parse(rest, options + (option -> value))
      case rest                                       => (options, rest)
    }

  private def paths(list: String): List[Path] =
    list.split(File.pathSeparator).toList.filter(_.nonEmpty).map(Paths.get(_))

}
