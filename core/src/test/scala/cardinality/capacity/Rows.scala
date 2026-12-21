package cardinality.capacity

import cardinality.analysis.inhabitation.Inhabitation.Count

/** How the stored-value specs read definition rows: each row of a source set as a reader sees it, a
  * type's size, a source's total, and one constructor's method-side count.
  */
private[capacity] object Rows {

  import Definition.Kind

  /** A row's number, `—` for an abstraction, or the class of its `?` with the reasons it names. */
  def verdict(d: Definition): String =
    if (d.unbound.isEmpty) d.size.fold("—")(_.render)
    else {
      val kind = Definition.gap(d) match {
        case Some(Definition.Gap.Unresolved) => "unresolved"
        case Some(Definition.Gap.Open)       => "open"
        case _                               => "instantiation"
      }
      d.unbound.map(_.render).mkString(s"$kind[", ", ", "]")
    }

  private def table(definitions: List[Definition]): Map[(String, Definition.Kind), String] =
    definitions.map(d => (d.name, d.kind) -> verdict(d)).toMap

  /** One source's rows, read alone: compiled first, as every fixture is (`Compiled`). */
  def rows(code: String): Map[(String, Definition.Kind), String] =
    table(cardinality.Compiled.definitions(code))

  /** The size a reference to the type `code` spells holds: what the row of its alias reads. */
  def typeSize(code: String): Size =
    cardinality.Compiled
      .definitions(s"type T = $code")
      .find(_.name == "T")
      .flatMap(_.size)
      .getOrElse(throw new AssertionError(s"no size for the alias of $code"))

  /** What one source's definitions hold together: its class, enum, module and top-level value rows,
    * summed in row order. An abstraction, an alias and an opaque type add no value of their own. A
    * capacity does not add associatively, so this flat sum can differ from one that adds each
    * definition to the sum of those nested in it: only for capacities nested in a module, which no
    * fixture has. A row with reasons has no count, only a stand-in size, so a source holding one
    * has no total: this fails naming the row, and its spec pins the row's verdict instead.
    */
  def total(code: String): Size = {
    val summed = cardinality.Compiled
      .definitions(code)
      .filter(d => Set(Kind.Class, Kind.Enum, Kind.Object, Kind.Value)(d.kind))
    summed.find(_.unbound.nonEmpty).foreach { d =>
      throw new AssertionError(s"no total: row ${d.name} is ${verdict(d)}")
    }
    summed.flatMap(_.size).foldLeft(NothingSize)(_ + _)
  }

  /** The rows of a source set laid out as files, read as the report reads a compiled module: the
    * files on disk and their classes. Support the set withholds (`Compiled.withheld`,
    * `Compiled.withheldFile`) is compiled against and not written, so this reading is not supplied
    * it either.
    */
  def rowsOf(files: (String, String)*): Map[(String, Definition.Kind), String] =
    table(cardinality.Compiled.report(files*).definitions)

  /** The method side's count for the signature `name` of a source set. */
  def constructor(name: String, files: (String, String)*): Count =
    cardinality.Compiled
      .analyze(cardinality.Compiled.inputs(files*))
      .find(_.name == name)
      .map(_.count)
      .getOrElse(throw new AssertionError(s"no signature $name"))

}
