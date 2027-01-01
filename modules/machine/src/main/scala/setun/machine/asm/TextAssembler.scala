package setun.machine.asm

import setun.core.{Trit, Tryte, Word}
import setun.machine.*

/** A page assembled from text.
  *
  * @param lines        the source line that filled each address, constants excluded
  * @param instructions the addresses that hold instructions, not data
  * @param constants    the addresses of the constants that instructions push
  */
final case class SourcePage(
    program: Program,
    lines: Map[Int, Int],
    instructions: Set[Int],
    constants: Set[Int],
)

/** A program assembled from text. It starts on its first page, at the
  * first instruction there.
  *
  * @param end the (page, address) that means it has finished, because the
  *            machine has no halt instruction: the label `end` on the first
  *            page or, without one, just past that page's last instruction
  */
final case class TextProgram(first: SourcePage, others: List[SourcePage], mode: Trit, end: (Int, Int)):
  def pages: List[SourcePage] = first :: others

  def boot: MachineState =
    val memory = Memory(pages.map(p => p.program.pageIndex -> p.program.page).toMap)
    first.program.boot.copy(memory = memory, c1 = mode)

  /** The source line of the instruction at `addr` on `page`. */
  def lineAt(page: Int, addr: Int): Option[Int] =
    pages.find(_.program.pageIndex == page).flatMap(_.lines.get(addr))

/** Assembles programs written as text (see docs/assembly.md) by driving
  * `AsmBuilder`. It works in three stages: read every line, check pages and
  * labels, build the pages. Each stage reports all the mistakes it finds,
  * and the next one only runs if there were none.
  */
object TextAssembler:
  /** Where lines go that come before any `page` line: the first RAM page. */
  val DefaultPage = 5
  val End = "end"

  def assemble(source: String): Either[List[SourceError], TextProgram] =
    for
      lines <- readLines(source)
      mode <- startMode(lines)
      layouts <- collect(splitPages(lines).map(layOut))
      _ <- checkPages(layouts)
      pages <- collect(layouts.map(build))
    yield
      val first = pages.head
      val end = first.program.labels.getOrElse(End, first.instructions.max + 1)
      TextProgram(first, pages.tail, mode, (first.program.pageIndex, end))

  /** All the results, or else all the errors. */
  private def collect[A](results: List[Either[List[SourceError], A]]): Either[List[SourceError], List[A]] =
    val (errors, values) = results.partitionMap(identity)
    if errors.isEmpty then Right(values) else Left(errors.flatten)

  private def failIfAny(errors: List[SourceError]): Either[List[SourceError], Unit] =
    if errors.isEmpty then Right(()) else Left(errors)

  // -- stage 1: read every line ------------------------------------------

  private def readLines(source: String): Either[List[SourceError], List[SourceLine]] =
    collect(source.linesIterator.toList.zipWithIndex.map: (text, i) =>
      LineParser.parse(i + 1, text).left.map(List(_)))

  // -- stage 2: check pages and labels -----------------------------------

  private def startMode(lines: List[SourceLine]): Either[List[SourceError], Trit] =
    val modes = lines.collect { case SourceLine(n, _, Some(Statement.Mode(c1))) => (n, c1) }
    failIfAny(modes.drop(1).map((n, _) => SourceError(n, "The mode has already been set.")))
      .map(_ => modes.headOption.fold(Trit.P)(_._2))

  /** The lines of one page; `start` is the line that opened it. */
  private final case class PageLines(index: Int, start: Int, lines: List[SourceLine])

  private def splitPages(lines: List[SourceLine]): List[PageLines] =
    val (before, rest) = lines.span(pageNumber(_).isEmpty)
    val explicit = List.unfold(rest):
      case head :: tail =>
        val (body, next) = tail.span(pageNumber(_).isEmpty)
        // a label on the `page` line itself belongs to the new page
        Some((PageLines(pageNumber(head).get, head.number, head :: body), next))
      case Nil => None
    val hasContent = before.exists(l => l.label.nonEmpty || l.statement.exists(!isMode(_)))
    if hasContent || explicit.isEmpty then PageLines(DefaultPage, 1, before) :: explicit
    else explicit

  private def pageNumber(line: SourceLine): Option[Int] =
    line.statement.collect { case Statement.Page(index) => index }

  private def isMode(s: Statement): Boolean = s match
    case Statement.Mode(_) => true
    case _                 => false

  /** A page whose lines and labels have their addresses. */
  private final case class Layout(page: PageLines, lines: List[(Int, SourceLine)], labels: Map[String, Int])

  /** Every statement's size is known up front, so addresses are too, and
    * labels can be used before the line that defines them.
    */
  private def layOut(page: PageLines): Either[List[SourceError], Layout] =
    val addresses = page.lines.scanLeft(Memory.MinAddr): (addr, line) =>
      line.statement match
        case Some(Statement.Org(to)) => to
        case s                       => addr + s.fold(0)(_.size)
    val lines = addresses.zip(page.lines)
    val defined = for (addr, line) <- lines; name <- line.label yield (name, addr, line.number)
    val firstUse = defined.reverse.map((name, _, number) => name -> number).toMap
    val duplicates = defined.collect:
      case (name, _, number) if firstUse(name) != number =>
        SourceError(number, s"The label '$name' is already on line ${firstUse(name)}.")
    val missing =
      for
        line <- page.lines
        name <- line.statement.toList.flatMap(_.labels).distinct
        if !firstUse.contains(name)
      yield SourceError(line.number, s"There is no label '$name' on page ${page.index}.")
    failIfAny((duplicates ++ missing).sortBy(_.line))
      .map(_ => Layout(page, lines, defined.map((name, addr, _) => name -> addr).toMap))

  private def checkPages(layouts: List[Layout]): Either[List[SourceError], Unit] =
    val pages = layouts.map(_.page)
    val repeated = pages.zipWithIndex.collect:
      case (p, i) if pages.take(i).exists(_.index == p.index) =>
        SourceError(p.start, s"Page ${p.index} has already been written.")
    val first = pages.head
    val empty = Option.when(!first.lines.exists(_.statement.exists(_.isInstruction))):
      SourceError(first.start, "The program has no instructions on its first page.")
    failIfAny(empty.toList ++ repeated)

  // -- stage 3: build the pages ------------------------------------------

  private def build(layout: Layout): Either[List[SourceError], SourcePage] =
    val builder = AsmBuilder(layout.page.index)
    val errors = layout.lines.flatMap: (_, line) =>
      try
        line.label.foreach(builder.label)
        line.statement.foreach(emit(builder, layout.labels, _))
        None
      catch case AssemblyError(message) => Some(SourceError(line.number, s"${message.capitalize}."))
    // once a page is too full, every later line fails too: the first error says it all
    failIfAny(errors.take(1)).map: _ =>
      val cells =
        for
          (addr, line) <- layout.lines
          s <- line.statement.toList
          i <- 0 until s.size
        yield (addr + i, line.number, s.isInstruction)
      val instructions = cells.collect { case (addr, _, true) => addr }
      val program = builder.finish()
      SourcePage(
        program.copy(entry = instructions.headOption.getOrElse(program.entry)),
        cells.map((addr, number, _) => addr -> number).toMap,
        instructions.toSet,
        builder.constants,
      )

  private def emit(b: AsmBuilder, labels: Map[String, Int], statement: Statement): Unit =
    def number(v: Value): Int = v match
      case Value.Number(n)   => n.toInt // a word fits in an Int
      case Value.Label(name) => labels(name)
    def reference(c: Cell): Tryte = Asm.ref(c.length, c.register, number(c.addr))
    def tryte(v: Value | Cell): Tryte = v match
      case c: Cell  => reference(c)
      case v: Value => Tryte.fromInt(number(v))

    statement match
      case Statement.Page(_) | Statement.Mode(_) => ()
      case Statement.Org(addr)                   => b.org(addr)
      case Statement.Trytes(values)              => values.foreach(v => b.raw(tryte(v)))
      case Statement.Words(values) =>
        values.foreach(n => Word.fromLong(n).trytes.toList.foreach(b.raw))
      case Statement.Push(value)         => b.push(b.const(number(value)))
      case Statement.PushSenior(value)   => b.push(b.constSenior(number(value)))
      case Statement.PushCell(cell)      => b.raw(reference(cell))
      case Statement.PushReference(cell) => b.push(b.constSenior(reference(cell).toInt))
      case Statement.Jump(condition, label) =>
        condition match
          case Condition.Always   => b.jump(label)
          case Condition.Negative => b.jumpIfNeg(label)
          case Condition.Zero     => b.jumpIfZero(label)
          case Condition.Positive => b.jumpIfPos(label)
      case Statement.Macro(n)    => b.macroOp(n)
      case Statement.Basic(op)   => b.op(op)
      case Statement.Special(op) => b.op(op)
