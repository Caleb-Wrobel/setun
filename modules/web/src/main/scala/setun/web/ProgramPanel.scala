package setun.web

import com.raquo.laminar.api.L.*
import setun.core.Tryte
import setun.machine.*
import setun.machine.asm.{Program, TextProgram}

/** A stretch of a page that holds instructions: `from` up to, not
  * including, `until`.
  */
final case class Code(program: Program, from: Int, until: Int)

object Code:
  /** Every unbroken run of instructions, page by page. */
  def listings(program: TextProgram): List[Code] =
    for
      page <- program.pages
      addresses = page.instructions
      from <- addresses.filterNot(a => addresses.contains(a - 1)).toList.sorted
      until = Iterator.from(from).find(a => !addresses.contains(a)).get
    yield Code(page.program, from, until)

/** The assembled instructions as they sit in memory, with the next one marked. */
object ProgramPanel:
  def apply(now: Signal[Session], settings: Var[Settings]): HtmlElement =
    Fold(Panel.Listing, settings, "Instructions in memory")(
      div(cls := "listings", children <-- now.map(s => Code.listings(s.program).map(listing(s.machine, _)))),
    ).amend(cls := "program")

  private def listing(m: MachineState, c: Code): HtmlElement =
    val page = c.program.pageIndex
    val labels = c.program.labels.groupMap(_._2)(_._1)
    table(
      caption(s"Page ${Show.signed(page)}"),
      tbody(
        (c.from to c.until).flatMap: addr =>
          val names = labels.getOrElse(addr, Nil).map: name =>
            tr(cls := "label", td(), td(colSpan := 4, s"$name:"))
          val next = m.cPage == page && m.cOffset == addr
          names ++ Option.when(addr < c.until)(row(m, c, addr, next))
      ),
    )

  private def row(m: MachineState, c: Code, addr: Int, next: Boolean): HtmlElement =
    val tryte: Tryte = Changes.contents(m, c.program.pageIndex)(addr - Memory.MinAddr)
    val i = Instruction.decode(tryte)
    tr(
      cls("next") := next,
      td(cls := "mark", if next then span(aria.label := "next", role := "img", "▶") else emptyNode),
      td(cls := "address", Show.signed(addr)),
      td(Parts.trits(tryte)),
      td(code(Show.mnemonic(i))),
      td(cls := "value", Show.operand(m, i).map(Show.word)),
    )
