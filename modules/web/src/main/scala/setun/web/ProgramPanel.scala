package setun.web

import com.raquo.laminar.api.L.*
import setun.core.Tryte
import setun.machine.*

/** The sample's instructions, with the next one marked. */
object ProgramPanel:
  def apply(now: Signal[Session]): HtmlElement =
    sectionTag(
      cls := "program",
      h2("Program"),
      p(cls := "about", child.text <-- now.map(_.sample.about)),
      children <-- now.map(s => s.sample.code.map(listing(s.machine, _))),
    )

  private def listing(m: MachineState, c: Code): HtmlElement =
    val page = c.program.pageIndex
    val labels = c.program.labels.groupMap(_._2)(_._1)
    table(
      caption(c.title),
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
