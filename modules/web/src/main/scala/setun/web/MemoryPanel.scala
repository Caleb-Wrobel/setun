package setun.web

import com.raquo.laminar.api.L.*
import setun.core.Tryte
import setun.machine.*

/** Operating memory: a map of all 27 pages, and one of them as a grid.
  * Nine is the natural width: 27 pages make three rows, the last of them
  * exactly the RAM, and a page's 81 trytes make a square in which every
  * row holds three stack words.
  */
object MemoryPanel:
  private val Side = 9
  private val columns = -4 to 4
  private val rows = -4 to 4

  def apply(now: Signal[Session]): HtmlElement =
    val pinned = Var(Option.empty[Int]) // None follows the program
    val decimal = Var(false)
    val shown = now.combineWith(pinned.signal).map((s, page) => page.getOrElse(s.machine.cPage))

    sectionTag(
      cls := "memory",
      h2("Memory"),
      div(cls := "pages", (-13 to 13).map: page =>
        pageButton(page, now, shown, () => pinned.set(Some(page)))
      ),
      div(
        cls := "options",
        label(
          input(
            typ := "checkbox",
            checked <-- pinned.signal.map(_.isEmpty),
            // switching off stays on the page being shown
            onChange.mapToChecked.compose(_.withCurrentValueOf(shown)) --> ((on, page) =>
              pinned.set(Option.when(!on)(page))
            ),
          ),
          " Follow the program",
        ),
        label(
          input(typ := "checkbox", checked <-- decimal, onChange.mapToChecked --> decimal),
          " Decimal",
        ),
      ),
      child <-- now.combineWith(shown, decimal.signal).map(grid),
      key,
    )

  private def kind(page: Int): String = if Memory.isRam(page) then "RAM" else "ROM"

  private def blank(m: MachineState, page: Int): Boolean =
    Changes.contents(m, page).forall(_ == Tryte.Zero)

  private def pageButton(
      page: Int,
      now: Signal[Session],
      shown: Signal[Int],
      choose: () => Unit,
  ): HtmlElement =
    val marks = now.map: s =>
      List(
        Option.when(s.machine.cPage == page)("▶" -> "next instruction"),
        Option.when(s.machine.stackPage == page)("S" -> "stack"),
        Option.when(s.changes.cells(page).nonEmpty)("◆" -> "changed"),
      ).flatten
    button(
      typ := "button",
      cls := kind(page).toLowerCase,
      cls("blank") <-- now.map(s => blank(s.machine, page)),
      aria.pressed <-- shown.map(p => if p == page then "true" else "false"),
      aria.label <-- now.combineWith(marks).map: (s, ms) =>
        val empty = Option.when(blank(s.machine, page))("blank")
        (List(s"Page ${Show.signed(page)}", kind(page)) ++ empty ++ ms.map(_._2)).mkString(", "),
      span(Show.signed(page)),
      small(child.text <-- marks.map(_.map(_._1).mkString)),
      onClick --> (_ => choose()),
    )

  private def grid(s: Session, page: Int, decimal: Boolean): HtmlElement =
    val m = s.machine
    val cells = Changes.contents(m, page)
    val changed = s.changes.cells(page)
    val isStack = m.stackPage == page
    // slot k fills 3k−1 … 3k+1, and the stack pointer names the next free slot
    val stackEnd = 3 * Show.address(m.pa) - 1
    val about =
      if isStack then s"operand stack, ${m.operands.length} of 26 words in use"
      else if blank(m, page) then "blank"
      else ""
    div(
      cls := "grid",
      table(
        caption(
          s"Page ${Show.signed(page)}, ${kind(page)}",
          if about.isEmpty then "" else s": $about",
        ),
        thead(tr(td(), columns.map(c => th(Parts.scope := "col", Show.signed(c))))),
        tbody(
          rows.map: r =>
            tr(
              th(Parts.scope := "row", Show.signed(r * Side)),
              columns.map: c =>
                val addr = r * Side + c
                val tryte = cells(addr - Memory.MinAddr)
                val next = m.cPage == page && m.cOffset == addr
                val free = isStack && addr >= stackEnd
                td(
                  cls("next") := next,
                  cls("changed") := changed(addr),
                  cls("free") := free,
                  title := (List(s"Address ${Show.signed(addr)}: ${Show.decimal(tryte.toInt)}")
                    ++ Option.when(next)("next instruction")
                    ++ Option.when(changed(addr))("changed by the last step")
                    ++ Option.when(free)("free stack space")).mkString(", "),
                  if decimal then code(cls("zero") := tryte == Tryte.Zero, Show.decimal(tryte.toInt))
                  else Parts.trits(tryte),
                )
            )
        ),
      ),
    )

  private def key: HtmlElement = p(
    cls := "key",
    "A cell's address is its row number plus its column number. ",
    span(cls := "next", "Filled"),
    " is the next instruction, ",
    span(cls := "changed", "boxed"),
    " is what the last step changed, and ",
    span(cls := "free", "struck out"),
    " is free stack space, where old words stay behind.",
  )
