package setun.web

import com.raquo.laminar.api.L.*
import setun.core.Tryte
import setun.machine.*

/** What the memory panels show: the stack's page is always open, next to a
  * page that follows the program until another one is picked.
  */
final class MemoryView(val now: Signal[Session]):
  val pinned: Var[Option[Int]] = Var(None) // None follows the program
  val decimal: Var[Boolean] = Var(false)
  val page: Signal[Int] =
    now.combineWith(pinned.signal).map((s, page) => page.getOrElse(s.machine.cPage))
  /** One page instead of two when the program's page is the stack's. */
  val open: Signal[List[Int]] = now.combineWith(page).map((s, p) => List(p, s.machine.stackPage).distinct)

/** Operating memory: a map of all 27 pages, and the open ones as grids.
  * Nine is the natural width: 27 pages make three rows, the last of them
  * exactly the RAM, and a page's 81 trytes make a square in which every
  * row holds three stack words.
  */
object MemoryPanel:
  private val Side = 9
  private val columns = -4 to 4
  private val rows = -4 to 4

  def map(view: MemoryView, settings: Var[Settings]): HtmlElement =
    import view.{decimal, pinned}
    Fold(Panel.Memory, settings, "Memory")(
      div(cls := "pages", (-13 to 13).map(pageButton(_, view))),
      div(
        cls := "options",
        label(
          input(
            typ := "checkbox",
            checked <-- pinned.signal.map(_.isEmpty),
            // switching off stays on the page being shown
            onChange.mapToChecked.compose(_.withCurrentValueOf(view.page)) --> ((on, page) =>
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
    ).amend(cls := "memory")

  def pages(view: MemoryView, settings: Var[Settings], pick: Observer[Picked]): HtmlElement =
    Fold(Panel.Pages, settings, "Open pages")(
      div(
        cls := "grids",
        children <-- view.now.combineWith(view.open, view.decimal.signal).map: (s, open, decimal) =>
          open.map(grid(s, _, decimal, pick)),
      ),
      key,
    ).amend(cls := "memory open")

  private def kind(page: Int): String = if Memory.isRam(page) then "RAM" else "ROM"

  private def blank(m: MachineState, page: Int): Boolean =
    Changes.contents(m, page).forall(_ == Tryte.Zero)

  private def pageButton(page: Int, view: MemoryView): HtmlElement =
    import view.now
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
      cls <-- now.map(s => Role.ofPage(s, page).fold("")(r => s"is-${r.name}")),
      aria.pressed <-- view.open.map(open => if open.contains(page) then "true" else "false"),
      aria.label <-- now.combineWith(marks).map: (s, ms) =>
        val empty = Option.when(blank(s.machine, page))("blank")
        (List(s"Page ${Show.signed(page)}", kind(page)) ++ empty ++ ms.map(_._2)).mkString(", "),
      span(Show.signed(page)),
      small(child.text <-- marks.map(_.map(_._1).mkString)),
      // the stack's page is open already, so picking it leaves the other one alone
      onClick.compose(_.sample(now).filter(_.machine.stackPage != page)) --> (_ => view.pinned.set(Some(page))),
    )

  private def grid(s: Session, page: Int, decimal: Boolean, pick: Observer[Picked]): HtmlElement =
    val m = s.machine
    val cells = Changes.contents(m, page)
    val changed = s.changes.cells(page)
    val isStack = m.stackPage == page
    val about =
      if isStack then s"operand stack, ${m.operands.length} of 26 words in use"
      else if Role.ofPage(s, page).nonEmpty then "program"
      else if blank(m, page) then "blank"
      else ""
    div(
      cls := "grid",
      table(
        caption(
          Role.color(Role.ofPage(s, page)),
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
                val free = isStack && addr >= Role.stackEnd(s)
                val role = Role.ofCell(s, page, addr)
                td(
                  Role.color(role),
                  cls("next") := next,
                  cls("changed") := changed(addr),
                  cls("free") := free,
                  title := (List(s"Address ${Show.signed(addr)}: ${Show.decimal(tryte.toInt)}")
                    ++ role.map(_.name)
                    ++ Option.when(next)("next instruction")
                    ++ Option.when(changed(addr))("changed by the last step")
                    ++ Option.when(free)("free stack space")).mkString(", "),
                  Parts.value(
                    s"Page ${Show.signed(page)}, address ${Show.signed(addr)}",
                    role,
                    tryte.trits,
                    if decimal then code(cls("zero") := tryte == Tryte.Zero, Show.decimal(tryte.toInt))
                    else Parts.trits(tryte),
                    pick,
                  ),
                )
            )
        ),
      ),
    )

  private def key: HtmlElement = p(
    cls := "key",
    span(Role.color(Some(Role.Program)), "Program"),
    ", ",
    span(Role.color(Some(Role.Data)), "data"),
    " and ",
    span(Role.color(Some(Role.Stack)), "stack"),
    " keep their color across the page. A cell's address is its row number plus its column number. ",
    span(cls := "next", "Filled"),
    " is the next instruction, ",
    span(cls := "changed", "boxed"),
    " is what the last step changed, and ",
    span(cls := "free", "struck out"),
    " is free stack space, where old words stay behind.",
  )
