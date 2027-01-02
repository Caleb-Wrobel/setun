package setun.web

import com.raquo.laminar.api.L.*

/** The machine itself: the map of memory and the stack beside the registers,
  * then its I/O channels, and below them the program's page and the stack's page, open together.
  */
object MachinePanel:
  def apply(session: Var[Session], settings: Var[Settings], pick: Observer[Picked]): HtmlElement =
    val now = session.signal
    val view = MemoryView(now)
    div(
      cls := "machine",
      div(MemoryPanel.map(view, settings), StackPanel(now, settings, pick)),
      RegisterPanel(now, settings, pick),
      IoPanel(session, settings),
      MemoryPanel.pages(view, settings, pick),
      ProgramPanel(now, settings),
    )
