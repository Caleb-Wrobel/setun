package setun.web

import com.raquo.laminar.api.L.*

/** The machine itself: the map of memory and the stack beside the registers,
  * and below them the program's page and the stack's page, open together.
  */
object MachinePanel:
  def apply(now: Signal[Session]): HtmlElement =
    val view = MemoryView(now)
    div(
      cls := "machine",
      div(MemoryPanel.map(view), StackPanel(now)),
      RegisterPanel(now),
      MemoryPanel.pages(view),
      ProgramPanel(now),
    )
