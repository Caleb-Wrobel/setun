package setun.web

import com.raquo.laminar.api.L.*
import setun.machine.*

/** The words on the operand stack, top first. */
object StackPanel:
  def apply(now: Signal[Session], settings: Var[Settings]): HtmlElement =
    Fold(Panel.Stack, settings, "Operand stack", Some(Role.Stack))(
      child <-- now.map(s => stack(s.machine, s.changes)),
    ).amend(cls := "state stack")

  private def stack(m: MachineState, changes: Changes): HtmlElement =
    val words = m.operands
    if words.isEmpty then p(cls := "empty", "The stack is empty.")
    else
      val changed = changes.operands
      table(
        tbody(
          words.zipWithIndex.map: (w, i) =>
            val name = i match
              case 0 => "T"
              case 1 => "S"
              case _ => (i + 1).toString
            Parts.row(changed(i), name, Show.word(w), Parts.trits(w))
        )
      )
