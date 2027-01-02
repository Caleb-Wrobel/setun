package setun.web

import com.raquo.laminar.api.L.*
import setun.machine.*

/** The words on the operand stack, top first. */
object StackPanel:
  def apply(now: Signal[Session], settings: Var[Settings], pick: Observer[Picked]): HtmlElement =
    Fold(Panel.Stack, settings, "Operand stack", Some(Role.Stack))(
      child <-- now.map(s => stack(s.machine, s.changes, pick)),
    ).amend(cls := "state stack")

  private def stack(m: MachineState, changes: Changes, pick: Observer[Picked]): HtmlElement =
    val words = m.operands
    if words.isEmpty then p(cls := "empty", "The stack is empty.")
    else
      val changed = changes.operands
      table(
        tbody(
          words.zipWithIndex.map: (w, i) =>
            val (name, longName) = i match
              case 0 => ("T", "T, top of the stack")
              case 1 => ("S", "S, second on the stack")
              case _ => ((i + 1).toString, s"Word ${i + 1} of the stack")
            val value = Parts.value(longName, Some(Role.Stack), w.trits, Parts.trits(w), pick)
            Parts.row(changed(i), name, Show.word(w), value)
        )
      )
