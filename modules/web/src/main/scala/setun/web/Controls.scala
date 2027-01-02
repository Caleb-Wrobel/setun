package setun.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import setun.machine.Instruction

/** Choosing a program and moving through its run. */
object Controls:
  def apply(workspace: Var[Workspace], session: Var[Session]): HtmlElement =
    val now = session.signal
    def control(text: String, key: String, enabled: Session => Boolean, go: Session => Session) =
      button(
        typ := "button",
        text,
        title := s"Keyboard: $key",
        disabled <-- now.map(!enabled(_)),
        onClick --> (_ => session.update(go)),
      )
    sectionTag(
      cls := "controls",
      aria.label := "Controls",
      label(
        cls := "pick",
        span("Program"),
        select(
          Sample.all.map: s =>
            val edited = workspace.signal.map(w => s != Sample.own && w.isEdited(s)).distinct
            option(value := s.id, child.text <-- edited.map(if _ then s"${s.name} (edited)" else s.name)),
          value <-- workspace.signal.map(_.sample.id),
          onChange.mapToValue --> (id => workspace.update(_.choose(id))),
        ),
      ),
      div(
        cls := "buttons",
        control("Reset", "R", _.canGoBack, _.reset),
        control("← Back", "←", _.canGoBack, _.back),
        control("Step →", "→", _.canGoForward, _.forward).amend(cls := "primary"),
        control("Run to end", "E", _.canGoForward, _.toEnd()),
        reference,
      ),
      div(
        cls := "status",
        // a run that plays would never stop talking
        aria.live <-- now.map(s => if s.playing.isEmpty then "polite" else "off"),
        strong(child.text <-- now.map(s => s"Step ${s.history.position}")),
        child <-- now.map(next),
        child.maybe <-- now.map(madeBy),
      ),
      Timeline(workspace, session),
    )

  /** Says so when the current entry is a change made by hand, not a step. */
  private def madeBy(s: Session): Option[HtmlElement] =
    s.branches.editAt(s.history.position).map: e =>
      p(cls := "edited", if e.isInput then s"Input: ${Show.edit(e)}." else s"You set ${Show.edit(e)}.")

  /** What happens next, or why nothing does. */
  private def next(s: Session): HtmlElement =
    val m = s.machine
    (m.fault, s.waitingFor) match
      case (_, Some(channel)) =>
        p(b("Waiting. "), s"The program reads channel ${Show.device(channel)} next. Send it something under Input and output.")
      case (Some(f), _) => p(cls := "fault", b("Stopped. "), Show.fault(f))
      case _ if s.finished => p(b("Finished. "), "The program has reached its end.")
      case _ =>
        m.memory.tryte(m.cPage, m.cOffset) match
          case Left(f) => p(cls := "fault", Show.fault(f))
          case Right(k) =>
            val i = Instruction.decode(k)
            p("Next: ", code(Show.mnemonic(i)), " ", Show.meaning(m, i))

  /** Keys work anywhere except in lists and text fields, which use them themselves. */
  def onKey(e: dom.KeyboardEvent, session: Var[Session]): Unit =
    val typing = e.target match
      case _: dom.HTMLSelectElement   => true
      case _: dom.HTMLTextAreaElement => true
      case i: dom.HTMLInputElement    => i.`type` == "text"
      case _                          => false
    if !typing && !e.ctrlKey && !e.metaKey && !e.altKey then
      val go: Option[Session => Session] = e.key match
        case "ArrowRight" => Some(_.forward)
        case "ArrowLeft"  => Some(_.back)
        case "r" | "R"    => Some(_.reset)
        case "e" | "E"    => Some(_.toEnd())
        case "p" | "P"    => Some(_.toggle(Direction.Forward))
        case "b" | "B"    => Some(_.toggle(Direction.Backward))
        case _            => None
      go.foreach: f =>
        e.preventDefault()
        session.update(f)

  /** Opens in its own tab, because leaving the page would lose the run. */
  private def reference: HtmlElement =
    a(
      cls := "reference",
      href := "https://github.com/Caleb-Wrobel/setun/blob/main/docs/setun-70/instruction-set.md",
      target := "_blank",
      "Instruction set ↗",
    )
