package setun.web

import com.raquo.laminar.api.L.*
import setun.core.*
import setun.machine.*

/** The operand stack and the registers. */
object StatePanel:
  def apply(now: Signal[Session]): HtmlElement =
    val view = now.map(s => (s.machine, s.changes))
    sectionTag(
      cls := "state",
      h2("Operand stack"),
      child <-- view.map(stack),
      h2("Registers"),
      child <-- view.map(registers),
      child.maybe <-- now.map(s => output(s.machine)),
      detailsTag(
        summaryTag("Less used registers"),
        child <-- view.map(moreRegisters),
      ),
    )

  private def row(
      changed: Boolean,
      name: String,
      decimal: String,
      ternary: HtmlElement,
  ): HtmlElement =
    tr(
      cls("changed") := changed,
      Parts.changeMark(changed),
      th(Parts.scope := "row", name),
      td(cls := "number", decimal),
      td(ternary),
    )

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
            row(changed(i), name, Show.word(w), Parts.trits(w))
        )
      )

  private def registers(m: MachineState, changes: Changes): HtmlElement =
    def pageReg(i: Trit) =
      row(changes.in(_.h(i)), s"h[${Show.signed(i.value)}]", s"page ${Show.signed(m.h(i))}", page(m.h(i)))
    table(
      tbody(
        row(changes.in(_.r), "R", Show.word(m.r), Parts.trits(m.r)),
        row(changes.in(_.y), "Y", Show.word(m.y), Parts.trits(m.y)),
        row(changes.in(_.e), "e", Show.decimal(m.e.toInt), Parts.trits(m.e)),
        row(changes.in(_.c1), "mode", Show.mode(m.c1), Parts.trits(Vector(m.c1))),
        row(
          changes.in(x => (x.cPage, x.cOffset)),
          "next",
          s"page ${Show.signed(m.cPage)}, ${Show.signed(m.cOffset)}",
          span(page(m.cPage), " ", Parts.trits(Trits.fromLong(m.cOffset, 4))),
        ),
        List(Trit.N, Trit.Z, Trit.P).map(pageReg),
        row(
          changes.in(x => (x.ph, x.pa)),
          "ph:pa",
          pointer(m.ph, m.pa),
          span(Parts.trits(m.ph), " ", Parts.trits(m.pa)),
        ),
      )
    )

  private def moreRegisters(m: MachineState, changes: Changes): HtmlElement =
    val (ph, pa) = m.reserve
    table(
      tbody(
        row(changes.in(_.cb), "cb", "", Parts.trits(m.cb)),
        row(changes.in(_.cc), "cc", "", Parts.trits(m.cc)),
        row(
          changes.in(_.reserve),
          "reserve ph:pa",
          pointer(ph, pa),
          span(Parts.trits(ph), " ", Parts.trits(pa)),
        ),
        List(Trit.N, Trit.Z, Trit.P).map: i =>
          row(
            changes.in(_.q(i)),
            s"q[${Show.signed(i.value)}]",
            s"drum page ${Show.signed(m.q(i))}",
            Parts.trits(Trits.fromLong(m.q(i), 8)),
          ),
      )
    )

  /** What the program has written out; nothing until it writes something. */
  private def output(m: MachineState): Option[HtmlElement] =
    val written = List(Trit.N, Trit.Z, Trit.P).flatMap: i =>
      m.channels(i).output.map(w => row(false, s"channel ${Show.device(i)}", Show.word(w), Parts.trits(w)))
    Option.when(written.nonEmpty)(div(h2("Output"), table(tbody(written))))

  private def page(n: Int): HtmlElement = Parts.trits(Trits.fromLong(n, 3))

  private def pointer(ph: Vector[Trit], pa: Vector[Trit]): String =
    val stackPage = Show.address(ph) + 9
    s"page ${Show.signed(stackPage)}, slot ${Show.signed(Show.address(pa))}"
