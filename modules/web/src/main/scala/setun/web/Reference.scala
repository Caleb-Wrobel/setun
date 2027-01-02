package setun.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import setun.core.Tryte
import setun.machine.*

/** The instruction set as a card that lies over the right of the page and
  * leaves the program's text in view. Its words are those of the "Next" line.
  */
object Reference:
  private val FullText = "https://github.com/Caleb-Wrobel/setun/blob/main/docs/setun-70/instruction-set.md"
  private val CardId = "reference"

  final case class Entry(code: Tryte, mnemonic: String, meaning: String)

  val basic: List[Entry] =
    BasicOp.values.toList.map(op => Entry(Instruction.encode(op), op.mnemonic, Show.meaning(op)))
  val special: List[Entry] =
    SpecialOp.values.toList.map(op => Entry(Instruction.encode(op), op.mnemonic, Show.meaning(op)))

  /** The button that opens the card, and the card. */
  def apply(now: Signal[Session]): List[HtmlElement] =
    val open = Var(false)
    val toggle = button(
      typ := "button",
      title := "Keyboard: I",
      aria.expanded <-- open,
      aria.controls := CardId,
      "Instruction set",
      onClick --> (_ => open.update(!_)),
    )
    val card = div(idAttr := CardId, cls := "card", role := "region", aria.label := "Instruction set", hidden <-- open.signal.map(!_))
    def close(): Unit =
      // the focus would be lost with the card
      if card.ref.contains(dom.document.activeElement) then toggle.ref.focus()
      open.set(false)
    card.amend(
      windowEvents(_.onKeyDown) --> { e =>
        if e.key == "Escape" then close()
        else if e.key.toLowerCase == "i" && Controls.isShortcut(e) then if open.now() then close() else open.set(true)
      },
      div(
        cls := "card-head",
        h2("Instruction set"),
        a(href := FullText, target := "_blank", "Full description ↗"),
        button(typ := "button", title := "Keyboard: Esc", "Close", onClick --> (_ => close())),
      ),
      div(
        cls := "card-body",
        tabIndex := 0, // so that the keyboard can scroll it
        role := "group",
        aria.label := "Instructions",
        contents(now.map(nextCode).distinct),
      ),
    )
    List(toggle, card)

  private def nextCode(s: Session): Option[Tryte] =
    s.machine.memory.tryte(s.machine.cPage, s.machine.cOffset).toOption

  private def contents(next: Signal[Option[Tryte]]): List[HtmlElement] =
    List(
      p(
        cls := "about",
        "T is the top word of the operand stack, S the one below it, and t the first tryte of T. ",
        "The next instruction is marked ▶.",
      ),
      h3("Operands and system calls"),
      table(
        tbody(
          row(
            next.map(_.map(Instruction.decode).exists { case _: Instruction.OperandRef => true; case _ => false }),
            code("LRAAAA"),
            "push […]",
            "Push trytes from memory. L is how many: - is 1, 0 is 2, + is 3. R is the page register: h[−1], h[0] or h[+1]. " +
              "AAAA is the address, −40 to +40. L and R can't both be 0.",
          ),
          row(
            next.map(_.map(Instruction.decode).exists { case _: Instruction.MacroCall => true; case _ => false }),
            code("00-NNN"),
            "macro N",
            "Make system call N, −13 to +13. Works in user mode only.",
          ),
        )
      ),
      h3("Basic operations"),
      p(cls := "about", "These work in every mode."),
      operations(basic, next),
      h3("Special operations"),
      p(cls := "about", "These work in system mode and in macro-operation mode."),
      operations(special, next),
    )

  private def operations(entries: List[Entry], next: Signal[Option[Tryte]]): HtmlElement =
    table(tbody(entries.map(e => row(next.map(_.contains(e.code)), Parts.trits(e.code), e.mnemonic, e.meaning))))

  private def row(next: Signal[Boolean], machineCode: HtmlElement, mnemonic: String, meaning: String): HtmlElement =
    tr(
      cls("next") <-- next,
      td(cls := "mark", child.maybe <-- next.map(Option.when(_)(span(aria.label := "next", role := "img", "▶")))),
      th(Parts.scope := "row", code(mnemonic)),
      td(machineCode),
      td(meaning),
    )
