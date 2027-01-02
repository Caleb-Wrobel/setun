package setun.web

import com.raquo.laminar.api.L.*
import com.raquo.laminar.codecs.StringAsIsCodec
import setun.core.*

/** Small pieces the panels share. */
object Parts:
  /** Which way a header cell points; Laminar doesn't define this one. */
  val scope: HtmlAttr[String] = htmlAttr("scope", StringAsIsCodec)

  /** Trits with the zeros dimmed, so that the digits that count stand out. */
  def trits(ts: Vector[Trit]): HtmlElement =
    code(
      cls := "trits",
      ts.map(t => if t == Trit.Z then span(cls := "zero", "0") else span(t.symbol.toString)),
    )

  def trits(t: Tryte): HtmlElement = trits(t.trits)

  /** A word as its three trytes. */
  def trits(w: Word): HtmlElement =
    val (a, b, c) = w.trytes
    span(cls := "word", trits(a), " ", trits(b), " ", trits(c))

  /** A value that opens on a card when it is clicked; `text` is what it looks like. */
  def value(name: String, role: Option[Role], trits: Vector[Trit], text: HtmlElement, pick: Observer[Picked]): HtmlElement =
    button(
      typ := "button",
      cls := "pick-value",
      aria.label := s"$name: ${Show.decimal(Trits.toLong(trits))}",
      text,
      inContext(el => onClick.mapTo(Picked(name, role, trits, el.ref)) --> pick),
    )

  /** Marks a row as changed by the last step, in shape as well as colour. */
  def changeMark(changed: Boolean): HtmlElement =
    td(cls := "mark", if changed then span(aria.label := "changed", role := "img", "◆") else emptyNode)

  /** One value of the machine: its name, in words or decimal, and in trits. */
  def row(
      changed: Boolean,
      name: String,
      decimal: String,
      ternary: HtmlElement,
  ): HtmlElement =
    tr(
      cls("changed") := changed,
      changeMark(changed),
      th(scope := "row", name),
      td(cls := "number", decimal),
      td(ternary),
    )
