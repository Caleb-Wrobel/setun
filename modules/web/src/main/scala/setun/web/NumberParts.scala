package setun.web

import com.raquo.laminar.api.L.*
import setun.core.Trit

/** The pieces that the number card and the converter are made of. */
object NumberParts:
  private def name(t: Trit): String = t match
    case Trit.N => "minus"
    case Trit.Z => "zero"
    case Trit.P => "plus"

  /** As the page writes numbers, with a real minus sign. */
  private def sign(t: Trit): String = if t == Trit.N then "−" else t.symbol.toString

  /** One element for each place. Each stays the same element when its digit
    * changes, or a button would lose the focus by being pressed.
    */
  private def places(number: Var[Playground])(draw: (Place, Signal[Place]) => HtmlElement): HtmlElement =
    div(
      cls := "places",
      children <-- number.signal.map(_.shown).split(_.exponent): (exponent, first, place) =>
        draw(first, place).amend(
          cls := "place",
          // a gap between trytes
          cls("first") := exponent % Playground.Short == Playground.Short - 1,
        ),
    )

  /** For each place a +, a 0 and a − to pick from, and what the pick adds. */
  def columns(number: Var[Playground]): HtmlElement =
    places(number): (first, place) =>
      div(
        role := "group",
        aria.label := s"The ${first.worth} place",
        small(first.label),
        List(Trit.P, Trit.Z, Trit.N).map: t =>
          button(
            typ := "button",
            cls := name(t),
            aria.label := name(t),
            aria.pressed <-- place.map(p => if p.trit == t then "true" else "false"),
            sign(t),
            onClick --> (_ => number.update(_.set(first.exponent, t))),
          ),
        span(
          cls("zero") <-- place.map(_.trit == Trit.Z),
          child.text <-- place.map(p => if p.trit == Trit.Z then "0" else sign(p.trit) + p.label),
        ),
      )

  /** For each place its digit, which turns into the next one when pressed. */
  def digits(number: Var[Playground]): HtmlElement =
    places(number): (first, place) =>
      div(
        small(first.label),
        button(
          typ := "button",
          cls <-- place.map(p => name(p.trit)),
          aria.label <-- place.map(p => s"The ${p.worth} place: ${name(p.trit)}"),
          child.text <-- place.map(p => sign(p.trit)),
          onClick --> (_ => number.update(_.turn(first.exponent))),
        ),
      )

  def sum(number: Signal[Playground]): HtmlElement =
    p(
      cls := "sum",
      aria.live := "polite",
      child.text <-- number.map(n => s"${n.sum} = "),
      b(child.text <-- number.map(n => Show.decimal(n.value))),
    )

  /** The number in decimal, and ways to change it. */
  def decimal(number: Var[Playground], more: Modifier[HtmlElement]*): HtmlElement =
    def change(text: String, name: String, can: Playground => Boolean, go: Playground => Playground) =
      button(
        typ := "button",
        text,
        aria.label := name,
        disabled <-- number.signal.map(!can(_)),
        onClick --> (_ => number.update(go)),
      )
    div(
      cls := "decimal",
      label(
        span("Decimal"),
        input(
          typ := "text",
          autoComplete := "off",
          controlled(
            value <-- number.signal.map(_.text),
            onInput.mapToValue --> (text => number.update(_.enter(text))),
          ),
        ),
      ),
      change("− 1", "Subtract 1", _.canAdd(-1), _.add(-1)),
      change("+ 1", "Add 1", _.canAdd(1), _.add(1)),
      change("Negate", "Negate", _ => true, _.negate),
      more,
      child.maybe <-- number.signal.map(_.problem).distinct.map(_.map(m => p(cls := "problem", role := "alert", m))),
    )
