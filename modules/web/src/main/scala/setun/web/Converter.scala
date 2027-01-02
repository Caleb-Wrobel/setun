package setun.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import setun.core.*

/** A page with nothing but a number on a balance scale, to put in a blog post.
  * It is built on its own (the webConverter project), without the emulator.
  */
object Converter:
  /** What lies on the two sides of the scale. The number lies with the −
    * weights, so that the scale is level; a negative one lies with the +.
    */
  final case class Scale(minus: List[Place], plus: List[Place], number: Long)

  def scale(p: Playground): Scale =
    Scale(p.places.filter(_.trit == Trit.N), p.places.filter(_.trit == Trit.P), p.value)

  def main(args: Array[String]): Unit =
    render(dom.document.getElementById("app"), page(Var(Playground(Tryte.fromInt(15)))))

  def page(number: Var[Playground]): HtmlElement =
    mainTag(
      cls := "number",
      aria.label := "Balanced ternary converter",
      child <-- number.signal.map(n => draw(scale(n))),
      NumberParts.digits(number),
      NumberParts.sum(number.signal),
      NumberParts.decimal(number),
    )

  // the sum below says the same in words, so this is a picture to a screen reader
  private def draw(s: Scale): HtmlElement =
    div(
      cls := "scale",
      aria.hidden := true,
      side("minus", s.minus, Option.when(s.number > 0)(s.number), "− weights"),
      side("plus", s.plus, Option.when(s.number < 0)(-s.number), "+ weights"),
      div(cls := "beam"),
    )

  private def side(kind: String, weights: List[Place], number: Option[Long], name: String): HtmlElement =
    div(
      cls := "side",
      div(
        cls := "pan",
        number.map(n => span(cls := "load", n.toString)),
        weights.map(w => span(cls := s"weight $kind", cls := s"size-${w.exponent}", w.label)),
      ),
      p(if number.isDefined then s"The number and the $name" else s"The $name"),
    )
