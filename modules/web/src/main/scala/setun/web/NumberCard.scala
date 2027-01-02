package setun.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import scala.scalajs.js
import setun.core.Trit

/** A value on the page that was clicked: what it is, its digits, and the
  * button that shows it.
  */
final case class Picked(name: String, role: Option[Role], trits: Vector[Trit], button: dom.html.Element)

/** Takes a clicked value apart, on a card next to it. It closes when the
  * machine moves on, since the value may be another one by then.
  */
object NumberCard:
  /** Where something is on the page, in pixels from its top left corner. */
  final case class Box(left: Double, top: Double, width: Double, height: Double)

  private val Gap = 12.0

  /** The card's top left corner: right of the value if it fits there, else left of it, else below. */
  def place(value: Box, card: Double, page: Double): (Double, Double) =
    val right = value.left + value.width + Gap
    val left = value.left - Gap - card
    if right + card + Gap <= page then (right, value.top)
    else if left >= Gap then (left, value.top)
    else (math.max(Gap, math.min(value.left, page - Gap - card)), value.top + value.height + Gap)

  def apply(picked: Var[Option[Picked]], now: Signal[Session]): Modifier[HtmlElement] =
    List(
      child.maybe <-- picked.signal.map(_.map(card(_, () => picked.set(None)))),
      now.map(_.machine).distinctByRef.changes.mapTo(None) --> picked,
    )

  private def card(value: Picked, close: () => Unit): HtmlElement =
    val number = Var(Playground(value.trits))
    val titleId = "number-card-title"

    def moveTo(el: dom.html.Element): Unit =
      val root = dom.document.documentElement
      val b = value.button.getBoundingClientRect()
      val box = Box(b.left + dom.window.scrollX, b.top + dom.window.scrollY, b.width, b.height)
      val (left, top) = place(box, el.offsetWidth, root.clientWidth)
      el.style.left = s"${left}px"
      el.style.top = s"${top}px"
      // where there is no room for a whole word, start at the digits that count least
      val places = el.querySelector(".places")
      places.scrollLeft = places.scrollWidth

    sectionTag(
      cls := "number-card number",
      Role.color(value.role),
      aria.labelledBy := titleId,
      tabIndex := -1,
      onMountUnmountCallback(
        mount = ctx =>
          value.button.classList.add("open")
          moveTo(ctx.thisNode.ref)
          ctx.thisNode.ref.focus()
          // focusing is content with a card that is partly in view
          ctx.thisNode.ref.asInstanceOf[js.Dynamic].scrollIntoView(js.Dynamic.literal(block = "nearest"))
        ,
        unmount = el =>
          value.button.classList.remove("open")
          // the focus would be lost with the card
          if el.ref.contains(dom.document.activeElement) then value.button.focus()
        ,
      ),
      windowEvents(_.onKeyDown).filter(_.key == "Escape") --> (_ => close()),
      div(
        cls := "card-head",
        h2(idAttr := titleId, value.name),
        button(typ := "button", title := "Keyboard: Esc", "Close", onClick --> (_ => close())),
      ),
      NumberParts.columns(number),
      NumberParts.sum(number.signal),
      NumberParts.decimal(
        number,
        child.maybe <-- number.signal.map(n => Option.when(n.canShorten)(n.showAll)).distinct.map(_.map: all =>
          button(
            typ := "button",
            if all then s"Show the last ${Playground.Short} trits" else s"Show all ${value.trits.length} trits",
            onClick --> (_ => number.update(_.copy(showAll = !all))),
          )),
      ),
      // the last modifier, so that the card has its new width by then
      inContext: el =>
        EventStream.merge(number.signal.map(_.shown.length).distinct.changes.mapToUnit, windowEvents(_.onResize).mapToUnit) -->
          (_ => moveTo(el.ref)),
    )
