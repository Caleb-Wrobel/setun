package setun.web

import com.raquo.laminar.api.L.*

/** A section of the page that closes to its heading. Closing only hides the
  * contents, so typed text stays.
  */
object Fold:
  /** @param attention what a closed section needs to say, if anything */
  def apply(
      panel: Panel,
      settings: Var[Settings],
      title: String,
      role: Option[Role] = None,
      attention: Signal[Option[String]] = Val(None),
  )(contents: Modifier[HtmlElement]*): HtmlElement =
    val closed = settings.signal.map(_.closed(panel)).distinct
    val body = s"${panel.id}-contents"
    sectionTag(
      cls("closed") <-- closed,
      h2(
        Role.color(role),
        button(
          typ := "button",
          cls := "fold",
          aria.expanded <-- closed.map(!_),
          aria.controls := body,
          span(cls := "arrow", aria.hidden := true, child.text <-- closed.map(if _ then "▸" else "▾")),
          title,
          onClick --> (_ => settings.update(_.toggle(panel))),
        ),
        child.maybe <-- closed.combineWith(attention).distinct.map: (closed, message) =>
          message.filter(_ => closed).map(m => span(cls := "attention", m)),
      ),
      div(idAttr := body, hidden <-- closed, contents),
    )
