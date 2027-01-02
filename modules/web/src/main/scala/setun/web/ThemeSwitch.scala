package setun.web

import com.raquo.laminar.api.L.*

/** Light, night, or whatever the device uses. These are buttons and not radio
  * buttons, which would take the arrow keys away from stepping.
  */
object ThemeSwitch:
  def apply(settings: Var[Settings]): HtmlElement =
    val theme = settings.signal.map(_.theme).distinct
    div(
      cls := "themes",
      role := "group",
      aria.label := "Colors",
      theme --> Settings.show,
      Theme.values.toList.map: t =>
        button(
          typ := "button",
          aria.pressed <-- theme.map(now => if now == t then "true" else "false"),
          t.name,
          onClick --> (_ => settings.update(_.copy(theme = t))),
        ),
    )
