package setun.web

import org.scalajs.dom

/** The sections of the page that can be closed. */
enum Panel(val id: String):
  case Editor extends Panel("editor")
  case Branches extends Panel("branches")
  case Memory extends Panel("memory")
  case Stack extends Panel("stack")
  case Registers extends Panel("registers")
  case Io extends Panel("io")
  case Pages extends Panel("pages")
  case Listing extends Panel("listing")

enum Theme(val id: String, val name: String):
  case Light extends Theme("light", "Light")
  case Night extends Theme("night", "Night")
  case Device extends Theme("device", "Device")

/** How someone likes the page to look. Unlike the workspace, it has nothing
  * to do with the program or its run.
  */
final case class Settings(theme: Theme = Theme.Device, closed: Set[Panel] = Set.empty):
  def toggle(p: Panel): Settings = copy(closed = if closed(p) then closed - p else closed + p)

object Settings:
  // index.html reads the theme too, before the page is drawn
  private val ThemeKey = "setun.theme"
  private val ClosedKey = "setun.closed"

  /** What was stored, leaving out anything this version doesn't know. */
  def read(theme: Option[String], closed: Option[String]): Settings =
    val ids = closed.fold(Set.empty[String])(_.split(' ').toSet)
    Settings(
      Theme.values.find(t => theme.contains(t.id)).getOrElse(Theme.Device),
      Panel.values.filter(p => ids(p.id)).toSet,
    )

  /** The closed panels as they are stored. */
  def closedText(s: Settings): String = s.closed.map(_.id).mkString(" ")

  def load(): Settings = read(Storage.read(ThemeKey), Storage.read(ClosedKey))

  def save(s: Settings): Unit =
    Storage.write(ThemeKey, Some(s.theme.id))
    Storage.write(ClosedKey, Some(closedText(s)))

  /** `style.css` picks the colors by this attribute. */
  def show(theme: Theme): Unit =
    dom.document.documentElement.setAttribute("data-theme", theme.id)
