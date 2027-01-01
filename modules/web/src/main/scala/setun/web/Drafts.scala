package setun.web

import org.scalajs.dom
import scala.util.Try

/** Keeps the texts in the browser's local storage, so that they survive a
  * reload. A browser can refuse to store anything; the page then works
  * without it.
  */
object Drafts:
  private val Chosen = "setun.chosen"
  private def key(s: Sample) = s"setun.draft.${s.id}"

  def load(): Workspace =
    def read(key: String) = Try(Option(dom.window.localStorage.getItem(key))).toOption.flatten
    val drafts = for s <- Sample.all; text <- read(key(s)) yield s.id -> text
    Workspace.open(read(Chosen).getOrElse(""), drafts.toMap)

  def save(w: Workspace): Unit =
    Try:
      val storage = dom.window.localStorage
      storage.setItem(Chosen, w.sample.id)
      w.drafts.get(w.sample.id) match
        case Some(text) => storage.setItem(key(w.sample), text)
        case None       => storage.removeItem(key(w.sample))
