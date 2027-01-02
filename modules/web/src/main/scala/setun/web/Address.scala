package setun.web

import com.raquo.laminar.api.L.Var
import org.scalajs.dom
import scala.util.Try

/** The browser's address bar. It holds a share link for as long as the page
  * shows the program in it, so that a reload, a bookmark or a copied address
  * never brings up something else.
  */
object Address:
  /** Open the program the address has, if it has one. */
  def open(w: Workspace): Workspace =
    val hash = dom.window.location.hash
    if !ShareLink.isLink(hash) then w
    else ShareLink.read(hash).fold(w.copy(notice = Some(Notice.DamagedLink)))(Drafts.receive(w, _))

  /** Take the link away once the text is no longer the one in it. */
  def check(w: Workspace): Unit =
    val hash = dom.window.location.hash
    if ShareLink.isLink(hash) && !ShareLink.read(hash).contains(w.text) then
      replace(dom.window.location.pathname + dom.window.location.search)

  /** Put a link to the text in the address bar and on the clipboard. A browser
    * can refuse the clipboard, and then the address bar still has it.
    */
  def share(workspace: Var[Workspace]): Unit =
    val text = workspace.now().text
    replace(ShareLink.hash(text))
    def tell(notice: Notice): Unit =
      // the text may have changed while the browser asked for permission
      workspace.update(w => if w.text == text then w.copy(notice = Some(notice)) else w)
    Try(dom.window.navigator.clipboard.writeText(dom.window.location.href)).fold(
      _ => tell(Notice.LinkInAddress),
      _.`then`[Unit](_ => tell(Notice.LinkCopied), _ => tell(Notice.LinkInAddress)),
    )

  private def replace(url: String): Unit =
    Try(dom.window.history.replaceState(null, "", url))
