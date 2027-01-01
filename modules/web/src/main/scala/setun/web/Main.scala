package setun.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom

object Main:
  def main(args: Array[String]): Unit =
    renderOnDomContentLoaded(dom.document.getElementById("app"), page())

  def page(): HtmlElement =
    val workspace = Var(Drafts.load())
    val session = workspace.zoomLazy(_.session)((w, s) => w.copy(session = s))
    val now = session.signal
    mainTag(
      windowEvents(_.onKeyDown) --> (e => Controls.onKey(e, session)),
      workspace.signal.changes --> Drafts.save,
      headerTag(
        h1("Setun-70"),
        p("A balanced ternary computer from 1970, emulated in your browser."),
      ),
      Controls(workspace, session),
      div(
        cls := "panels",
        div(Editor(workspace), ProgramPanel(now), BranchPanel(session)),
        StatePanel(now),
        MemoryPanel(now),
      ),
      footerTag(a(href := "https://github.com/Caleb-Wrobel/setun", "Source on GitHub")),
    )
