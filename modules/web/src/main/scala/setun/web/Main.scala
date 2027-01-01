package setun.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom

object Main:
  def main(args: Array[String]): Unit =
    renderOnDomContentLoaded(dom.document.getElementById("app"), page())

  def page(): HtmlElement =
    val session = Var(Session.start(Sample.arithmetic))
    val now = session.signal
    mainTag(
      windowEvents(_.onKeyDown) --> (e => Controls.onKey(e, session)),
      headerTag(
        h1("Setun-70"),
        p("A balanced ternary computer from 1970, emulated in your browser."),
      ),
      Controls(session),
      div(
        cls := "panels",
        div(ProgramPanel(now), BranchPanel(session)),
        StatePanel(now),
        MemoryPanel(now),
      ),
      footerTag(a(href := "https://github.com/Caleb-Wrobel/setun", "Source on GitHub")),
    )
