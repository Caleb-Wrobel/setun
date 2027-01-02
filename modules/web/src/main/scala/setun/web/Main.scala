package setun.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom

object Main:
  def main(args: Array[String]): Unit =
    // not renderOnDomContentLoaded: index.html adds the code to a page that may be complete by now
    render(dom.document.getElementById("app"), page())

  def page(): HtmlElement =
    val workspace = Var(Address.open(Drafts.load()))
    val settings = Var(Settings.load())
    val session = workspace.zoomLazy(_.session)((w, s) => w.copy(session = s))
    val picked = Var(Option.empty[Picked])
    mainTag(
      windowEvents(_.onKeyDown) --> (e => Controls.onKey(e, session)),
      // another link opened in the same tab doesn't load the page again
      windowEvents(_.onHashChange) --> (_ => workspace.update(Address.open)),
      // only when a text changes: a run that plays changes the workspace many times a second
      workspace.signal.distinctBy(w => (w.sample, w.drafts)).changes --> { w =>
        Drafts.save(w)
        Address.check(w)
      },
      settings.signal.changes --> Settings.save,
      headerTag(
        h1("Setun-70"),
        p("A balanced ternary computer from 1970, emulated in your browser."),
        ThemeSwitch(settings),
      ),
      Controls(workspace, session),
      div(
        cls := "panels",
        div(Editor(workspace, settings), BranchPanel(session, settings)),
        MachinePanel(session, settings, picked.writer.contramapSome),
      ),
      NumberCard(picked, session.signal),
      footerTag(a(href := "https://github.com/Caleb-Wrobel/setun", "Source on GitHub")),
    )
