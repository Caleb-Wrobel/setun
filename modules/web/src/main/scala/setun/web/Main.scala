package setun.web

import com.raquo.laminar.api.L.*
import org.scalajs.dom
import setun.machine.MachineState

object Main:
  def main(args: Array[String]): Unit =
    renderOnDomContentLoaded(dom.document.getElementById("app"), page(Sample.result))

  def page(m: MachineState): HtmlElement =
    mainTag(
      h1("Setun-70"),
      p("A balanced ternary computer from 1970, emulated in your browser."),
      sectionTag(
        h2("Program"),
        ol(
          cls := "program",
          Sample.source.zip(Sample.code).map: (text, tryte) =>
            li(span(text), code(tryte.toString)),
        ),
      ),
      sectionTag(
        h2("Top of the stack"),
        m.fault match
          case Some(f) => p(cls := "fault", s"The machine stopped: $f")
          case None =>
            m.operands.headOption.fold(p("The stack is empty.")): w =>
              div(
                cls := "result",
                strong(w.toLong.toString),
                code(w.trytes.toList.mkString(" ")),
              ),
      ),
      footerTag(
        a(href := "https://github.com/Caleb-Wrobel/setun", "Source on GitHub"),
      ),
    )
