package setun.web

import com.raquo.laminar.api.L.*

/** The program's text. The text area lies over a copy of its lines, which
  * carries what a text area can't show: line numbers, the line that runs
  * next, and mistakes beside the lines that have them.
  */
object Editor:
  private val Syntax = "https://github.com/Caleb-Wrobel/setun/blob/main/docs/assembly.md"

  def apply(workspace: Var[Workspace]): HtmlElement =
    val now = workspace.signal
    def assemble(): Unit = workspace.update(_.assemble)
    sectionTag(
      cls := "editor",
      h2("Program"),
      p(cls := "about", child.text <-- now.map(_.sample.about).distinct),
      div(
        cls := "text",
        div(cls := "lines", children <-- now.map(lines).distinct.map(_.map(line))),
        textArea(
          aria.label := "Program text",
          spellCheck := false,
          autoCapitalize := "off",
          htmlAttr("autocorrect", com.raquo.laminar.codecs.StringAsIsCodec) := "off",
          autoComplete := "off",
          controlled(
            value <-- now.map(_.text),
            onInput.mapToValue --> (text => workspace.update(_.edit(text))),
          ),
          onKeyDown.filter(e => e.key == "Enter" && (e.ctrlKey || e.metaKey)).preventDefault --> (_ => assemble()),
        ),
      ),
      div(
        cls := "buttons",
        button(
          typ := "button",
          "Assemble",
          title := "Keyboard, while typing: Ctrl+Enter or ⌘+Enter",
          cls("primary") <-- now.map(!_.isCurrent),
          disabled <-- now.map(_.isCurrent),
          onClick --> (_ => assemble()),
        ),
        child.maybe <-- now.map(w => w.sample != Sample.own && w.isEdited(w.sample)).distinct.map:
          Option.when(_)(button(typ := "button", "Undo my changes", onClick --> (_ => workspace.update(_.restore)))),
        a(href := Syntax, "How to write programs"),
      ),
      div(
        aria.live := "polite",
        ul(
          cls := "mistakes",
          children <-- now.map(_.errors).distinct.map(_.map(e => li(s"Line ${e.line}: ${e.message}"))),
        ),
        p(cls := "note", child.text <-- now.map(note).distinct),
      ),
    )

  private def note(w: Workspace): String =
    if w.errors.nonEmpty then "Fix this, then assemble again."
    else if !w.isCurrent then "The machine still has the version from before your changes."
    else ""

  private final case class Line(number: Int, text: String, next: Boolean, mistakes: List[String])

  private def lines(w: Workspace): List[Line] =
    val next = if w.isCurrent then w.session.line else None
    w.text.split("\n", -1).toList.zipWithIndex.map: (text, i) =>
      val number = i + 1
      Line(number, text, next.contains(number), w.errors.filter(_.line == number).map(_.message))

  private def line(l: Line): HtmlElement =
    div(
      cls := "line",
      cls("next") := l.next,
      cls("wrong") := l.mistakes.nonEmpty,
      span(cls := "mark", if l.next then span(aria.label := s"next, line ${l.number}", role := "img", "▶") else emptyNode),
      span(cls := "line-number", aria.hidden := true, l.number.toString),
      span(cls := "copy", aria.hidden := true, l.text),
      l.mistakes.map(m => span(cls := "mistake", aria.hidden := true, m)),
    )
