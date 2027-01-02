package setun.web

import com.raquo.laminar.api.L.*

/** The program's text. The text area lies over a copy of its lines, which
  * carries what a text area can't show: colors, line numbers, the line that runs
  * next, and mistakes beside the lines that have them.
  */
object Editor:
  private val Syntax = "https://github.com/Caleb-Wrobel/setun/blob/main/docs/assembly.md"

  def apply(workspace: Var[Workspace], settings: Var[Settings]): HtmlElement =
    val now = workspace.signal
    def assemble(): Unit = workspace.update(_.assemble)
    Fold(Panel.Editor, settings, "Program", Some(Role.Program), now.map(attention))(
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
        button(
          typ := "button",
          "Copy link",
          title := "A link that opens this page with the program in it",
          onClick --> (_ => Address.share(workspace)),
        ),
        a(href := Syntax, "How to write programs"),
      ),
      div(
        aria.live := "polite",
        ul(
          cls := "mistakes",
          children <-- now.map(_.errors).distinct.map(_.map(e => li(s"Line ${e.line}: ${e.message}"))),
        ),
        child.maybe <-- now.map(_.notice).distinct.map(_.map(n => p(cls := "notice", n.text))),
        p(cls := "note", child.text <-- now.map(note).distinct),
      ),
    ).amend(cls := "editor")

  private def attention(w: Workspace): Option[String] =
    if w.errors.nonEmpty then Some(if w.errors.length == 1 then "1 mistake" else s"${w.errors.length} mistakes")
    else Option.when(!w.isCurrent)("Not assembled")

  private def note(w: Workspace): String =
    if w.errors.nonEmpty then "Fix this, then assemble again. Until then, the machine keeps the last program."
    else if !w.isCurrent then "The machine still has the version from before your changes."
    else ""

  private final case class Line(
      number: Int,
      text: List[Piece],
      next: Boolean,
      mistakes: List[String],
  )

  /** A stretch of a line in one color, named by its CSS class. */
  private[web] final case class Piece(text: String, style: String)

  private val Word = "[A-Za-z_][A-Za-z0-9_]*".r

  /** Splits a line into comment, labels and everything else. The pieces put
    * together are always the line itself, or the colors would slip out from
    * under the text area.
    */
  private[web] def pieces(line: String, labels: Map[String, Role]): List[Piece] =
    val (code, comment) = line.span(_ != ';')
    val found = Word.findAllMatchIn(code).flatMap(m => labels.get(m.matched).map(m -> _)).toList
    val starts = 0 :: found.map(_._1.end)
    val colored = starts.zip(found).flatMap: (from, label) =>
      val (m, role) = label
      List(Piece(code.slice(from, m.start), ""), Piece(m.matched, s"is-${role.name}"))
    (colored ++ List(Piece(code.drop(starts.last), ""), Piece(comment, "comment"))).filter(_.text.nonEmpty)

  private def lines(w: Workspace): List[Line] =
    val next = if w.isCurrent then w.session.line else None
    val labels = Role.ofLabels(w.session.program)
    w.text.split("\n", -1).toList.zipWithIndex.map: (text, i) =>
      val number = i + 1
      Line(number, pieces(text, labels), next.contains(number), w.errors.filter(_.line == number).map(_.message))

  private def line(l: Line): HtmlElement =
    div(
      cls := "line",
      cls("next") := l.next,
      cls("wrong") := l.mistakes.nonEmpty,
      span(cls := "mark", if l.next then span(aria.label := s"next, line ${l.number}", role := "img", "▶") else emptyNode),
      span(cls := "line-number", aria.hidden := true, l.number.toString),
      span(cls := "copy", aria.hidden := true, l.text.map(p => span(cls := p.style, p.text))),
      l.mistakes.map(m => span(cls := "mistake", aria.hidden := true, m)),
    )
