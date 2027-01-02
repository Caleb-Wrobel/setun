package setun.web

import com.raquo.laminar.api.L.*
import setun.core.*
import setun.machine.*

/** The devices on the three I/O channels: a place to type input for each,
  * and what the program has written to it.
  */
object IoPanel:
  /** How much of a channel's output is on the page; it has no limit itself. */
  private val ShownWords = 4
  private val ShownCharacters = 500

  /** The tape rows for typed text, or what is wrong with it. */
  def read(text: String): Either[String, List[Int]] =
    val symbols = text.toList.map(c => Symbols.tryte(c).toRight(c))
    symbols.collectFirst { case Left(c) => c } match
      case Some(c)              => Left(s"The machine has no symbol for “$c”.")
      case None if text.isEmpty => Left("Type something to send first.")
      case None                 => Right(symbols.collect { case Right(t) => TapeRow.fromTryte(t) })

  /** Send typed text to a channel, or say in words why it can't be sent. */
  def submit(s: Session, channel: Trit, text: String): Either[String, Session] =
    read(text).flatMap(rows => s.send(channel, rows).left.map(EditForm.refusal(s, _)))

  /** Written words as text, if all of them are symbols. */
  def text(words: Seq[Word]): Option[String] =
    val symbols = words.map(symbol)
    Option.when(words.nonEmpty && symbols.forall(Symbols.name(_).isDefined)):
      // a new line comes with a carriage return, which would show as a second one
      symbols.flatMap(Symbols.character).filter(_ != '\r').mkString

  /** A word carries its symbol in t, which is also where `CG` puts one. */
  private def symbol(w: Word): Tryte = w.trytes._1

  def apply(session: Var[Session], settings: Var[Settings]): HtmlElement =
    val waiting = session.signal.map(_.waitingFor.map(i => s"Channel ${Show.device(i)} is waiting for input"))
    Fold(Panel.Io, settings, "Input and output", attention = waiting)(
      p(
        cls := "about",
        "Type input before the program reads it, or while it waits. It is part of the run, so going back and replaying ",
        "repeat it. Input sent at an earlier step starts a branch.",
      ),
      div(cls := "channels", List(Trit.N, Trit.Z, Trit.P).map(channel(session, _))),
    ).amend(cls := "io")

  private def channel(session: Var[Session], i: Trit): HtmlElement =
    val now = session.signal
    val typed = Var("")
    val problem = Var("")
    val name = s"Channel ${Show.device(i)}"
    div(
      cls := "channel",
      cls("waiting") <-- now.map(_.waitingFor.contains(i)),
      h3(name),
      form(
        input(
          typ := "text",
          aria.label := s"Input for channel ${Show.device(i)}",
          placeholder := "Input",
          autoComplete := "off",
          spellCheck := false,
          controlled(value <-- typed, onInput.mapToValue --> typed),
        ),
        button(typ := "submit", "Send"),
        onSubmit.preventDefault --> { _ =>
          submit(session.now(), i, typed.now()) match
            case Left(message) => problem.set(message)
            case Right(sent) =>
              problem.set("")
              typed.set("")
              session.set(sent)
        },
      ),
      child.maybe <-- problem.signal.map(m => Option.when(m.nonEmpty)(p(cls := "problem", role := "alert", m))),
      child <-- now.map(s => pending(s.machine.channels(i).input)),
      child <-- now.map(s => written(s.machine.channels(i).output, s.changes.in(_.channels(i).output))),
    )

  private def pending(rows: List[Int]): HtmlElement =
    if rows.isEmpty then p(cls := "empty", "No input waiting.")
    else
      val text = rows.take(ShownCharacters).map(row => Show.symbol(TapeRow.toTryte(row))).mkString
      p("Not read yet: ", code(cls := "symbols", text))

  private def written(words: Vector[Word], changed: Boolean): HtmlElement =
    if words.isEmpty then p(cls := "empty", "Nothing written.")
    else
      val first = math.max(words.length - ShownWords, 0)
      div(
        cls := "state",
        text(words.takeRight(ShownCharacters)).map(t => pre(cls := "symbols", t)),
        table(
          caption(if first == 0 then "Written" else s"Written: the last $ShownWords of ${words.length} words"),
          tbody(
            words.zipWithIndex.drop(first).map: (w, n) =>
              val isNew = changed && n == words.length - 1
              Parts.row(isNew, Symbols.name(symbol(w)).getOrElse(""), Show.word(w), Parts.trits(w))
          ),
        ),
      )
