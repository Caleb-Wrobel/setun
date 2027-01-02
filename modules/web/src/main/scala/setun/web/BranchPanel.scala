package setun.web

import com.raquo.laminar.api.L.*
import setun.machine.*

/** All runs of the sample, each drawn along the same scale of steps, and
  * the form that starts a new one.
  */
object BranchPanel:
  def apply(session: Var[Session], settings: Var[Settings]): HtmlElement =
    val branches = session.signal.map(_.branches)
    Fold(Panel.Branches, settings, "Branches")(
      ol(
        // splitting by index keeps each button, and the keyboard focus on it
        children <-- branches.map(_.all).splitByIndex: (n, _, branch) =>
          li(
            button(
              typ := "button",
              aria.pressed <-- branches.map(b => if b.selected == n then "true" else "false"),
              span(cls := "name", Show.branch(n)),
              child.maybe <-- branch.map(origin),
              child <-- branch.combineWith(branches.map(longest)).map(track),
              span(cls := "where", child.text <-- branch.map(b => s"At step ${b.history.position} of ${b.history.last}")),
              onClick --> (_ => session.update(_.select(n))),
            )
          )
      ),
      EditForm(session),
    ).amend(cls := "branches")

  /** Where a branch split off, and what was changed there. */
  private def origin(b: Branch): Option[HtmlElement] =
    b.split.map: s =>
      span(s"${b.firstEdits.map(Show.edit).mkString("; ")}, after step ${s.at} of ${Show.branch(s.parent).toLowerCase}")

  private def longest(b: Branches): Int = b.all.map(_.history.last).max

  /** The run as a line: dotted where it belongs to the parent, solid from
    * the split on, with a dot at the current step.
    */
  private def track(b: Branch, longest: Int): HtmlElement =
    def percent(steps: Int): String = s"${100.0 * steps / math.max(longest, 1)}%"
    val from = b.split.fold(0)(_.at)
    span(
      cls := "track",
      aria.hidden := true,
      span(cls := "past", width := percent(from)),
      span(cls := "run", left := percent(from), width := percent(b.history.last - from)),
      span(cls := "here", left := percent(b.history.position)),
    )
