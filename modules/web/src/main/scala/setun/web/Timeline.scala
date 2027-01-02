package setun.web

import com.raquo.laminar.api.L.*

/** Plays the run in either direction, and goes straight to any step in it. */
object Timeline:
  def apply(workspace: Var[Workspace], session: Var[Session]): HtmlElement =
    val now = session.signal
    val speed = workspace.signal.map(_.speed).distinct
    val ticks = now.map(_.moving).distinct.combineWith(speed).map: (moving, speed) =>
      if moving.isEmpty then EventStream.empty
      // a periodic stream starts with an event at once; the first step comes a tick later
      else EventStream.periodic(speed.millisPerTick).drop(1).mapTo(speed.stepsPerTick)

    def playButton(direction: Direction, key: String, name: Session => String) =
      button(
        typ := "button",
        cls := "play",
        title := s"Keyboard: $key",
        disabled <-- now.map(!_.canPlay(direction)),
        child.text <-- now.map(s => if s.playing.contains(direction) then "Pause" else name(s)),
        onClick --> (_ => session.update(_.toggle(direction))),
      )

    div(
      cls := "timeline",
      ticks.flatMapSwitch(identity) --> (steps => session.update(_.tick(steps))),
      div(
        cls := "buttons",
        playButton(Direction.Backward, "B", _ => "◀ Play back"),
        playButton(Direction.Forward, "P", s => if s.hasMore(Direction.Forward) || !s.canGoBack then "Play ▶" else "Replay ▶"),
        label(
          cls := "pick",
          span("Speed"),
          select(
            Speed.values.toList.map: s =>
              option(value := s.ordinal.toString, if s.stepsPerSecond == 1 then "1 step/s" else s"${s.stepsPerSecond} steps/s"),
            value <-- speed.map(_.ordinal.toString),
            onChange.mapToValue --> (v => workspace.update(_.copy(speed = Speed.fromOrdinal(v.toInt)))),
          ),
        ),
      ),
      input(
        typ := "range",
        aria.label := "Step in the run",
        minAttr := "0",
        // before the value, which the browser would otherwise cut off at the old end
        maxAttr <-- now.map(_.history.last.toString),
        value <-- now.map(_.history.position.toString),
        disabled <-- now.map(_.history.last == 0),
        onInput.mapToValue --> (n => session.update(_.goTo(n.toInt))),
      ),
      span(cls := "length", child.text <-- now.map(s => s"${s.history.position} of ${s.history.last}")),
    )
