package setun.web

import setun.core.{Trit, Tryte}
import setun.machine.*
import setun.machine.asm.{SourceError, TextAssembler, TextProgram}

/** An assembled program and its runs: the original one and any branches.
  * `source` is the text it was assembled from, and `playing` the way the run
  * is moving by itself, if it is. Any move made by hand pauses it.
  */
final case class Session(
    source: String,
    program: TextProgram,
    branches: Branches,
    playing: Option[Direction] = None,
):
  /** The run being looked at. */
  def history: History = branches.history
  def machine: MachineState = history.current
  def finished: Boolean = machine.fault.isEmpty && (machine.cPage, machine.cOffset) == program.end
  /** The line of `source` that holds the next instruction. */
  def line: Option[Int] = program.lineAt(machine.cPage, machine.cOffset)
  def canGoBack: Boolean = history.canGoBack
  /** What was recorded can always be walked again, also where a change was
    * made by hand after the program had finished.
    */
  def canGoForward: Boolean =
    !atLast || (history.canGoForward && !finished && waitingFor.isEmpty)
  private def atLast: Boolean = history.position == history.last

  /** The channel that has to get input before the run can go on. */
  def waitingFor: Option[Trit] =
    if atLast && !finished then Machine.waitingFor(machine) else None

  def forward: Session = if canGoForward then moved(branches.forward) else pause
  def back: Session = moved(branches.back)
  def reset: Session = goTo(0)

  /** Go straight to a step that has already run, or to the nearest one. */
  def goTo(step: Int): Session = moved(branches.goTo(math.min(step, history.last)))

  /** Go to another branch, which is still where it was left. */
  def select(branch: Int): Session = moved(branches.select(branch))

  /** Change the machine by hand, which starts a new branch. */
  def edit(change: Edit): Either[Fault, Session] =
    branches.edit(change).map(moved)

  /** Queue rows of input on a channel. A program can get input while it runs,
    * so unlike other changes this doesn't pause a run that plays forward.
    */
  def send(channel: Trit, rows: List[Int]): Either[Fault, Session] =
    edit(Edit.AddInput(channel, rows)).map(_.copy(playing = playing.filter(_ == Direction.Forward)))

  /** Run until the program finishes, faults, waits for input, or has taken `limit` more steps. */
  def toEnd(limit: Int = 100_000): Session =
    var s = this
    var left = limit
    while left > 0 && s.canGoForward do
      s = s.forward
      left -= 1
    s

  /** Whether there is more to play, now or once the input has come. */
  def hasMore(direction: Direction): Boolean = direction match
    case Direction.Forward  => canGoForward || waitingFor.isDefined
    case Direction.Backward => canGoBack

  /** Playing forward from the end starts over, so only a run without any
    * steps can't be played.
    */
  def canPlay(direction: Direction): Boolean = direction match
    case Direction.Forward  => hasMore(direction) || canGoBack
    case Direction.Backward => canGoBack

  /** Start playing, or pause if the run already plays this way. */
  def toggle(direction: Direction): Session =
    if playing.contains(direction) || !canPlay(direction) then pause
    else
      val start = if !hasMore(direction) then reset else this
      start.copy(playing = Some(direction))

  def pause: Session = copy(playing = None)

  /** Which way the run is moving now: not at all while it waits for input,
    * though it keeps playing and carries on by itself when some arrives.
    */
  def moving: Option[Direction] =
    playing.filter(d => d == Direction.Backward || waitingFor.isEmpty)

  /** Play `steps` steps on, and pause where there is nothing further. */
  def tick(steps: Int): Session = playing match
    case None => this
    case Some(direction) =>
      val next = direction match
        case Direction.Forward  => toEnd(limit = steps)
        case Direction.Backward => goTo(history.position - steps)
      if next.hasMore(direction) then next.copy(playing = playing) else next

  private def moved(to: Branches): Session = copy(branches = to, playing = None)

  def changes: Changes = Changes(history.previous.getOrElse(machine), machine)

object Session:
  def load(source: String): Either[List[SourceError], Session] =
    TextAssembler.assemble(source).map(p => Session(source, p, Branches.start(p.boot)))

/** What one step changed, for highlighting. */
final case class Changes(before: MachineState, after: MachineState):
  def in[A](part: MachineState => A): Boolean = part(before) != part(after)

  /** In-page addresses on `page` whose contents changed. */
  def cells(page: Int): Set[Int] =
    val old = Changes.contents(before, page)
    val now = Changes.contents(after, page)
    if old eq now then Set.empty
    else now.indices.filter(i => old(i) != now(i)).map(_ + Memory.MinAddr).toSet

  def pages: Set[Int] = (-13 to 13).filter(cells(_).nonEmpty).toSet

  /** Positions in `operands` that hold a new or different word. Counted
    * from the bottom, so a push doesn't mark everything below it.
    */
  def operands: Set[Int] =
    val old = before.operands.reverse
    val now = after.operands.reverse
    now.indices.filter(i => !old.lift(i).contains(now(i))).map(now.length - 1 - _).toSet

object Changes:
  def contents(m: MachineState, page: Int): Vector[Tryte] =
    m.memory.pages.getOrElse(page, Memory.BlankPage)
