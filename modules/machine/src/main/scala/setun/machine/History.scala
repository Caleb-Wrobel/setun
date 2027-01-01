package setun.machine

import scala.collection.immutable.TreeMap

/** A run of the machine that can be walked in both directions, as far
  * back as it goes.
  *
  * `position` counts entries from the boot state at 0. An entry is either
  * one `Machine.step` or one change made from outside (`edited`), so going
  * back undoes either. Only every `interval`-th state is kept;
  * the ones between are recomputed from the checkpoint before them,
  * which is exact because `step` is pure. The state after an outside
  * change can't be recomputed, so it always becomes a checkpoint itself.
  */
final class History private (
    checkpoints: TreeMap[Int, MachineState],
    interval: Int,
    /** Where we are, between 0 and `last`. */
    val position: Int,
    /** The furthest entry recorded so far; going back doesn't shorten it. */
    val last: Int,
    /** The machine at `position`. */
    val current: MachineState,
):
  def canGoBack: Boolean = position > 0

  /** False once the machine has faulted, which stops it for good. */
  def canGoForward: Boolean = position < last || current.fault.isEmpty

  /** One entry on: along the recorded run, or a new step at its end. */
  def forward: History =
    if position < last then
      at(position + 1, checkpoints.getOrElse(position + 1, Machine.step(current)))
    else if current.fault.isDefined then this
    else record(Machine.step(current), keep = (position + 1) % interval == 0)

  def back: History = if canGoBack then goTo(position - 1) else this

  /** The state just before `current`, or None at the start. */
  def previous: Option[MachineState] = Option.when(canGoBack)(stateAt(position - 1))

  /** Go to entry `n`, running the machine on if it isn't recorded yet.
    * Stops early at a fault; a negative `n` means the start.
    */
  def goTo(n: Int): History =
    if n <= last then
      val target = math.max(n, 0)
      at(target, stateAt(target))
    else
      var h = at(last, stateAt(last))
      while h.position < n && h.canGoForward do h = h.forward
      h

  /** Record a change made from outside the machine, such as channel
    * input, as the next entry. The result leaves out anything recorded
    * past `position`, since it followed from the unchanged state; `Branches`
    * keeps this history next to the new one.
    */
  def edited(change: MachineState => MachineState): History =
    History(checkpoints.rangeTo(position), interval, position, position, current)
      .record(change(current), keep = true)

  /** How many states are held in memory. */
  def checkpointCount: Int = checkpoints.size

  private def stateAt(n: Int): MachineState =
    if n == position then current
    else
      val (from, state) = checkpoints.rangeTo(n).last
      Machine.run(state, n - from)

  private def at(n: Int, state: MachineState): History =
    History(checkpoints, interval, n, last, state)

  private def record(next: MachineState, keep: Boolean): History =
    val n = position + 1
    History(if keep then checkpoints.updated(n, next) else checkpoints, interval, n, n, next)

object History:
  /** Steps between checkpoints: few enough that recomputing them feels
    * instant, many enough that a million steps fit in memory.
    */
  val DefaultInterval = 256

  def start(boot: MachineState, interval: Int = DefaultInterval): History =
    require(interval > 0, "the checkpoint interval must be positive")
    History(TreeMap(0 -> boot), interval, 0, 0, boot)
