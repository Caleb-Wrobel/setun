package setun.machine

/** Where a branch left its parent: `parent` is an index into
  * `Branches.all`, `at` the last entry the two have in common.
  */
final case class Split(parent: Int, at: Int)

/** One run among several. Its history reaches all the way back to the
  * boot state, including the part it has in common with its parent.
  * `edits` are its first entries after the split, one entry each.
  */
final case class Branch(history: History, split: Option[Split], edits: Vector[Edit]):
  /** True until the branch takes its first step of its own. */
  def onlyEdits: Boolean = split.exists: s =>
    history.position == history.last && history.last == s.at + edits.length

/** A tree of runs that all start from the same boot state. The first is
  * the original run; each of the others split off from an earlier one
  * when something was edited.
  *
  * Nothing is copied when a branch starts. A `History` is immutable, so
  * the old and the new one can hold the very same past states, and
  * stepping in one can't be seen from the other.
  */
final case class Branches private (all: Vector[Branch], selected: Int):
  def current: Branch = all(selected)
  def history: History = current.history

  def select(branch: Int): Branches =
    require(all.isDefinedAt(branch), s"no branch $branch")
    copy(selected = branch)

  def forward: Branches = move(history.forward)
  def back: Branches = move(history.back)
  def goTo(n: Int): Branches = move(history.goTo(n))

  /** Change the machine where it stands and carry on in a new branch, so
    * that the run so far stays as it was. Several edits in a row belong to
    * one branch: it only counts as a run of its own once it has stepped.
    */
  def edit(change: Edit): Either[Fault, Branches] =
    change.applyTo(history.current).map: changed =>
      val edited = history.edited(_ => changed)
      if current.onlyEdits then replaceCurrent(current.copy(edited, edits = current.edits :+ change))
      else
        val split = Split(owner(history.position), history.position)
        Branches(all :+ Branch(edited, Some(split), Vector(change)), selected = all.length)

  /** The edit that led to entry `n` of the current run, if it wasn't a step. */
  def editAt(n: Int): Option[Edit] =
    val branch = all(owner(n))
    branch.split.flatMap(s => branch.edits.lift(n - s.at - 1))

  /** The branch that entry `n` of the current run was recorded in: the
    * current one, or an ancestor if `n` lies before the split.
    */
  private def owner(n: Int): Int =
    def search(branch: Int): Int = all(branch).split match
      case Some(Split(parent, at)) if n <= at => search(parent)
      case _                                  => branch
    search(selected)

  private def move(history: History): Branches = replaceCurrent(current.copy(history = history))

  private def replaceCurrent(branch: Branch): Branches = copy(all = all.updated(selected, branch))

object Branches:
  def start(boot: MachineState, interval: Int = History.DefaultInterval): Branches =
    Branches(Vector(Branch(History.start(boot, interval), None, Vector.empty)), selected = 0)
