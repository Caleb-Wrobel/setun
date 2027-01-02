package setun.web

import setun.machine.asm.SourceError

/** The program being worked on: its text in the editor, and the last version
  * of it that was assembled, which is what the machine runs.
  *
  * @param drafts   the text of every sample that was changed, by sample id
  * @param errors   mistakes in the text, shown from a failed attempt to
  *                 assemble it until they are fixed
  * @param speed    how fast runs play, whichever program it is
  */
final case class Workspace(
    sample: Sample,
    drafts: Map[String, String],
    session: Session,
    errors: List[SourceError],
    speed: Speed = Speed.Normal,
):
  def text: String = textOf(sample)
  def isEdited(s: Sample): Boolean = drafts.contains(s.id)
  /** Whether the machine runs the text as it is now. */
  def isCurrent: Boolean = text == session.source

  private def textOf(s: Sample): String = drafts.getOrElse(s.id, s.source)

  /** Change the text. Mistakes only show up while typing if the last
    * attempt to assemble failed, so that they disappear as they are fixed.
    */
  def edit(text: String): Workspace =
    val changed =
      if text == sample.source then drafts - sample.id else drafts.updated(sample.id, text)
    val remaining = if errors.isEmpty then Nil else Session.load(text).left.getOrElse(Nil)
    copy(drafts = changed, errors = remaining)

  /** Load the text into a fresh machine. With mistakes in it, the machine
    * keeps what it has.
    */
  def assemble: Workspace = Session.load(text) match
    case Right(loaded) => copy(session = loaded, errors = Nil)
    case Left(found)   => copy(errors = found)

  /** Go to another program, as it was left. If that has mistakes in it, the
    * machine gets the original version.
    */
  def choose(id: String): Workspace =
    Sample.all.find(_.id == id).fold(this)(s => copy(sample = s, session = s.session).assemble)

  /** Throw away the changes to this sample. */
  def restore: Workspace = copy(drafts = drafts - sample.id).assemble

object Workspace:
  def open(id: String, drafts: Map[String, String]): Workspace =
    val first = Sample.arithmetic
    Workspace(first, drafts, first.session, Nil).choose(if Sample.all.exists(_.id == id) then id else first.id)
