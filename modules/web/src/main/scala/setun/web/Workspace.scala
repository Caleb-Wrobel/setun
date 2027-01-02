package setun.web

import setun.machine.asm.SourceError

/** Something to tell about a link, until the program changes. */
enum Notice(val text: String):
  case LinkCopied extends Notice("Link copied. It opens this page with the program as it is now.")
  case LinkInAddress extends Notice("The link is in the address bar. Copy it from there.")
  case DamagedLink extends Notice("The link to this page is damaged, so the program in it can't be shown.")

/** The program being worked on: its text in the editor, and the last version
  * of it that was assembled, which is what the machine runs.
  *
  * @param drafts   the text of every sample that was changed, by sample id
  * @param errors   mistakes in the text, shown from a failed attempt to
  *                 assemble it until they are fixed
  * @param speed    how fast runs play, whichever program it is
  * @param shared   the program that came with a link, if there was one
  */
final case class Workspace(
    sample: Sample,
    drafts: Map[String, String],
    session: Session,
    errors: List[SourceError],
    speed: Speed = Speed.Normal,
    shared: Option[Sample] = None,
    notice: Option[Notice] = None,
):
  /** Every program there is to choose from. */
  def programs: List[Sample] = Sample.all ++ shared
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
    copy(drafts = changed, errors = remaining, notice = None)

  /** Load the text into a fresh machine. With mistakes in it, the machine
    * keeps what it has.
    */
  def assemble: Workspace = Session.load(text) match
    case Right(loaded) => copy(session = loaded, errors = Nil, notice = None)
    case Left(found)   => copy(errors = found, notice = None)

  /** Go to another program, as it was left. If that has mistakes in it, the
    * machine gets the original version. A shared program can have mistakes
    * from the start, and then the machine keeps what it has.
    */
  def choose(id: String): Workspace =
    programs.find(_.id == id).fold(this): s =>
      copy(sample = s, session = Session.load(s.source).getOrElse(session)).assemble

  /** Open a program from a link. If one of the programs here has the same
    * text, that is the one to show. Otherwise it gets a place of its own, so
    * that it never replaces anyone's work.
    *
    * @param draft the changes made to this program on an earlier visit
    */
  def receive(text: String, draft: Option[String] = None): Workspace =
    (sample :: programs).find(textOf(_) == text) match
      case Some(same) => choose(same.id)
      case None =>
        val s = Sample.shared(text)
        copy(shared = Some(s), drafts = drafts ++ draft.map(s.id -> _)).choose(s.id)

  /** Throw away the changes to this sample. */
  def restore: Workspace = copy(drafts = drafts - sample.id).assemble

object Workspace:
  def open(id: String, drafts: Map[String, String], shared: Option[Sample] = None): Workspace =
    val first = Sample.arithmetic
    val w = Workspace(first, drafts, first.session, Nil, shared = shared)
    w.choose(if w.programs.exists(_.id == id) then id else first.id)
