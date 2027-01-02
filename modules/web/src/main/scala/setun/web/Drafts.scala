package setun.web

/** Keeps the texts in the browser's local storage, so that they survive a
  * reload.
  */
object Drafts:
  private val Chosen = "setun.chosen"
  private val Shared = "setun.shared"
  private def key(s: Sample) = s"setun.draft.${s.id}"

  def load(): Workspace =
    val shared = Storage.read(Shared).map(Sample.shared)
    val drafts = for s <- Sample.all ++ shared; text <- Storage.read(key(s)) yield s.id -> text
    Workspace.open(Storage.read(Chosen).getOrElse(""), drafts.toMap, shared)

  /** Open a program from a link, with the changes made to it before. */
  def receive(w: Workspace, text: String): Workspace =
    w.receive(text, Storage.read(key(Sample.shared(text))))

  def save(w: Workspace): Unit =
    Storage.write(Chosen, Some(w.sample.id))
    Storage.write(Shared, w.shared.map(_.source))
    Storage.write(key(w.sample), w.drafts.get(w.sample.id))
