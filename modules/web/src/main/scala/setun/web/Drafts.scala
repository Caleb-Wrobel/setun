package setun.web

/** Keeps the texts in the browser's local storage, so that they survive a
  * reload.
  */
object Drafts:
  private val Chosen = "setun.chosen"
  private def key(s: Sample) = s"setun.draft.${s.id}"

  def load(): Workspace =
    val drafts = for s <- Sample.all; text <- Storage.read(key(s)) yield s.id -> text
    Workspace.open(Storage.read(Chosen).getOrElse(""), drafts.toMap)

  def save(w: Workspace): Unit =
    Storage.write(Chosen, Some(w.sample.id))
    Storage.write(key(w.sample), w.drafts.get(w.sample.id))
