package setun.web

class WorkspaceSpec extends munit.FunSuite:
  private val fresh = Workspace.open("", Map.empty)

  /** Everything but the machine, whose history only equals itself. */
  private def shown(w: Workspace) = (w.sample, w.drafts, w.errors, w.session.source)

  test("text that was typed runs once it is assembled"):
    val typed = fresh.choose("own").edit("push 20\npush 22\nS+T")
    assert(!typed.isCurrent)
    assertEquals(typed.session.source, Sample.own.source)
    val run = typed.assemble
    assert(run.isCurrent)
    assertEquals(run.session.toEnd().machine.operands.map(_.toLong), List(42L))

  test("mistakes show after assembling, keep the old run, and go away when fixed"):
    val typed = fresh.edit("FOO\nBAR\nS+T")
    assertEquals(typed.errors, Nil)
    val failed = typed.assemble
    assertEquals(failed.errors.map(_.line), List(1, 2))
    assertEquals(failed.session, fresh.session)
    assertEquals(failed.edit("TDN\nBAR\nS+T").errors.map(_.line), List(2))
    val fixed = failed.edit("TDN\nTDN\nS+T")
    assertEquals(fixed.errors, Nil)
    assertEquals(fixed.edit("FOO").errors, Nil)

  test("every program keeps its own changes"):
    val both = fresh.edit("push 1").choose("loop").edit("push 2")
    assertEquals(both.choose("arithmetic").text, "push 1")
    assertEquals(both.choose("arithmetic").choose("loop").text, "push 2")
    assertEquals(both.choose("system-call").text, Sample.systemCall.source)

  test("undoing the changes brings the sample back"):
    val edited = fresh.edit("FOO").assemble
    assert(edited.isEdited(Sample.arithmetic))
    assertEquals(shown(edited.restore), shown(fresh))
    assertEquals(shown(fresh.edit("FOO").edit(Sample.arithmetic.source)), shown(fresh))

  test("drafts from an earlier visit are opened, with mistakes or without"):
    val good = Workspace.open("loop", Map("loop" -> "push 3"))
    assertEquals((good.sample, good.session.source), (Sample.loop, "push 3"))
    val bad = Workspace.open("loop", Map("loop" -> "FOO"))
    assertEquals((bad.text, bad.errors.length, bad.session.source), ("FOO", 1, Sample.loop.source))
    assertEquals(shown(Workspace.open("gone", Map.empty)), shown(fresh))

  test("a program from a link gets its own place and leaves the others alone"):
    val mine = fresh.choose("own").edit("push 1").assemble
    val w = mine.receive("push 2")
    assertEquals((w.text, w.session.source, w.isEdited(w.sample)), ("push 2", "push 2", false))
    assertEquals(w.programs, Sample.all :+ w.sample)
    assertEquals(w.choose("own").text, "push 1")
    assertEquals(w.edit("push 3").assemble.restore.text, "push 2")
    assertEquals(shown(w.choose("own").choose(w.sample.id)), shown(w))

  test("a link to a program that is already here opens that one"):
    assertEquals(shown(fresh.receive(Sample.loop.source)), shown(fresh.choose("loop")))
    val mine = fresh.choose("own").edit("push 1").assemble
    assertEquals(shown(mine.choose("loop").receive("push 1")), shown(mine))
    // but not one whose text was changed since
    val changed = fresh.choose("loop").edit("push 1").assemble
    val w = changed.receive(Sample.loop.source)
    assertEquals((w.text, w.choose("loop").text), (Sample.loop.source, "push 1"))

  test("changes to a shared program are there again on the next visit"):
    val w = fresh.receive("push 2").edit("push 3").assemble
    val reopened = Workspace.open(w.sample.id, w.drafts, w.shared)
    assertEquals(shown(reopened), shown(w))
    assertEquals(shown(fresh.receive("push 2", Some("push 3"))), shown(w))
    // the next link doesn't get them
    assertEquals(w.receive("push 4").text, "push 4")

  test("a shared program with mistakes shows them, and the machine keeps what it has"):
    val w = fresh.receive("FOO")
    assertEquals((w.text, w.errors.map(_.line), w.session.source), ("FOO", List(1), fresh.session.source))
    assert(!w.isCurrent)
    assertEquals(w.edit("push 1").assemble.session.source, "push 1")

  test("a notice goes away when the program changes"):
    val told = fresh.copy(notice = Some(Notice.LinkCopied))
    for w <- List(told.edit("push 1"), told.choose("loop"), told.receive("push 1"), told.restore) do
      assertEquals(w.notice, None)
