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
