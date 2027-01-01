package setun.web

import setun.core.*
import setun.machine.Memory

class RoleSpec extends munit.FunSuite:
  private val addresses = (Memory.MinAddr to Memory.MaxAddr).toSet

  private def cells(s: Session, page: Int, role: Role): Set[Int] =
    addresses.filter(Role.ofCell(s, page, _).contains(role))

  test("a page is told apart into program and data"):
    val s = Sample.loop.session
    assertEquals(cells(s, 5, Role.Data), Set(0, 1)) // counter and total
    // 15 instructions from the top, and the constants they push at the bottom
    assertEquals(cells(s, 5, Role.Program), (-40 to -26).toSet ++ (31 to 40))
    assertEquals(cells(s, 6, Role.Program) ++ cells(s, 6, Role.Data), Set.empty[Int])

  test("every cell the assembler fills has a role"):
    for s <- Sample.all.map(_.session); p <- s.program.pages do
      val page = p.program.pageIndex
      for addr <- addresses if p.program.page(addr - Memory.MinAddr) != Tryte.Zero do
        assert(Role.assembled(s.program, page, addr).nonEmpty, s"page $page, address $addr")

  test("the stack's cells are the words in use"):
    for sample <- Sample.all do
      var s = sample.session
      while s.canGoForward do
        s = s.forward
        assertEquals(cells(s, s.machine.stackPage, Role.Stack).size, 3 * s.machine.operands.length)

  test("labels have the role of what they point at"):
    assertEquals(
      Role.ofLabels(Sample.loop.session.program),
      Map("loop" -> Role.Program, "counter" -> Role.Data, "total" -> Role.Data),
    )

  test("the editor's colored pieces always add up to the line"):
    for sample <- Sample.all do
      val labels = Role.ofLabels(sample.session.program)
      for line <- sample.source.split("\n", -1) do
        assertEquals(Editor.pieces(line, labels).map(_.text).mkString, line)
    assertEquals(
      Editor.pieces("x: push [x] ; x", Map("x" -> Role.Data)).map(p => (p.text, p.style)),
      List("x" -> "is-data", ": push [" -> "", "x" -> "is-data", "] " -> "", "; x" -> "comment"),
    )
