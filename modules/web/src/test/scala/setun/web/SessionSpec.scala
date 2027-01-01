package setun.web

import setun.core.*
import setun.machine.*

class SessionSpec extends munit.FunSuite:

  test("a finished sample stops going forward, and every step can be taken back"):
    for s <- Sample.all do
      val start = s.session
      val done = start.toEnd()
      assertEquals(done.forward, done)
      assert(!done.canGoForward && done.canGoBack)
      val steps = done.history.position
      val walkedBack = Iterator.iterate(done)(_.back).take(steps + 1).map(_.machine).toList
      assertEquals(walkedBack.reverse, Machine.trace(s.boot, steps).toList)
      assertEquals(done.reset.machine, s.boot)

  test("a program that never ends stops at the limit"):
    val forever = Session.load("loop: jump loop").toOption.get
    assertEquals(forever.toEnd(limit = 1000).history.position, 1000)

  test("the source line follows the run"):
    val lines = Iterator.iterate(Sample.arithmetic.session)(_.forward).map(_.line).take(8).toList
    assertEquals(lines, (2 to 8).map(Some(_)).toList :+ None)

  test("changes mark only what the last step touched"):
    val s = Sample.arithmetic.session
    assert(!s.changes.in(identity))
    val pushed = s.forward.forward
    assertEquals(pushed.changes.operands, Set(0)) // the 7, not the 5 below it
    assertEquals(pushed.changes.pages, Set(9))
    assertEquals(pushed.changes.cells(9), Set(-35)) // the low tryte of word slot −12
    val added = pushed.forward
    assertEquals(added.changes.operands, Set(0))
    assert(!added.changes.in(_.r) && added.changes.in(_.pa))
    // going back shows what the step before had changed
    assertEquals(added.back.changes.operands, Set(0))
    assertEquals(added.back.back.changes, s.forward.changes)

  test("every tryte has a mnemonic and a meaning"):
    for n <- Tryte.MinValue to Tryte.MaxValue do
      val i = Instruction.decode(Tryte.fromInt(n))
      assert(Show.mnemonic(i).nonEmpty)
      assert(Show.meaning(Sample.loop.boot, i).endsWith("."), Show.meaning(Sample.loop.boot, i))

  test("macro numbers match the encoder"):
    for n <- -13 to 13 do
      assertEquals(Show.mnemonic(Instruction.decode(Instruction.encodeMacro(n))), s"macro ${Show.signed(n)}")

  test("changing a word mid-run gives a second result next to the first"):
    val original = Sample.arithmetic.session.toEnd()
    val second = Iterator.iterate(original.reset)(_.forward).drop(2).next() // 5 and 7 are pushed
    val branch = second.edit(Edit.SetStack(0, Word.fromLong(10))).toOption.get.toEnd()
    assertEquals(branch.machine.operands.head.toLong, 45L) // (5 + 10) × 3
    assertEquals(branch.select(0).toEnd().machine.operands.head.toLong, 36L)
    assert(branch.select(0).canGoBack && branch.finished)
