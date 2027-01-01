package setun.web

import setun.core.*
import setun.machine.*
import setun.machine.asm.Asm
import Asm.*

class SessionSpec extends munit.FunSuite:

  test("a finished sample stops going forward, and every step can be taken back"):
    for s <- Sample.all do
      val start = Session.start(s)
      val done = start.toEnd()
      assertEquals(done.forward, done)
      assert(!done.canGoForward && done.canGoBack)
      val steps = done.history.position
      val walkedBack = Iterator.iterate(done)(_.back).take(steps + 1).map(_.machine).toList
      assertEquals(walkedBack.reverse, Machine.trace(s.boot, steps).toList)
      assertEquals(done.reset.machine, s.boot)

  test("a program that never ends stops at the limit"):
    val forever = Asm.page(5) { label("loop"); jump("loop") }
    val s = Sample("forever", "", forever.boot, Nil, (5, 40))
    assertEquals(Session.start(s).toEnd(limit = 1000).history.position, 1000)

  test("changes mark only what the last step touched"):
    val s = Session.start(Sample.arithmetic)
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
    val original = Session.start(Sample.arithmetic).toEnd()
    val second = Iterator.iterate(original.reset)(_.forward).drop(2).next() // 5 and 7 are pushed
    val branch = second.edit(Edit.SetStack(0, Word.fromLong(10))).toOption.get.toEnd()
    assertEquals(branch.machine.operands.head.toLong, 45L) // (5 + 10) × 3
    assertEquals(branch.select(0).toEnd().machine.operands.head.toLong, 36L)
    assert(branch.select(0).canGoBack && branch.finished)
