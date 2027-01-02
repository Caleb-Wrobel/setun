package setun.machine

import setun.core.*
import setun.core.dsl.*
import setun.machine.asm.Asm
import Asm.*

class BranchesSpec extends munit.FunSuite:

  /** Counts e up until it overflows past 364. */
  private val counter = Asm.page(5):
    label("loop")
    op(BasicOp.EInc)
    jump("loop")

  private val Steps = 40
  private val trace = Machine.trace(counter.boot, Steps).toVector

  /** Every state of a run, without moving the run itself. */
  private def states(h: History): Vector[MachineState] =
    (0 to h.last).map(h.goTo(_).current).toVector

  private def edited(b: Branches, e: Edit): Branches = b.edit(e).fold(f => fail(s"refused: $f"), identity)

  test("a branch can start at any step, and neither run changes the other"):
    val setE = Edit.SetE(300.bt)
    val original = Branches.start(counter.boot, interval = 7).goTo(Steps)
    for at <- 0 to Steps do
      val branch = edited(original.goTo(at), setE)
      assertEquals(branch.current.split, Some(Split(parent = 0, at = at)))
      val run = branch.goTo(at + 1 + Steps)
      val expected = trace.take(at + 1) ++ Machine.trace(trace(at).copy(e = 300.bt), Steps)
      assertEquals(states(run.history), expected)
      // the original is where it was left, with its whole future
      assertEquals(run.select(0).history.position, at)
      assertEquals(states(run.select(0).history), trace)
      // and running the original on leaves the branch alone
      val further = run.select(0).goTo(Steps + 30).select(1)
      assertEquals(states(further.history), expected)

  test("branches share the states of their common past"):
    val original = Branches.start(counter.boot, interval = 1).goTo(Steps)
    val branch = edited(original.goTo(25), Edit.SetE(0.bt))
    for n <- 0 to 25 do
      assert(branch.goTo(n).history.current eq original.goTo(n).history.current, s"step $n was copied")

  test("edits in a row stay in one branch until it steps"):
    val first = edited(Branches.start(counter.boot).goTo(4), Edit.SetE(7.bt))
    val both = edited(first, Edit.SetR(9.bw))
    assertEquals(both.all.length, 2)
    assertEquals(both.current.firstEdits, List(Edit.SetE(7.bt), Edit.SetR(9.bw)))
    assertEquals((both.history.current.e, both.history.current.r), (7.bt, 9.bw))
    assertEquals(both.back.history.current.r, Word.Zero)
    assertEquals((0 to 7).map(both.goTo(7).editAt).toList,
      List(None, None, None, None, None, Some(Edit.SetE(7.bt)), Some(Edit.SetR(9.bw)), None))
    // after a step, or after going back over an edit, a change splits again
    assertEquals(edited(both.forward, Edit.SetE(1.bt)).all.length, 3)
    assertEquals(edited(both.back, Edit.SetE(1.bt)).all.length, 3)

  test("a branch hangs on the run that the split entry belongs to"):
    val one = edited(Branches.start(counter.boot).goTo(10), Edit.SetE(50.bt)).goTo(20)
    def parentOfSplitAt(n: Int) = edited(one.goTo(n), Edit.SetE(60.bt)).current.split
    for n <- 0 to 10 do assertEquals(parentOfSplitAt(n), Some(Split(0, n)))
    for n <- 11 to 20 do assertEquals(parentOfSplitAt(n), Some(Split(1, n)))
    // an edit of the parent is still known in the grandchild
    val two = edited(one.goTo(15), Edit.SetE(60.bt))
    assertEquals(two.editAt(11), Some(Edit.SetE(50.bt)))
    assertEquals(two.editAt(16), Some(Edit.SetE(60.bt)))
    assertEquals(two.editAt(15), None)

  test("every kind of edit changes its own part of the machine"):
    val m = Machine.run(counter.boot, 3).withStack(List(1.bw, 2.bw, 3.bw))
    assertEquals(Edit.SetStack(1, 20.bw).applyTo(m).map(_.operands), Right(List(1.bw, 20.bw, 3.bw)))
    assertEquals(Edit.SetR(5.bw).applyTo(m), Right(m.copy(r = 5.bw)))
    assertEquals(Edit.SetY(5.bw).applyTo(m), Right(m.copy(y = 5.bw)))
    assertEquals(Edit.SetE(5.bt).applyTo(m), Right(m.copy(e = 5.bt)))
    val queued = Edit.AddInput(Trit.N, List(69, 70)).applyTo(m).flatMap(Edit.AddInput(Trit.N, List(71)).applyTo)
    assertEquals(queued.map(_.channels(Trit.N).input), Right(List(69, 70, 71)))

  test("memory edits reach all of RAM and nothing else"):
    val m = counter.boot
    for page <- -14 to 14; addr <- -41 to 41 do
      val result = Edit.SetMemory(page, addr, 5.bt).applyTo(m)
      if !Memory.validPage(page) || addr.abs > 40 then assertEquals(result, Left(Fault.PageFault))
      else if !Memory.isRam(page) then assertEquals(result, Left(Fault.ReadOnlyPage))
      else assertEquals(result.flatMap(_.memory.tryte(page, addr)), Right(5.bt))

  test("a refused edit starts no branch"):
    val empty = Branches.start(counter.boot)
    assertEquals(empty.edit(Edit.SetStack(0, 5.bw)), Left(Fault.StackUnderflow))
    val stopped = empty.goTo(1_000_000)
    assertEquals(stopped.edit(Edit.SetE(0.bt)), Left(Fault.Overflow))
    assertEquals(stopped.back.edit(Edit.SetE(0.bt)).map(_.all.length), Right(2))

  test("different input on a channel gives a different future"):
    val reader = Asm.page(5) { op(BasicOp.EInc); op(SpecialOp.CG1) }
    val start = Branches.start(reader.boot).forward
    def input(n: Int) = Edit.AddInput(Trit.N, List(TapeRow.fromTryte(n.bt)))
    val ten = edited(start, input(10)).forward
    val nine = edited(ten.back.back, input(9)).forward
    def read(b: Branches) = b.history.current.operands.head.trytes._1
    assertEquals((read(ten), read(nine), read(nine.select(0).goTo(3))), (10.bt, 9.bt, 10.bt))
    assertEquals(start.forward.history.current.fault, Some(Fault.ChannelEmpty(Trit.N)))

  test("input at the end of a run belongs to it, and earlier input starts a branch"):
    val reader = Asm.page(5):
      label("loop")
      op(SpecialOp.CG1)
      op(SpecialOp.LG2)
      jump("loop")
    val input = Edit.AddInput(Trit.N, List(1, 2))
    val live = edited(edited(Branches.start(reader.boot), input).goTo(9), input).goTo(18)
    assertEquals((live.all.length, live.history.current.channels(Trit.Z).output.length), (1, 4))
    assertEquals((0 to 18).filter(live.editAt(_).isDefined).toList, List(1, 10))
    // walking it again, in either direction, meets the same states
    val seen = states(live.history)
    assertEquals(seen.indices.map(n => live.goTo(n).history.current).toVector, seen)
    assertEquals(Iterator.iterate(live)(_.back).take(19).map(_.history.current).toVector.reverse, seen)
    assertEquals(Iterator.iterate(live.goTo(0))(_.forward).take(19).map(_.history.current).toVector, seen)
    // in the middle it would change what was recorded, so that is kept
    for n <- 0 until 18 do
      val branch = edited(live.goTo(n), input)
      assertEquals(branch.current.split, Some(Split(0, n)))
      assertEquals(states(branch.select(0).history), seen)
      // and once there, more input carries on in the same branch
      assertEquals(edited(branch.forward, input).all.length, 2)
