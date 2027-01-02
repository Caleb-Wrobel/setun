package setun.machine

import setun.core.*
import setun.core.dsl.*
import setun.machine.asm.Asm
import Asm.*

class HistorySpec extends munit.FunSuite:

  /** Counts e up until it overflows past 364. */
  private val counter = Asm.page(5):
    label("loop")
    op(BasicOp.EInc)
    jump("loop")

  private val Steps = 200
  private val trace = Machine.trace(counter.boot, Steps).toVector

  test("walking forward and back matches the trace at every step, for any interval"):
    for interval <- List(1, 2, 7, 64, 1000) do
      var h = History.start(counter.boot, interval)
      for n <- 0 to Steps do
        assertEquals((h.position, h.current), (n, trace(n)))
        assertEquals(h.previous, trace.lift(n - 1))
        if n < Steps then h = h.forward
      for n <- Steps to 0 by -1 do
        assertEquals((h.position, h.last, h.current), (n, Steps, trace(n)))
        h = h.back
      assertEquals(h.position, 0) // back from the start stays there
      assert(!h.canGoBack)

  test("goTo reaches every step, recorded or not"):
    val start = History.start(counter.boot, 7)
    val full = start.goTo(Steps)
    for n <- 0 to Steps do
      assertEquals(start.goTo(n).current, trace(n))
      assertEquals(full.goTo(n).current, trace(n))
      assertEquals(full.goTo(n).forward.current, full.goTo(n + 1).current)
    assertEquals(full.goTo(-5).position, 0)
    assertEquals(full.goTo(3).goTo(Steps + 9).position, Steps + 9)

  test("a fault ends the run, and going back leaves it"):
    val h = History.start(counter.boot, 50).goTo(1_000_000)
    assertEquals(h.current.fault, Some(Fault.Overflow))
    assert(!h.canGoForward)
    assertEquals(h.forward.position, h.position)
    assertEquals(h.back.current.fault, None)
    assertEquals(h.back.forward.current, h.current)

  test("an outside change is an entry of its own that survives going back"):
    def addInput(m: MachineState) =
      m.copy(channels = m.channels.updated(Trit.N, Channel(input = List(64 + 5))))
    val prog = Asm.page(5):
      for _ <- 1 to 3 do op(BasicOp.EInc)
      op(SpecialOp.CG1)
      op(BasicOp.EInc)

    val edited = History.start(prog.boot, 2).goTo(3).edited(addInput)
    assertEquals(edited.position, 4)
    val done = edited.forward.forward
    assertEquals(done.current.fault, None)
    assertEquals(done.current.operands.head.trytes._1, t"+0+")

    val states = (0 to done.last).map(done.goTo(_).current)
    assertEquals(states(3).channels(Trit.N).input, Nil)
    assertEquals(states(4), addInput(states(3)))
    // stepping from the start runs into the recorded change again
    val replayed = Iterator.iterate(done.goTo(0))(_.forward).take(done.last + 1).map(_.current)
    assertEquals(replayed.toVector, states.toVector)

  test("a change in the past drops what followed from the unchanged state"):
    val h = History.start(counter.boot, 7).goTo(100).goTo(10).edited(_.copy(e = 300.bt))
    assertEquals((h.position, h.last), (11, 11))
    assertEquals(h.goTo(10).current, trace(10))
    assertEquals(h.goTo(40).current, Machine.run(trace(10).copy(e = 300.bt), 29))

  test("long runs keep a bounded share of their states"):
    val forever = Asm.page(5) { label("loop"); jump("loop") }
    val h = History.start(forever.boot).goTo(20_000)
    assertEquals(h.checkpointCount, 20_000 / History.DefaultInterval + 1)
