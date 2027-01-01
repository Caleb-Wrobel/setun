package setun.web

import setun.core.*
import setun.machine.Machine

class SampleSpec extends munit.FunSuite:
  private def end(s: Sample) =
    val done = s.session.toEnd()
    assertEquals(done.machine.fault, None)
    assert(done.finished, s"${s.name} didn't reach its end")
    done

  test("the arithmetic sample leaves 36 in T"):
    val done = end(Sample.arithmetic)
    assertEquals(done.history.position, 7)
    assertEquals(done.machine.operands.head.toLong, 36L)
    assertEquals(done.machine.r.toLong, 12L)

  test("the loop sample leaves 15 on an otherwise empty stack"):
    val m = end(Sample.loop).machine
    assertEquals(m.operands.map(_.toLong), List(15L))
    assertEquals(m.memory.read(5, 0, 2).map(_.map(_.toInt)), Right(Vector(0, 15)))

  test("the system call sample writes its parameter to channel 2 and returns to user mode"):
    val m = end(Sample.systemCall).machine
    assertEquals(m.channels(Trit.Z).output, Vector(Word.fromTrytes(Tryte.fromInt(7), Tryte.Zero, Tryte.Zero)))
    assertEquals(m.operands, Nil)
    assertEquals(m.c1, Trit.N)

  test("every sample only runs code that its listing shows"):
    for s <- Sample.all do
      val steps = end(s).history.position
      for m <- Machine.trace(s.boot, steps - 1) do
        assert(
          Code.listings(s.session.program).exists: c =>
            c.program.pageIndex == m.cPage && c.from <= m.cOffset && m.cOffset < c.until
          ,
          s"${s.name} ran page ${m.cPage}, address ${m.cOffset}",
        )
