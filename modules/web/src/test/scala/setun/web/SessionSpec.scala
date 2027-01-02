package setun.web

import setun.core.*
import setun.machine.*

class SessionSpec extends munit.FunSuite:
  /** The samples that run without any input. */
  private val samples = Sample.all.filter(_ != Sample.echo)

  test("a finished sample stops going forward, and every step can be taken back"):
    for s <- samples do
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

  test("playing ends where stepping does, at every speed and in both directions"):
    for s <- samples; speed <- Speed.values do
      def play(from: Session) =
        Iterator.iterate(from)(_.tick(speed.stepsPerTick)).find(_.playing.isEmpty).get
      val end = play(s.session.toggle(Direction.Forward))
      assertEquals(end.machine, s.session.toEnd().machine)
      assertEquals(end.history.position, s.session.toEnd().history.position)
      val start = play(end.toggle(Direction.Backward))
      assertEquals((start.history.position, start.history.last), (0, end.history.last))

  test("playing forward from the end starts over"):
    val again = Sample.loop.session.toEnd().toggle(Direction.Forward)
    assertEquals((again.history.position, again.playing), (0, Some(Direction.Forward)))

  test("moving by hand pauses, and so does pressing the same button again"):
    val playing = Sample.loop.session.toggle(Direction.Forward).tick(5)
    assertEquals((playing.history.position, playing.playing), (5, Some(Direction.Forward)))
    val moves = List[Session => Session](
      _.forward, _.back, _.reset, _.toEnd(), _.goTo(2), _.select(0),
      _.edit(Edit.SetE(Tryte.fromInt(1))).toOption.get, _.toggle(Direction.Forward),
    )
    for move <- moves do assertEquals(move(playing).playing, None)
    assertEquals(playing.pause.tick(5).history.position, 5)
    assertEquals(playing.toggle(Direction.Backward).playing, Some(Direction.Backward))

  test("the timeline reaches every step that has run, and no further"):
    val done = Sample.loop.session.toEnd()
    val trace = Machine.trace(Sample.loop.boot, done.history.last).toVector
    for n <- trace.indices do assertEquals(done.goTo(n).machine, trace(n))
    assertEquals(done.goTo(done.history.last + 10).history.position, done.history.last)
    assertEquals(done.goTo(-1).history.position, 0)

  test("a change made after the end can be walked back and forth"):
    val changed = Sample.arithmetic.session.toEnd().edit(Edit.SetE(Tryte.fromInt(1))).toOption.get
    assertEquals(changed.back.forward.machine, changed.machine)

  test("every speed takes the steps it promises"):
    for s <- Speed.values do
      assertEquals(s.stepsPerTick * s.ticksPerSecond, s.stepsPerSecond)
      assertEquals(s.millisPerTick * s.ticksPerSecond, 1000)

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
