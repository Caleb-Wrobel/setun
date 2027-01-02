package setun.web

import setun.core.*
import setun.machine.*

class IoPanelSpec extends munit.FunSuite:
  private def send(s: Session, text: String): Session =
    IoPanel.submit(s, Trit.N, text).fold(fail(_), identity)

  private def output(s: Session): String =
    IoPanel.text(s.machine.channels(Trit.Z).output).getOrElse("")

  /** Every state of the run, from the start to the last recorded one. */
  private def states(s: Session) = (0 to s.history.last).map(s.goTo(_).machine)

  test("the echo sample waits for input, and finishes at a full stop"):
    val waiting = Sample.echo.session.toEnd()
    assertEquals((waiting.waitingFor, waiting.canGoForward, waiting.finished), (Some(Trit.N), false, false))
    assertEquals(waiting.forward.machine, waiting.machine) // no fault
    val more = send(waiting, "Привет, ").toEnd()
    assertEquals((output(more), more.waitingFor), ("ПРИВЕТ, ", Some(Trit.N)))
    val done = send(more, "Setun 70.").toEnd()
    assertEquals(output(done), "ПРИВЕТ, SЕТUN 70.")
    assertEquals((done.finished, done.waitingFor, done.branches.all.length), (true, None, 1))

  test("a run with input plays back and forth exactly as it went"):
    val done = send(send(Sample.echo.session.toEnd(), "AB").toEnd(), "C.").toEnd()
    val seen = states(done)
    assertEquals(Iterator.iterate(done.reset)(_.forward).take(seen.length).map(_.machine).toVector, seen.toVector)
    assertEquals(done.reset.toEnd().machine, done.machine)
    val replayed = Iterator.iterate(done.toggle(Direction.Forward))(_.tick(5)).find(_.playing.isEmpty).get
    assertEquals(replayed.machine, done.machine)

  test("input for an earlier step starts a branch and keeps the run"):
    val done = send(Sample.echo.session.toEnd(), "AB.").toEnd()
    val branch = send(done.reset, "XY.").toEnd()
    assertEquals((branch.branches.all.length, output(branch)), (2, "ХУ."))
    assertEquals(output(branch.select(0).toEnd()), "АВ.")

  test("a run that plays waits, and carries on when input arrives"):
    val waiting = Sample.echo.session.toggle(Direction.Forward).tick(1)
    assertEquals((waiting.playing, waiting.moving), (Some(Direction.Forward), None))
    val fed = send(waiting, "A.")
    assertEquals(fed.moving, Some(Direction.Forward))
    assertEquals(output(fed.tick(1000)), "А.")
    assertEquals(fed.tick(1000).playing, None)
    // playing backward is for looking, so input stops it
    assertEquals(send(fed.tick(5).toggle(Direction.Backward), "A").playing, None)

  test("text that can't be sent is explained"):
    val s = Sample.echo.session
    assert(IoPanel.submit(s, Trit.N, "AЪ").left.exists(_.contains("“Ъ”")))
    assert(IoPanel.submit(s, Trit.N, "").isLeft)
    val stopped = Session.load("S+T\npush 1").toOption.get.forward
    assert(IoPanel.submit(stopped, Trit.N, "A").left.exists(_.contains("Step back")))

  test("output shows as text only if every word is a symbol"):
    def words(codes: Int*) = codes.map(n => Word.fromTrytes(Tryte.fromInt(n), Tryte.Zero, Tryte.Zero))
    assertEquals(IoPanel.text(words(364, 283, 282, 280, -364)), Some("0\n]"))
    assertEquals(IoPanel.text(words(364, 7)), None)
    assertEquals(IoPanel.text(words()), None)
