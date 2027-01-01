package setun.web

import setun.core.*
import setun.machine.*
import EditForm.{Fields, Target}

class EditFormSpec extends munit.FunSuite:
  private def fields(target: Target, value: String) = Fields(target, page = "5", address = "0", value)

  test("every tryte value can be typed, with either kind of minus"):
    for n <- Tryte.MinValue to Tryte.MaxValue; text <- List(n.toString, Show.decimal(n), Show.signed(n)) do
      assertEquals(EditForm.read(fields(Target.E, text)), Right(Edit.SetE(Tryte.fromInt(n))))

  test("text that isn't a number in range is refused in words"):
    for target <- Target.values; text <- List("", "ten", "1.5", "193710245", "-193710245") do
      assert(EditForm.read(fields(target, text)).left.exists(_.startsWith("The value must be")), s"$target '$text'")
    assert(EditForm.read(fields(Target.E, "365")).isLeft)
    val cell = fields(Target.Cell, "1")
    assert(EditForm.read(cell.copy(page = "14")).left.exists(_.startsWith("The page")))
    assert(EditForm.read(cell.copy(address = "-41")).left.exists(_.startsWith("The address")))

  test("each target changes what it names"):
    val s = Session.start(Sample.arithmetic).forward.forward
    def after(target: Target) = EditForm.submit(s, fields(target, "9")).toOption.get.machine
    assertEquals(after(Target.T).operands.map(_.toLong), List(9L, 5L))
    assertEquals(after(Target.S).operands.map(_.toLong), List(7L, 9L))
    assertEquals(after(Target.R).r.toLong, 9L)
    assertEquals(after(Target.Y).y.toLong, 9L)
    assertEquals(after(Target.E).e.toInt, 9)
    assertEquals(after(Target.Cell).memory.tryte(5, 0).map(_.toInt), Right(9))

  test("a change the machine can't take is explained"):
    val s = Session.start(Sample.arithmetic)
    assert(EditForm.submit(s, fields(Target.T, "1")).left.exists(_.contains("stack")))
    assert(EditForm.submit(s, fields(Target.Cell, "1").copy(page = "4")).left.exists(_.contains("ROM")))
