package setun.web

import setun.core.{Trit, Tryte}
import setun.machine.*
import setun.machine.asm.{Asm, AsmBuilder, Program}
import Asm.*

/** The samples, which are text, build the same pages as these versions in
  * the assembler DSL.
  */
class SampleDslSpec extends munit.FunSuite:
  private def check(sample: Sample, pages: Program*)(using munit.Location): Unit =
    val expected = pages.map(p => p.pageIndex -> p.page).toMap
    assertEquals(sample.boot.memory.pages, expected)

  test("arithmetic"):
    check(
      Sample.arithmetic,
      Asm.page(5):
        push(const(5))
        push(const(7))
        op(BasicOp.SAddT)
        push(const(3))
        op(BasicOp.LMulT)
        push(constSenior(16))
        op(BasicOp.LST),
    )

  test("loop"):
    val counterAt = 0
    val totalAt = 1
    def variable(addr: Int): Tryte = Asm.ref(1, Trit.Z, addr)
    def store(addr: Int)(using AsmBuilder) =
      push(constSenior(variable(addr).toInt))
      op(BasicOp.WSetS)
    check(
      Sample.loop,
      Asm.page(5):
        data(counterAt, Seq(Tryte.fromInt(5)))
        data(totalAt, Seq(Tryte.Zero))
        raw(variable(counterAt))
        label("loop")
        raw(variable(totalAt))
        op(BasicOp.SAddT)
        store(totalAt)
        op(BasicOp.YClr)
        raw(variable(counterAt))
        push(const(1))
        op(BasicOp.SSubT)
        store(counterAt)
        jumpIfPos("loop")
        op(BasicOp.YClr)
        raw(variable(totalAt)),
    )

  test("system call"):
    check(
      Sample.systemCall,
      Asm.page(5) { macroOp(0) },
      Asm.page(-13):
        data(-27, Seq(Tryte.fromInt(7)))
        org(-13)
        op(SpecialOp.LG2)
        op(SpecialOp.RMC),
    )
