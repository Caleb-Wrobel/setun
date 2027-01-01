package setun.web

import setun.machine.asm.TextAssembler

/** The samples, written as text, build the same pages as their DSL versions. */
class SampleTextSpec extends munit.FunSuite:
  private def check(sample: Sample, source: String)(using munit.Location): Unit =
    TextAssembler.assemble(source) match
      case Left(errors) => fail(errors.mkString("\n"))
      case Right(p) =>
        assertEquals(p.pages.map(_.program.page), sample.code.map(_.program.page))
        assertEquals(p.boot.memory.pages, sample.boot.memory.pages)
        assertEquals(p.end, sample.end)
        assertEquals((p.boot.c1, p.boot.cPage, p.boot.cOffset), (sample.boot.c1, sample.boot.cPage, sample.boot.cOffset))

  test("arithmetic"):
    check(
      Sample.arithmetic,
      """push 5
        |push 7
        |S+T
        |push 3
        |L*T          ; S:Y := 3 × 12 × 3²
        |push t=16
        |LST          ; shift S:Y left by 16, which brings the product into S
        |""".stripMargin,
    )

  test("loop"):
    check(
      Sample.loop,
      """  push [counter]
        |loop:                  ; the counter is on top of the stack here
        |  push [total]
        |  S+T
        |  push ref [total]
        |  W=S
        |  YFT                  ; only to drop the total
        |  push [counter]
        |  push 1
        |  S-T
        |  push ref [counter]
        |  W=S
        |  jump loop if positive
        |  YFT
        |  push [total]
        |
        |org 0
        |counter: data 5
        |total:   data 0
        |""".stripMargin,
    )

  test("system call"):
    check(
      Sample.systemCall,
      """mode user
        |
        |page 5
        |  macro 0
        |
        |page -13
        |org -27
        |  data 7      ; the parameter of macro 0
        |org -13       ; every system call starts here
        |  LG2         ; write the parameter to channel 2
        |  RMC         ; return to the user program
        |""".stripMargin,
    )
