package setun.web

import setun.core.Tryte
import setun.machine.*
import setun.machine.asm.{Asm, Program}
import Asm.*

/** The program the page boots: 5 + 7, leaving the sum in T. */
object Sample:
  val source: List[String] = List("push 5", "push 7", "S+T")

  val program: Program = Asm.page(5):
    push(const(5))
    push(const(7))
    op(BasicOp.SAddT)

  /** Just enough steps for the program; past them lie zero trytes. */
  val steps: Int = source.length

  /** The instruction trytes as they sit in memory. */
  val code: List[Tryte] = program.page.take(steps).toList

  def result: MachineState = Machine.run(program.boot, steps)
