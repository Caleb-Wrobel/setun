package setun.web

import setun.core.{Trit, Tryte}
import setun.machine.*
import setun.machine.asm.{Asm, Program}
import Asm.*

/** A stretch of a page that holds instructions: `from` up to, not
  * including, `until`.
  */
final case class Code(title: String, program: Program, from: Int, until: Int)

/** A program the page can load. The machine has no halt instruction, so a
  * sample names the address (page, offset) that means it has finished:
  * the one just past its last instruction.
  */
final case class Sample(
    name: String,
    about: String,
    boot: MachineState,
    code: List[Code],
    end: (Int, Int),
):
  def finished(m: MachineState): Boolean = m.fault.isEmpty && (m.cPage, m.cOffset) == end

object Sample:
  private val CodePage = 5
  private val End = "end"

  /** One page booted in system mode, running from its head to `end`. */
  private def onePage(name: String, about: String, program: Program): Sample =
    val end = program.labels(End)
    Sample(
      name,
      about,
      program.boot,
      List(Code(s"Page ${Show.signed(program.pageIndex)}", program, program.entry, end)),
      (program.pageIndex, end),
    )

  val arithmetic: Sample = onePage(
    "Arithmetic: (5 + 7) × 3",
    "Adds, multiplies, then shifts the product into place. It ends with 36 on top of the stack.",
    Asm.page(CodePage):
      push(const(5))
      push(const(7))
      op(BasicOp.SAddT)
      push(const(3))
      op(BasicOp.LMulT)      // S:Y := 3 × 12 × 3²
      push(constSenior(16))
      op(BasicOp.LST)        // S:Y <<= 16 brings the product into S
      label(End),
  )

  val loop: Sample =
    val counterAt = 0
    val totalAt = 1
    def variable(addr: Int): Tryte = Asm.ref(1, Trit.Z, addr)
    onePage(
      "Loop: 5 + 4 + 3 + 2 + 1",
      "Counts down from 5 at address 0 and keeps the total at address +1, both in page +5. " +
        "It ends with 15 on top of the stack.",
      Asm.page(CodePage):
        def store(addr: Int) =
          push(constSenior(variable(addr).toInt))
          op(BasicOp.WSetS)
        data(counterAt, Seq(Tryte.fromInt(5)))
        data(totalAt, Seq(Tryte.Zero))
        raw(variable(counterAt))
        label("loop")             // the counter is in T here
        raw(variable(totalAt))
        op(BasicOp.SAddT)
        store(totalAt)
        op(BasicOp.YClr)          // only for its ↓: drops the total
        raw(variable(counterAt))
        push(const(1))
        op(BasicOp.SSubT)
        store(counterAt)
        jumpIfPos("loop")         // leaves the counter in T
        op(BasicOp.YClr)
        raw(variable(totalAt))
        label(End),
    )

  val systemCall: Sample =
    val handlerAt = -13
    val system = Asm.page(-13):
      data(-27, Seq(Tryte.fromInt(7))) // dispatch parameter for macro 0
      org(handlerAt)                   // the common handler entry
      op(SpecialOp.LG2)                // write the parameter to channel 2
      op(SpecialOp.RMC)                // return to user code
      label(End)
    val user = Asm.page(CodePage):
      macroOp(0)
      label(End)
    Sample(
      "System call",
      "A user program calls the system page, which writes the call's parameter, 7, to output channel 2 and returns.",
      MachineState
        .initial(Memory(Map(-13 -> system.page, CodePage -> user.page)))
        .copy(c1 = Trit.N, cPage = CodePage),
      List(
        Code("Page +5, user program", user, user.entry, user.labels(End)),
        Code("Page −13, system call handler", system, handlerAt, system.labels(End)),
      ),
      (CodePage, user.labels(End)),
    )

  val all: List[Sample] = List(arithmetic, loop, systemCall)
