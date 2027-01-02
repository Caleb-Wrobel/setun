package setun.web

import setun.machine.MachineState

/** A program the page offers as a starting point, written in the syntax of
  * docs/assembly.md. `id` is the name its draft is saved under, so it must
  * not change.
  */
final case class Sample(id: String, name: String, about: String, source: String):
  /** The sample as it comes, without anyone's changes. */
  def session: Session =
    Session.load(source).fold(errors => sys.error(s"$name: ${errors.mkString(", ")}"), identity)

  def boot: MachineState = session.program.boot

object Sample:
  val arithmetic: Sample = Sample(
    "arithmetic",
    "Arithmetic: (5 + 7) × 3",
    "Adds, multiplies, then shifts the product into place. It ends with 36 on top of the stack.",
    """; (5 + 7) × 3
      |  push 5
      |  push 7
      |  S+T
      |  push 3
      |  L*T       ; S:Y = 3 × 12 × 3²
      |  push t=16
      |  LST       ; brings the product into S
      |""".stripMargin,
  )

  val loop: Sample = Sample(
    "loop",
    "Loop: 5 + 4 + 3 + 2 + 1",
    "Counts down from 5 and keeps a total, both stored in memory. It ends with 15 on top of the stack.",
    """; 5 + 4 + 3 + 2 + 1
      |  push [counter]
      |loop:       ; counter is in T here
      |  push [total]
      |  S+T
      |  push ref [total]
      |  W=S       ; store the new total
      |  YFT       ; drop the total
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

  val systemCall: Sample = Sample(
    "system-call",
    "System call",
    "A user program calls the system page, which writes the call's parameter, 7, to output channel 2 and returns.",
    """mode user
      |
      |page 5      ; the user program
      |  macro 0
      |
      |page -13    ; the system page
      |org -27
      |  data 7    ; macro 0's parameter
      |org -13     ; all calls start here
      |  LG2       ; write to channel 2
      |  RMC       ; return
      |""".stripMargin,
  )

  val echo: Sample = Sample(
    "echo",
    "Echo: input and output",
    "Reads symbols from channel 1 and writes them to channel 2, until it gets a full stop. " +
      "Send it some text under Input and output.",
    """; Repeats what you type
      |loop:
      |  CG1          ; read a symbol
      |  push ref [copy:3]
      |  W=S          ; keep a copy of it
      |  LG2          ; write it
      |  push [copy]  ; the symbol's code
      |  push 361     ; full stop is -361
      |  S+T
      |  jump end if zero
      |  YFT
      |  jump loop
      |end:
      |
      |org 0
      |copy: word 0
      |""".stripMargin,
  )

  val own: Sample = Sample(
    "own",
    "Your own program",
    "A place to write a program of your own. It is saved in this browser.",
    """; Write your program here.
      |  push 1
      |  push 2
      |  S+T
      |""".stripMargin,
  )

  /** A program that came with a link. Every one has an id of its own, so that
    * changes to one don't end up in the next.
    */
  def shared(source: String): Sample = Sample(
    s"shared-${source.hashCode.toHexString}",
    "Shared program",
    "This program came with the link you opened. Your own programs are still in the list.",
    source,
  )

  val all: List[Sample] = List(arithmetic, loop, systemCall, echo, own)
