package setun.machine

import setun.core.*

/** A change made to the machine by hand, between two steps. */
enum Edit:
  /** Replace a word on the operand stack; depth 0 is T, 1 is S. */
  case SetStack(depth: Int, value: Word)
  case SetR(value: Word)
  case SetY(value: Word)
  case SetE(value: Tryte)
  /** Replace one tryte of RAM. ROM can't be changed, as on the machine. */
  case SetMemory(page: Int, addr: Int, value: Tryte)
  /** Queue more rows (`TapeRow`) for a channel's device to deliver. */
  case AddInput(channel: Trit, rows: List[Int])

  /** Whether this comes from a device, as input does while a program runs. */
  def isInput: Boolean = this match
    case _: AddInput => true
    case _           => false

  /** The machine with this change made, or why it can't be. A faulted
    * machine has stopped for good, so it takes no changes.
    */
  def applyTo(m: MachineState): Either[Fault, MachineState] =
    m.fault.toLeft(m).flatMap: _ =>
      this match
        case SetStack(depth, value) =>
          val words = m.operands
          if words.isDefinedAt(depth) then Right(m.withStack(words.updated(depth, value)))
          else Left(Fault.StackUnderflow)
        case SetR(value) => Right(m.copy(r = value))
        case SetY(value) => Right(m.copy(y = value))
        case SetE(value) => Right(m.copy(e = value))
        case SetMemory(page, addr, value) =>
          m.memory.write(page, addr, Vector(value)).map(memory => m.copy(memory = memory))
        case AddInput(channel, rows) =>
          val c = m.channels(channel)
          Right(m.copy(channels = m.channels.updated(channel, c.copy(input = c.input ++ rows))))
