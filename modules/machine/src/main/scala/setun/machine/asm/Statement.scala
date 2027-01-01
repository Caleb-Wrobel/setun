package setun.machine.asm

import setun.core.Trit
import setun.machine.{BasicOp, SpecialOp}

/** One line of assembly text. `statement` is empty on a line that only
  * has a label or a comment.
  */
final case class SourceLine(number: Int, label: Option[String], statement: Option[Statement])

/** A mistake in assembly text, and the line it is on (counted from 1). */
final case class SourceError(line: Int, message: String)

/** A number, or a label that stands for its address. */
enum Value:
  case Number(n: Long)
  case Label(name: String)

/** `length` trytes of memory at `addr`, on the page that h[`register`] holds. */
final case class Cell(register: Trit, addr: Value, length: Int)

/** When a jump is taken, going by the word on top of the stack. */
enum Condition:
  case Always, Negative, Zero, Positive

/** What a line of assembly text asks for. docs/assembly.md describes how
  * each one is written.
  */
enum Statement:
  // about the program
  case Page(index: Int)
  case Mode(c1: Trit)
  case Org(addr: Int)
  // memory contents
  case Trytes(values: List[Value | Cell])
  case Words(values: List[Long])
  // instructions
  case Push(value: Value)
  case PushSenior(value: Value)
  case PushCell(cell: Cell)
  case PushReference(cell: Cell)
  case Jump(condition: Condition, label: String)
  case Macro(number: Int)
  case Basic(op: BasicOp)
  case Special(op: SpecialOp)

  def isInstruction: Boolean = this match
    case Page(_) | Mode(_) | Org(_) | Trytes(_) | Words(_) => false
    case _                                                 => true

  /** How many trytes it takes up where it is written. */
  def size: Int = this match
    case Page(_) | Mode(_) | Org(_) => 0
    case Trytes(values)             => values.length
    case Words(values)              => 3 * values.length
    case Jump(_, _)                 => 2 // push the address, then jump
    case _                          => 1

  /** The labels it mentions. */
  def labels: List[String] = this match
    case Trytes(values)      => values.flatMap(labelIn)
    case Push(value)         => labelIn(value)
    case PushSenior(value)   => labelIn(value)
    case PushCell(cell)      => labelIn(cell)
    case PushReference(cell) => labelIn(cell)
    case Jump(_, label)      => List(label)
    case _                   => Nil

  private def labelIn(v: Value | Cell): List[String] = v match
    case Value.Label(name)            => List(name)
    case Cell(_, Value.Label(name), _) => List(name)
    case _                            => Nil
