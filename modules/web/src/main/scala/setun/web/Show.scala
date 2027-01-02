package setun.web

import setun.core.*
import setun.machine.*
import Trit.{N, Z, P}

/** Machine values, instructions and faults as text. Decimals use a real
  * minus sign, which also tells them apart from trits.
  */
object Show:
  def decimal(n: Long): String = if n < 0 then s"−${-n}" else n.toString

  /** For addresses and page numbers, which read better with a sign. */
  def signed(n: Int): String = if n > 0 then s"+$n" else decimal(n)

  /** A word in decimal. Jump targets and shift counts sit in the senior
    * tryte, `t`, so a word with nothing below it is shown as `t × 3¹²`.
    */
  def word(w: Word): String =
    val (t, mid, low) = w.trytes
    if t != Tryte.Zero && mid == Tryte.Zero && low == Tryte.Zero then s"${decimal(t.toInt)} × 3¹²"
    else decimal(w.toLong)

  def trits(ts: Vector[Trit]): String = ts.map(_.symbol).mkString

  def mode(c1: Trit): String = c1 match
    case N => "user"
    case Z => "macro-operation"
    case P => "system"

  /** Devices are numbered 1–3 in the mnemonics, −1…+1 in the registers. */
  def device(i: Trit): Int = i.value + 2

  def mnemonic(i: Instruction): String = i match
    case Instruction.Basic(op)           => op.mnemonic
    case Instruction.Special(op)         => op.mnemonic
    case Instruction.MacroCall(ka)       => s"macro ${signed(macroNumber(ka))}"
    case Instruction.OperandRef(_, _, a) => s"push [${signed(address(a))}]"

  def macroNumber(ka: Vector[Trit]): Int = address(ka) + 27

  def address(a: Vector[Trit]): Int = Trits.toLong(a).toInt

  /** The word an operand reference would push, if `m` ran it now. */
  def operand(m: MachineState, i: Instruction): Option[Word] = i match
    case Instruction.OperandRef(len, reg, a) =>
      m.memory.read(m.h(reg), address(a), len).toOption
        .map(ts => Word.fromLong(Trits.toLong(ts.flatMap(_.trits))))
    case _ => None

  /** What the instruction does, in words. */
  def meaning(m: MachineState, i: Instruction): String = i match
    case Instruction.OperandRef(len, reg, a) =>
      val size = if len == 1 then "1 tryte" else s"$len trytes"
      val value = operand(m, i).fold("")(w => s": ${word(w)}")
      s"Push $size from page ${signed(m.h(reg))}, address ${signed(address(a))}$value."
    case Instruction.MacroCall(ka) =>
      s"Call the system page with the parameter at page −13, address ${signed(address(ka))}."
    case Instruction.Basic(op)   => basic(op)
    case Instruction.Special(op) => special(op)

  private def basic(op: BasicOp): String =
    import BasicOp.*
    op match
      case LST   => "Shift the pair S:Y by t digits, left if t is positive. Drop T."
      case COT   => "Jump to address t if S has overflowed. Drop T."
      case XNN   => "Normalize the number with mantissa T:Y and exponent e."
      case EDec  => "Subtract 1 from e."
      case EClr  => "Set e to 0."
      case EInc  => "Add 1 to e."
      case TSubE => "Subtract e × 3¹² from T."
      case ESetT => "Set e to t. Drop T."
      case TAddE => "Add e × 3¹² to T."
      case CLT   => "Jump to address t if S is negative. Drop T."
      case CET   => "Jump to address t if S is zero. Drop T."
      case CGT   => "Jump to address t if S is positive. Drop T."
      case TSetC => "Clear T and put this instruction's address in t."
      case RSetT => "Move T into R."
      case CSetT => "Jump to address t. Drop T."
      case TSetW => "Replace T with the memory operand that t refers to."
      case YClr  => "Set Y to 0. Drop T."
      case WSetS => "Store S in the memory cells that t refers to. Drop T."
      case SMT   => "Multiply S by T, trit by trit. Drop T."
      case YSetT => "Move T into Y."
      case SAT   => "Add T to S trit by trit, without carries. Drop T."
      case SSubT => "Subtract T from S. Drop T."
      case TDN   => "Negate T."
      case SAddT => "Add T to S. Drop T."
      case LBT   => "Set the pair S:Y to S × 3¹⁸ + T × R × 3². Drop T."
      case LMulT => "Copy S into R, then set the pair S:Y to T × R × 3². Drop T."
      case LHT   => "Add T × R × 3² to the pair S:Y. Drop T."

  private def special(op: SpecialOp): String =
    import SpecialOp.*
    op match
      case CG1 | CG2 | CG3 => s"Push a value read from channel ${number(op)}."
      case CF1 | CF2 | CF3 => s"Copy a page from drum ${number(op)} into the RAM page named in T. Drop T."
      case LQ1 | LQ2 | LQ3 => s"Choose the page on drum ${number(op)} from T."
      case CP              => "Push the stack pointer."
      case EXP             => "Swap the stack pointer with the reserve one."
      case LP              => "Load the stack pointer from T."
      case CMC             => "Push cb, then swap cb and cc."
      case RMC             => "Return from the system call."
      case LMC             => "Move cb into cc and T into cb."
      case LH1 | LH2 | LH3 =>
        s"Move the page number in T into page register h[${signed(number(op) - 2)}]."
      case LU1 | LU2 | LU3 => s"Load channel ${number(op)}'s control register from t. Drop T."
      case LF1 | LF2 | LF3 => s"Copy the page named in T to drum ${number(op)}."
      case LG1 | LG2 | LG3 => s"Write T to channel ${number(op)}. Drop T."

  private def number(op: SpecialOp): Int = op.mnemonic.last.asDigit

  /** A symbol to put in a line of text; `□` if it prints nothing. */
  def symbol(t: Tryte): Char = Symbols.character(t).filter(c => c == ' ' || !c.isWhitespace).getOrElse('□')

  /** A change made by hand, such as `T = 10`. */
  def edit(e: Edit): String = e match
    case Edit.SetStack(0, w)           => s"T = ${word(w)}"
    case Edit.SetStack(1, w)           => s"S = ${word(w)}"
    case Edit.SetStack(depth, w)       => s"stack word ${depth + 1} = ${word(w)}"
    case Edit.SetR(w)                  => s"R = ${word(w)}"
    case Edit.SetY(w)                  => s"Y = ${word(w)}"
    case Edit.SetE(t)                  => s"e = ${decimal(t.toInt)}"
    case Edit.SetMemory(page, addr, t) =>
      s"page ${signed(page)}, address ${signed(addr)} = ${decimal(t.toInt)}"
    case Edit.AddInput(channel, rows) => s"“${rows.map(row => symbol(TapeRow.toTryte(row))).mkString}” sent to channel ${device(channel)}"

  /** The original run is branch 0. */
  def branch(n: Int): String = if n == 0 then "Original run" else s"Branch $n"

  def fault(f: Fault): String = f match
    case Fault.StackUnderflow     => "The instruction needed more words than the stack holds."
    case Fault.StackOverflow      => "The stack is full: its page has no room for another word."
    case Fault.PageFault          => "The instruction used an address or a page that doesn't exist."
    case Fault.ReadOnlyPage       => "The instruction tried to write to read-only memory."
    case Fault.Overflow           => "The result is too large for its register."
    case Fault.BadJump(offset)    => s"The jump target ${signed(offset)} is outside the page."
    case Fault.BadReference       => "t doesn't hold a reference to memory."
    case Fault.PcOverrun          => "The program ran past the end of its page."
    case Fault.IllegalInMode(op)  => s"The current mode doesn't allow this instruction ($op)."
    case Fault.ChannelEmpty(chan) => s"Channel ${device(chan)} has no input waiting."
