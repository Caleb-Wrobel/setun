package setun.web

import com.raquo.laminar.api.L.*
import setun.machine.asm.TextProgram

/** What a stretch of memory is for. Each role has one color, used wherever
  * it appears on the page: the editor, the registers and memory.
  */
enum Role(val name: String):
  case Program extends Role("program") // instructions, and the constants they push
  case Data extends Role("data")       // cells that `data` and `word` lines fill
  case Stack extends Role("stack")     // operand stack words in use

object Role:
  /** What the program put at `addr` on `page`, if anything. */
  def assembled(program: TextProgram, page: Int, addr: Int): Option[Role] =
    program.pages.find(_.program.pageIndex == page).flatMap: p =>
      if p.instructions(addr) || p.constants(addr) then Some(Program)
      else Option.when(p.lines.contains(addr))(Data)

  /** What the cell at `addr` on `page` holds now. */
  def ofCell(s: Session, page: Int, addr: Int): Option[Role] =
    if s.machine.stackPage == page && addr < stackEnd(s) then Some(Stack)
    else assembled(s.program, page, addr)

  def ofPage(s: Session, page: Int): Option[Role] =
    if s.machine.stackPage == page then Some(Stack)
    else Option.when(s.program.pages.exists(_.program.pageIndex == page))(Program)

  /** The first address past the stack words in use. Slot k fills 3k−1 … 3k+1,
    * and the stack pointer names the next free slot.
    */
  def stackEnd(s: Session): Int = 3 * Show.address(s.machine.pa) - 1

  /** The labels in the program's text, by what they point at. */
  def ofLabels(program: TextProgram): Map[String, Role] =
    (for
      p <- program.pages.map(_.program)
      (label, addr) <- p.labels
      role <- assembled(program, p.pageIndex, addr)
    yield label -> role).toMap

  /** The CSS class that gives an element its role's color. */
  def color(role: Option[Role]): Modifier[HtmlElement] =
    role.map(r => cls := s"is-${r.name}")
