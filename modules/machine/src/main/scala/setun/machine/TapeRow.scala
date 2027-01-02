package setun.machine

import setun.core.*
import Trit.{N, Z, P}

/** One row of punched tape, which is how the I/O channels carry a symbol:
  * seven bits, lowest first, each a position that is punched or not.
  *
  * Inside the machine the same symbol is a tryte. Positions 1–6 are its
  * trits from last to first: not punched is 0, and punched is + if position
  * 7 is punched as well, − if it isn't. So a row can't hold a tryte with
  * both + and −. (Brusentsov, Zhogolev and Maslov, the general description
  * of the Setun-70 in docs/setun-70, page 11.)
  */
object TapeRow:
  private val Positions = 0 until Tryte.Width
  private val Seventh = 1 << Tryte.Width

  def toTryte(row: Int): Tryte =
    val punched = if (row & Seventh) != 0 then P else N
    Tryte(Positions.reverse.map(i => if (row & (1 << i)) != 0 then punched else Z).toVector)

  /** The row for a tryte; position 7 is punched if the tryte has no −. */
  def fromTryte(t: Tryte): Int =
    val holes = t.trits.reverse.zipWithIndex.collect { case (trit, i) if trit != Z => 1 << i }.sum
    if t.trits.contains(N) then holes else holes | Seventh
