package setun.machine

import setun.core.*

/** The machine's symbol set, from docs/setun-70/Setun_70_Symbol_Set.pdf.
  * A symbol is a tryte whose trits that aren't 0 all have the same sign, so
  * that it fits on a `TapeRow`. The same holes make two symbols: one with
  * position 7 punched (the positive tryte) and one without (the negative).
  */
object Symbols:
  /** Magnitude, symbol for the positive tryte, symbol for the negative one. */
  private val Printed = """
    364 0 ]    121 А —    40 Р R
    363 1 ,    120 Б %    39 С S
    361 2 .    118 В W    37 Т ∨
    360 3 ⏨    117 Г G    36 У U
    355 4 ↑    112 Д D    31 Ф F
    354 5 (    111 Е :    30 Х <
    352 6 )    109 Ж V    28 Ц ≠
    351 7 ×    108 З Z    27 Ч ÷
    337 8 ;     94 И I    13 Ш ‘
    336 9 [     93 Й J    12 Щ ’
    334 + ␣     91 К ≤    10 Ы !
    333 - =     90 Л L     9 Ь ∧
    328 / >     85 М ≡     4 Э ≥
    256 ‾ _     84 Н N     3 Ю ◊
    255 * |     82 О ↴     1 Я Q
                81 П ⊃
  """

  private val Spacing = Map(283 -> '\r', 282 -> '\n', 273 -> '\t', 270 -> ' ')

  /** Symbols that only tell a printer what to do. */
  private val Commands =
    Map(280 -> "red ribbon", 279 -> "black ribbon", 274 -> "upper case", 271 -> "lower case")

  private val characters: Map[Int, Char] =
    val printed = Printed.trim.split("\\s+").grouped(3).flatMap: entry =>
      val magnitude = entry(0).toInt
      List(magnitude -> entry(1).head, -magnitude -> entry(2).head)
    Spacing ++ printed

  /** Letters that look the same in both alphabets are in the set once, as
    * Cyrillic ones; here they can be typed as Latin letters too.
    */
  private val lookalikes = "ABCEHKMOPTXY^'".zip("АВСЕНКМОРТХУ∧’").toMap

  private val codes: Map[Char, Int] =
    val own = characters.map(_.swap)
    own ++ lookalikes.map((typed, meant) => typed -> own(meant))

  /** The symbol a tryte stands for, if it prints one. */
  def character(t: Tryte): Option[Char] = characters.get(t.toInt)

  /** The symbol in words if it prints nothing, or else the symbol itself. */
  def name(t: Tryte): Option[String] = character(t) match
    case Some('\r') => Some("carriage return")
    case Some('\n') => Some("new line")
    case Some('\t') => Some("tab")
    case Some(' ')  => Some("space")
    case Some(c)    => Some(c.toString)
    case None       => Commands.get(t.toInt)

  /** The tryte for a character. There are no small letters in the set, so
    * they count as capitals.
    */
  def tryte(c: Char): Option[Tryte] = codes.get(c.toUpper).map(Tryte.fromInt)
