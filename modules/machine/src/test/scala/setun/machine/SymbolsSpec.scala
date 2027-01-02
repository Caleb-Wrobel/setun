package setun.machine

import setun.core.*

class SymbolsSpec extends munit.FunSuite:
  private val trytes = (Tryte.MinValue to Tryte.MaxValue).map(Tryte.fromInt)
  private def mixed(t: Tryte) = t.trits.contains(Trit.N) && t.trits.contains(Trit.P)

  test("a tape row holds every tryte without both signs, and every row reads as one"):
    for t <- trytes do assertEquals(TapeRow.toTryte(TapeRow.fromTryte(t)) == t, !mixed(t), t)
    for row <- 0 until 128 if row != 0 do // no holes at all is a second way to write 0
      assertEquals(TapeRow.fromTryte(TapeRow.toTryte(row)), row)

  test("every symbol fits on a tape row and can be typed"):
    val symbols = trytes.filter(Symbols.name(_).isDefined)
    assertEquals(symbols.length, 2 * 54 - 8) // the table has 54 rows, and 8 have one symbol
    for t <- symbols do
      assert(!mixed(t))
      Symbols.character(t).foreach(c => assertEquals(Symbols.tryte(c), Some(t)))

  test("codes agree with the table in the documents"):
    val samples = List('0' -> 364, ']' -> -364, '9' -> 336, ' ' -> 270, 'А' -> 121, 'W' -> -118, 'Я' -> 1, 'Q' -> -1)
    for (c, code) <- samples do assertEquals(Symbols.tryte(c).map(_.toInt), Some(code))

  test("small letters and Latin lookalikes can be typed too"):
    assertEquals("hello, Привет".map(Symbols.tryte).flatten.flatMap(Symbols.character).mkString, "НЕLLО, ПРИВЕТ")
    for c <- 'A' to 'Z' do assert(Symbols.tryte(c).isDefined, c)
    for c <- "Ъ#€" do assertEquals(Symbols.tryte(c), None)
