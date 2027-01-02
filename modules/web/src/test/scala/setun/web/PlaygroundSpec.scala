package setun.web

import setun.core.*
import NumberCard.Box

class PlaygroundSpec extends munit.FunSuite:
  private val trytes = (Tryte.MinValue to Tryte.MaxValue).map(n => Playground(Tryte.fromInt(n)))
  private def word(n: Long) = Playground(Word.fromLong(n).trits)

  test("the places add up to the number, and so does the sum in words"):
    for p <- trytes do
      assertEquals(p.places.map(_.part).sum, p.value)
      val terms = p.sum.replace(" − ", " -").replace(" + ", " ").replace('−', '-').split(' ').map(_.toLong)
      assertEquals(terms.sum, p.value, p.sum)
    assertEquals(Playground(Tryte.fromInt(15)).sum, "27 − 9 − 3")
    assertEquals(Playground(Tryte.fromInt(-15)).sum, "−27 + 9 + 3")

  test("a digit can be picked in any place, and changes nothing else"):
    for p <- trytes; place <- p.places; t <- Trit.values do
      val after = p.set(place.exponent, t)
      assertEquals(after.value, p.value - place.part + t.value * place.worth)

  test("a digit that is turned three times is back where it was"):
    for p <- trytes; place <- p.places do
      val turns = List.iterate(p, 4)(_.turn(place.exponent))
      assertEquals(turns.take(3).map(_.value).toSet.size, 3)
      assertEquals(turns.last, p)

  test("negating turns every digit over"):
    for p <- trytes do
      assertEquals(p.negate.value, -p.value)
      assertEquals(p.negate.trits, p.trits.map(-_))

  test("adding 1 stops at the largest number"):
    for p <- trytes; n <- List(-1, 1) do
      val fits = math.abs(p.value + n) <= Tryte.MaxValue
      assertEquals(p.canAdd(n), fits)
      assertEquals(p.add(n).value, if fits then p.value + n else p.value)

  test("every number can be typed, and the field keeps the text as typed"):
    for p <- trytes; text <- List(p.value.toString, p.text, Show.signed(p.value.toInt)) do
      val typed = Playground(Tryte.Zero).enter(text)
      assertEquals(typed.value, p.value)
      assertEquals(typed.text, text)
      assertEquals(typed.problem, None)
      assertEquals(typed.negate.text, Show.decimal(-p.value))

  test("text that isn't a number in range leaves the digits alone"):
    val p = Playground(Tryte.fromInt(15))
    for text <- List("365", "-365", "ten", "1.5", "99999999999999999999") do
      assertEquals(p.enter(text).value, 15L)
      assert(p.enter(text).problem.exists(_.startsWith("The number must be")), text)
    for text <- List("", "-", "−", "+") do assertEquals(p.enter(text).problem, None)

  test("a word shows its last six digits until the others count"):
    for n <- List(0L, 364L, -364L) do
      assertEquals(word(n).shown.length, 6)
      assertEquals(word(n).copy(showAll = true).shown.length, 18)
    for n <- List(365L, -365L, Word.MaxValue) do
      assert(!word(n).canShorten)
      assertEquals(word(n).shown.length, 18)
    assert(trytes.forall(p => !p.canShorten && p.shown.length == 6))

  test("the converter's scale is always level"):
    for p <- trytes do
      val s = Converter.scale(p)
      val (minus, plus) = (s.minus.map(_.worth).sum, s.plus.map(_.worth).sum)
      if s.number >= 0 then assertEquals(minus + s.number, plus) else assertEquals(minus, plus - s.number)

  test("the card stays on the page and off the value, wherever that is"):
    for page <- List(390.0, 1024.0, 1440.0); card <- List(360.0, 1000.0) if card < page - 24; left <- 0 to (page - 50).toInt by 10 do
      val value = Box(left, 100, 50, 20)
      val (x, y) = NumberCard.place(value, card, page)
      assert(x >= 12 && x + card <= page - 12, s"$page $card $left: $x")
      assert(y >= 120 || x >= left + 50 || x + card <= left, s"$page $card $left: $x, $y")
