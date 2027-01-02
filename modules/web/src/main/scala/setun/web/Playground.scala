package setun.web

import setun.core.*

/** One digit of a number and the place it is in, counted from the right. */
final case class Place(trit: Trit, exponent: Int):
  /** What a + here adds. */
  val worth: Long = List.fill(exponent)(3L).product
  /** What the digit adds to the number. */
  def part: Long = trit.value * worth
  /** The worth, short enough to go above a digit. */
  def label: String =
    if worth < 1000 then worth.toString
    else "3" + exponent.toString.map(c => "⁰¹²³⁴⁵⁶⁷⁸⁹"(c.asDigit))

/** A number to play with, by its digits or in decimal. It starts as a copy of
  * a value, and never changes the machine.
  *
  * @param typed   the text in the decimal field, from typing until the number
  *                is changed in another way
  * @param showAll whether a word shows its first twelve digits when they are all 0
  */
final case class Playground(trits: Vector[Trit], typed: Option[String] = None, showAll: Boolean = false):
  import Playground.Short

  def value: Long = Trits.toLong(trits)
  def limit: Long = Trits.maxValue(trits.length)

  def places: List[Place] = trits.reverse.zipWithIndex.map(Place(_, _)).reverse.toList
  /** Whether some of the digits can be left out, because they are all 0. */
  def canShorten: Boolean = trits.dropRight(Short).nonEmpty && trits.dropRight(Short).forall(_ == Trit.Z)
  /** The places to show. */
  def shown: List[Place] = if canShorten && !showAll then places.takeRight(Short) else places

  def set(exponent: Int, trit: Trit): Playground =
    changed(trits.updated(trits.length - 1 - exponent, trit))

  /** Go to the next digit in the order 0, +, −. */
  def turn(exponent: Int): Playground =
    val next = trits(trits.length - 1 - exponent) match
      case Trit.Z => Trit.P
      case Trit.P => Trit.N
      case Trit.N => Trit.Z
    set(exponent, next)

  def negate: Playground = changed(Trits.negate(trits))

  def canAdd(n: Int): Boolean = math.abs(value + n) <= limit
  def add(n: Int): Playground =
    if canAdd(n) then changed(Trits.fromLong(value + n, trits.length)) else this

  /** Take the number as it is typed. Text that isn't one leaves the digits alone. */
  def enter(text: String): Playground =
    val digits = read(text).fold(_ => trits, Trits.fromLong(_, trits.length))
    copy(trits = digits, typed = Some(text))

  def text: String = typed.getOrElse(Show.decimal(value))

  /** What is wrong with the typed text. A number that has yet to start is no mistake. */
  def problem: Option[String] =
    typed.filterNot(t => Set("", "-", "−", "+")(t.trim)).flatMap(read(_).left.toOption)

  private def read(text: String): Either[String, Long] = EditForm.number("The number", text, limit)
  private def changed(to: Vector[Trit]): Playground = copy(trits = to, typed = None)

  /** The digits that count, as a sum: `27 − 9 − 3`. */
  def sum: String =
    places.filter(_.trit != Trit.Z) match
      case Nil => "0"
      case first :: rest =>
        Show.decimal(first.part) + rest.map(p => (if p.part < 0 then " − " else " + ") + p.worth).mkString

object Playground:
  /** A tryte's digits, which is as many as a small number needs. */
  val Short = Tryte.Width

  def apply(value: Tryte): Playground = Playground(value.trits)
