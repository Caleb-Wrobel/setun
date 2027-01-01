package setun.machine.asm

import setun.core.*
import setun.machine.*

/** Reads one line of assembly text. Every method returns either what it
  * read or a message saying what is wrong.
  */
private[asm] object LineParser:
  private type Parsed[A] = Either[String, A]

  private val Labelled = raw"([A-Za-z]\w*)\s*:(.*)".r
  private val Name = raw"([A-Za-z]\w*)".r
  private val Decimal = raw"([+-]?\d+)".r
  private val Ternary = raw"0t([-0+]+)".r
  private val Senior = raw"t\s*=(.*)".r
  private val Reference = raw"ref\s+(.*)".r
  private val InBrackets = raw"(?:h([-0+]))?\[([^:\]]*)(?::([^\]]*))?\]".r

  private val mnemonics: Map[String, Statement] =
    (BasicOp.values.map(op => op.mnemonic -> Statement.Basic(op)) ++
      SpecialOp.values.map(op => op.mnemonic -> Statement.Special(op))).toMap

  def parse(number: Int, line: String): Either[SourceError, SourceLine] =
    // the page shows negative numbers with a real minus sign, so take those too
    val text = line.takeWhile(_ != ';').replace('−', '-').trim
    val (label, rest) = text match
      case Labelled(name, rest) => (Some(name), rest.trim)
      case _                    => (None, text)
    val parsed = if rest.isEmpty then Right(None) else statement(rest).map(Some(_))
    parsed match
      case Right(s)      => Right(SourceLine(number, label, s))
      case Left(message) => Left(SourceError(number, message))

  private def statement(text: String): Parsed[Statement] =
    val (keyword, afterKeyword) = text.span(!_.isWhitespace)
    val rest = afterKeyword.trim
    keyword.toLowerCase match
      case "page"  => number(rest, "a page number", 13).map(n => Statement.Page(n.toInt))
      case "org"   => number(rest, "an address", Memory.MaxAddr).map(n => Statement.Org(n.toInt))
      case "macro" => number(rest, "a macro number", 13).map(n => Statement.Macro(n.toInt))
      case "mode"  => mode(rest)
      case "data"  => list(rest)(tryte).map(Statement.Trytes(_))
      case "word"  => list(rest)(number(_, "a word", Word.MaxValue)).map(Statement.Words(_))
      case "push"  => push(rest)
      case "jump"  => jump(rest)
      case _       => operation(text, keyword)

  private def operation(text: String, keyword: String): Parsed[Statement] =
    def find(s: String) = mnemonics.get(s.toUpperCase)
    find(text.filterNot(_.isWhitespace)) match
      case Some(op)                       => Right(op)
      case None if find(keyword).nonEmpty => Left(s"$keyword takes nothing after it.")
      case None                           => Left(s"'$text' is not an instruction.")

  private def mode(text: String): Parsed[Statement] = text.toLowerCase match
    case "user"   => Right(Statement.Mode(Trit.N))
    case "system" => Right(Statement.Mode(Trit.P))
    case _        => Left("The mode is either 'user' or 'system'.")

  private def push(text: String): Parsed[Statement] = text match
    case ""                         => Left("push needs something to push, such as 'push 5'.")
    case Senior(v)                  => value(v.trim, "t", Tryte.MaxValue).map(Statement.PushSenior(_))
    case Reference(c)               => cell(c).map(Statement.PushReference(_))
    case _ if text.contains('[')    => cell(text).map(Statement.PushCell(_))
    case _                          => value(text, "a word", Word.MaxValue).map(Statement.Push(_))

  private def jump(text: String): Parsed[Statement] =
    text.split(raw"\s+").toList match
      case List(Name(label))                  => Right(Statement.Jump(Condition.Always, label))
      case List(Name(label), "if", condition) =>
        condition.toLowerCase match
          case "negative" => Right(Statement.Jump(Condition.Negative, label))
          case "zero"     => Right(Statement.Jump(Condition.Zero, label))
          case "positive" => Right(Statement.Jump(Condition.Positive, label))
          case _          => Left("A jump can be 'if negative', 'if zero' or 'if positive'.")
      case _ => Left("jump needs a label, such as 'jump loop' or 'jump loop if positive'.")

  /** One item after `data`. */
  private def tryte(text: String): Parsed[Value | Cell] = text match
    case Reference(c) => cell(c)
    case _            => value(text, "a tryte", Tryte.MaxValue)

  /** `[addr]`, `[addr:length]`, and either one with a page register in front. */
  private def cell(text: String): Parsed[Cell] = text match
    case InBrackets(register, addr, length) =>
      for
        a <- value(addr.trim, "an address", Memory.MaxAddr)
        n <- Option(length).map(_.trim) match
          case None                  => Right(1)
          case Some("1" | "2" | "3") => Right(length.trim.toInt)
          case Some(other)           => Left(s"A length is 1, 2 or 3 trytes, not '$other'.")
      yield Cell(Option(register).fold(Trit.Z)(r => Trit.fromSymbol(r.head)), a, n)
    case _ => Left(s"'$text' is not a memory cell, such as '[total]' or 'h+[5:3]'.")

  private def value(text: String, what: String, max: Long): Parsed[Value] = text match
    case Name(label) => Right(Value.Label(label))
    case _           => number(text, what, max).map(Value.Number(_))

  /** A decimal or `0t` ternary number from −max to +max. */
  private def number(text: String, what: String, max: Long): Parsed[Long] =
    val read = text match
      case Decimal(digits) => Some(BigInt(digits))
      case Ternary(trits)  => Some(trits.foldLeft(BigInt(0))((n, c) => n * 3 + Trit.fromSymbol(c).value))
      case _               => None
    read match
      case None if text.isEmpty      => Left(s"This needs $what.")
      case None                      => Left(s"'$text' is not $what.")
      case Some(n) if n.abs > max    => Left(s"$text is too large for $what, which goes from -$max to $max.")
      case Some(n)                   => Right(n.toLong)

  private def list[A](text: String)(item: String => Parsed[A]): Parsed[List[A]] =
    val items = text.split(",", -1).toList.map(t => item(t.trim))
    items.collectFirst { case Left(message) => message }
      .toLeft(items.collect { case Right(a) => a })
