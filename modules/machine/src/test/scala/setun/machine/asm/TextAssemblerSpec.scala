package setun.machine.asm

import setun.core.*
import setun.core.dsl.*
import setun.machine.*
import Asm.*

class TextAssemblerSpec extends munit.FunSuite:

  private def assemble(source: String): TextProgram =
    TextAssembler.assemble(source).fold(errors => fail(errors.mkString("\n")), identity)

  private def errors(source: String): List[(Int, String)] =
    TextAssembler.assemble(source).left.getOrElse(Nil).map(e => (e.line, e.message))

  /** The text builds the same page as the DSL. */
  private def same(source: String)(body: AsmBuilder ?=> Unit)(using munit.Location): Unit =
    assertEquals(assemble(source).first.program.page, Asm.page(5)(body).page)

  private def firstTryte(line: String): Tryte = assemble(line).first.program.page.head

  test("every mnemonic assembles to its instruction, in either case"):
    for op <- BasicOp.values; text <- List(op.mnemonic, op.mnemonic.toLowerCase) do
      assertEquals(firstTryte(text), Instruction.encode(op))
    for op <- SpecialOp.values; text <- List(op.mnemonic, op.mnemonic.toLowerCase) do
      assertEquals(firstTryte(text), Instruction.encode(op))
    for n <- -13 to 13 do assertEquals(firstTryte(s"macro $n"), Instruction.encodeMacro(n))

  test("every tryte can be written as data, in decimal and in ternary"):
    for n <- Tryte.MinValue to Tryte.MaxValue do
      val t = Tryte.fromInt(n)
      val page = assemble(s"data $n, 0t$t\nS+T").first.program.page
      assertEquals(page.take(2), Vector(t, t))

  test("every memory cell can be pushed"):
    for
      (name, register) <- List("" -> Trit.Z, "h-" -> Trit.N, "h0" -> Trit.Z, "h+" -> Trit.P)
      length <- 1 to 3
      if !(length == 2 && register == Trit.Z)
      addr <- Memory.MinAddr to Memory.MaxAddr
    do assertEquals(firstTryte(s"push $name[$addr:$length]"), Asm.ref(length, register, addr))
    assertEquals(firstTryte("push [7]"), Asm.ref(1, Trit.Z, 7))

  test("pushes and jumps build what the DSL builds"):
    same("""push 5
           |push 100000
           |push -5          ; a comment
           |push t=16
           |push ref [2:3]
           |back: jump on
           |jump back if negative
           |jump back if zero
           |jump back if positive
           |on: S+T""".stripMargin):
      push(const(5))
      push(const(100_000))
      push(const(-5))
      push(constSenior(16))
      push(constSenior(Asm.ref(3, Trit.Z, 2).toInt))
      label("back")
      jump("on")
      jumpIfNeg("back")
      jumpIfZero("back")
      jumpIfPos("back")
      label("on")
      op(BasicOp.SAddT)

  test("org, data and words build what the DSL builds"):
    same("""S+T
           |org 0
           |data 1, -2, ref [3]
           |word 100000, 7""".stripMargin):
      op(BasicOp.SAddT)
      data(0, Seq(1.bt, (-2).bt, Asm.ref(1, Trit.Z, 3)))
      word(3, 100_000L.bw)
      word(6, 7L.bw)

  test("a label stands for its address, also before it is defined"):
    same("push [x]\npush t=x\npush x\norg 10\nx: data 9"):
      raw(Asm.ref(1, Trit.Z, 10))
      push(constSenior(10))
      push(const(10))
      data(10, Seq(9.bt))

  test("the real minus sign that the page shows is accepted"):
    assertEquals(assemble("push −5").first.program.page, assemble("push -5").first.program.page)

  test("a program starts at its first instruction and ends after its last one"):
    val p = assemble("x: data 5\npush [x]\nTDN\norg 20\ndata 1")
    assertEquals(p.boot.cOffset, -39)
    assertEquals(p.end, (5, -37))
    val out = Machine.run(p.boot, 2)
    assertEquals(out.fault, None)
    assertEquals(out.operands, List((-5L).bw))

  test("the label 'end' moves the end"):
    assertEquals(assemble("TDN\nend: TDN").end, (5, -39))

  test("each address knows its source line"):
    val p = assemble("; title\n\nstart:\n  push 5\n  jump start\norg 3\ndata 1, 2")
    assertEquals(p.first.lines, Map(-40 -> 4, -39 -> 5, -38 -> 5, 3 -> 7, 4 -> 7))
    assertEquals(p.first.instructions, Set(-40, -39, -38))
    assertEquals(p.first.constants, Set(37, 38, 39, 40)) // 5, and the word that holds start
    assertEquals(p.lineAt(5, -38), Some(5))
    assertEquals(p.lineAt(6, -38), None)

  test("a program can have several pages, each with its own labels"):
    val p = assemble("""mode user
                       |page 7
                       |x: macro 0
                       |page -13
                       |org -27
                       |data 7
                       |org -13
                       |x: LG2
                       |RMC""".stripMargin)
    assertEquals(p.pages.map(_.program.pageIndex), List(7, -13))
    assertEquals(p.pages.map(_.program.labels("x")), List(-40, -13))
    val out = Machine.run(p.boot, 3)
    assertEquals(out.fault, None)
    assertEquals((out.cPage, out.cOffset, out.c1), (7, -39, Trit.N))
    assertEquals(out.channels(Trit.Z).output.map(_.trytes._1), Vector(7.bt))

  test("every unreadable line is reported with its number"):
    val bad = List(
      "FOO", "S+T 5", "push", "push 999999999", "push t=365", "push [41]", "push [1:4]", "push h+5",
      "data", "data 365", "data 1,,2", "word x", "page 14", "page", "org 41", "macro 14",
      "mode fast", "jump", "jump 5", "jump x if big", "1x: S+T", "push 0t+2",
    )
    assertEquals(errors(("S+T" :: bad).mkString("\n")).map(_._1), (2 to bad.length + 1).toList)

  test("messages say what was expected"):
    assertEquals(errors("FOO"), List((1, "'FOO' is not an instruction.")))
    assertEquals(errors("S+T 5"), List((1, "S+T takes nothing after it.")))
    assertEquals(errors("data 400"), List((1, "400 is too large for a tryte, which goes from -364 to 364.")))

  test("label mistakes are reported together, in order"):
    assertEquals(
      errors("a: jump b\npush [c]\na: TDN"),
      List(
        (1, "There is no label 'b' on page 5."),
        (2, "There is no label 'c' on page 5."),
        (3, "The label 'a' is already on line 1."),
      ),
    )

  test("page mistakes are reported on the line that made them"):
    assertEquals(errors("TDN\npage 5\nTDN").map(_._1), List(2))
    assertEquals(errors("mode user\nmode user\nTDN").map(_._1), List(2))
    assertEquals(errors("").map(_._1), List(1))
    assertEquals(errors("page 6\ndata 1").map(_._1), List(1))

  test("a page that is too full is reported once, where it overflows"):
    assertEquals(errors("TDN\n" * 82), List((82, "Code ran into the constant pool.")))
    assertEquals(errors("TDN\norg -40\nTDN"), List((3, "Address -40 is already filled.")))
    assertEquals(errors("push [0:2]").map(_._1), List(1))

  test("the last address of a page can be filled"):
    assertEquals(assemble("TDN\norg 40\ndata 1").first.program.page.last, 1.bt)
    assertEquals(assemble("TDN\n" * 81).first.instructions.size, 81)
