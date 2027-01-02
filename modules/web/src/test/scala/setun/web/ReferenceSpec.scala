package setun.web

import setun.machine.Instruction

class ReferenceSpec extends munit.FunSuite:
  test("the card lists all 54 operations under the codes the machine decodes"):
    val entries = Reference.basic ++ Reference.special
    assertEquals(entries.map(_.code).distinct.length, 54)
    for e <- entries do
      assertEquals(Show.mnemonic(Instruction.decode(e.code)), e.mnemonic)
      assert(e.meaning.nonEmpty)
