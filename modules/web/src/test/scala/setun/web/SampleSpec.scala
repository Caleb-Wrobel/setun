package setun.web

class SampleSpec extends munit.FunSuite:
  test("the sample program runs cleanly and leaves 12 in T"):
    val m = Sample.result
    assertEquals(m.fault, None)
    assertEquals(m.operands.map(_.toLong), List(12L))
