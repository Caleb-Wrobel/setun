package setun.web

class ShareLinkSpec extends munit.FunSuite:
  test("any text comes back from its link"):
    val lengths = (0 to 6).map("×".repeat(_)) ++ (0 to 6).map("x".repeat(_))
    for text <- Sample.all.map(_.source) ++ lengths ++ List("; Сетунь 𝟛\n\tpush 1", "a+b/c?d&e=f#g%20") do
      assertEquals(ShareLink.read(ShareLink.hash(text)), Some(text))

  test("a link only has characters that are safe wherever it is pasted"):
    val text = (0 to 0x4ff).map(_.toChar).mkString
    assert(ShareLink.hash(text).matches("#program=[A-Za-z0-9_-]+"))

  test("links that were already given out keep working"):
    assertEquals(ShareLink.read("#program=cHVzaCA1IDsgw5c"), Some("push 5 ; ×"))

  test("damaged links and other addresses hold no program"):
    for hash <- List("#program=a", "#program=cHVz aCA1", "#program=%20", "#other", "#", "") do
      assertEquals(ShareLink.read(hash), None)
