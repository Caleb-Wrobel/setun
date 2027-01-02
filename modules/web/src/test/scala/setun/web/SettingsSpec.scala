package setun.web

class SettingsSpec extends munit.FunSuite:
  test("every theme and every set of closed sections survives storing"):
    for theme <- Theme.values; closed <- Panel.values.toSet.subsets() do
      val s = Settings(theme, closed)
      assertEquals(Settings.read(Some(theme.id), Some(Settings.closedText(s))), s)

  test("unknown or missing settings fall back to an open page in the device's colors"):
    assertEquals(Settings.read(None, None), Settings())
    assertEquals(Settings.read(Some("sepia"), Some("io drums")), Settings(closed = Set(Panel.Io)))

  test("a section closes and opens again on its own"):
    for p <- Panel.values do
      val closed = Settings().toggle(p)
      assertEquals(closed.closed, Set(p))
      assertEquals(closed.toggle(p), Settings())
