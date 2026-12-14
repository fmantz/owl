// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

class ThemeSuite extends munit.FunSuite:
  private val modes: List[(String, Colour => Int)] =
    List("rgb" -> (_.rgb), "256" -> (_.ansi256), "16" -> (_.ansi16))

  private val usedColours: List[Colour] = Role.values.toList.flatMap(r => List(Theme(r).fg, Theme(r).bg)).distinct

  /** The rgb value of an xterm colour index from the 6x6x6 cube (16–231) or the grey ramp (232–255). */
  private def xterm256(i: Int): Int =
    if i >= 232 then
      val v = 8 + 10 * (i - 232)
      v << 16 | v << 8 | v
    else
      val levels = Vector(0, 0x5f, 0x87, 0xaf, 0xd7, 0xff)
      val n = i - 16
      levels(n / 36) << 16 | levels(n / 6 % 6) << 8 | levels(n % 6)

  test("every role has a style whose text differs from its background in every colour mode"):
    for
      role <- Role.values
      (mode, index) <- modes
    do
      val style = Theme(role)
      assertNotEquals(index(style.fg), index(style.bg), s"$role in mode $mode")

  test("the background is MC blue"):
    assertEquals(Theme.background, Colour(0x0000af, 19, 4))
    assertEquals(Theme(Role.Normal).bg, Theme.background)
    assertEquals(Theme(Role.Border).bg, Theme.background)

  test("each 256-colour index is exactly the rgb colour, avoiding the configurable first 16"):
    for c <- usedColours do
      assert(c.ansi256 >= 16 && c.ansi256 <= 255, c)
      assertEquals(xterm256(c.ansi256), c.rgb, f"$c: index ${c.ansi256} is #${xterm256(c.ansi256)}%06x")

  test("16-colour fallbacks are valid ANSI indices"):
    for c <- usedColours do assert(c.ansi16 >= 0 && c.ansi16 <= 15, c)

  test("styles follow the spec colour table"):
    assertEquals(Theme(Role.Selection), Style(Colour.Black, Colour.Cyan))
    assertEquals(Theme(Role.Input), Style(Colour.Black, Colour.Cyan))
    assertEquals(Theme(Role.MenuKey), Style(Colour.Black, Colour.Cyan))
    assert(Theme(Role.Heading).bold)
    assert(Theme(Role.TitleActive).bold)
    assert(!Theme(Role.Title).bold)
    assert(Theme(Role.LegendActive).bold)
    assertEquals(Theme(Role.LegendActive).fg, Colour.Yellow)
    assertEquals(Theme(Role.Dialog).bg, Colour.LightGrey)
    assertEquals(Theme(Role.DialogFrame).bg, Colour.LightGrey)
    assertEquals(Theme(Role.DialogDangerFrame).fg.ansi16, 1)
    assertEquals(Theme(Role.MenuLabelDim).fg, Colour.Grey)
    assertEquals(Theme(Role.Disabled).fg, Colour.Grey)

  test("meter thresholds: below 50 low, 50 to 80 mid, above 80 high"):
    assertEquals(Theme.meter(0), Role.MeterLow)
    assertEquals(Theme.meter(49.9), Role.MeterLow)
    assertEquals(Theme.meter(50), Role.MeterMid)
    assertEquals(Theme.meter(80), Role.MeterMid)
    assertEquals(Theme.meter(80.1), Role.MeterHigh)
    assertEquals(Theme.meter(100), Role.MeterHigh)
    assertEquals(Theme.meter(250), Role.MeterHigh)
    assertEquals(Theme.meter(-5), Role.MeterLow)
    assertEquals(Theme.meter(Double.NaN), Role.MeterLow)

  test("meter colours stay distinguishable in every colour mode"):
    for (mode, index) <- modes do
      val fgs = List(Role.MeterLow, Role.MeterMid, Role.MeterHigh).map(r => index(Theme(r).fg))
      assertEquals(fgs.distinct.size, 3, s"mode $mode")

  test("HTTP methods map to their badge roles, case-insensitively"):
    assertEquals(Theme.method("GET"), Role.MethodGet)
    assertEquals(Theme.method("get"), Role.MethodGet)
    assertEquals(Theme.method("POST"), Role.MethodPost)
    assertEquals(Theme.method("Put"), Role.MethodPut)
    assertEquals(Theme.method("PATCH"), Role.MethodPatch)
    assertEquals(Theme.method("delete"), Role.MethodDelete)
    assertEquals(Theme.method("HEAD"), Role.MethodOther)
    assertEquals(Theme.method("OPTIONS"), Role.MethodOther)
    assertEquals(Theme.method(""), Role.MethodOther)

  test("method badge colours are distinct in every colour mode"):
    val badges = List(Role.MethodGet, Role.MethodPost, Role.MethodPut, Role.MethodPatch, Role.MethodDelete)
    for (mode, index) <- modes do assertEquals(badges.map(r => index(Theme(r).fg)).distinct.size, 5, s"mode $mode")

  test("HTTP status codes map to their class"):
    assertEquals(Theme.httpStatus(200), Role.Http2xx)
    assertEquals(Theme.httpStatus(204), Role.Http2xx)
    assertEquals(Theme.httpStatus(299), Role.Http2xx)
    assertEquals(Theme.httpStatus(301), Role.Http3xx)
    assertEquals(Theme.httpStatus(304), Role.Http3xx)
    assertEquals(Theme.httpStatus(404), Role.Http4xx)
    assertEquals(Theme.httpStatus(499), Role.Http4xx)
    assertEquals(Theme.httpStatus(500), Role.Http5xx)
    assertEquals(Theme.httpStatus(503), Role.Http5xx)
    assertEquals(Theme.httpStatus(101), Role.Normal)
    assertEquals(Theme.httpStatus(600), Role.Normal)
    assertEquals(Theme.httpStatus(0), Role.Normal)

  test("status levels map to roles and carry a symbol besides the colour"):
    assertEquals(Theme.status(StatusLevel.Info), Role.Normal)
    assertEquals(Theme.status(StatusLevel.Ok), Role.StatusOk)
    assertEquals(Theme.status(StatusLevel.Warn), Role.StatusWarn)
    assertEquals(Theme.status(StatusLevel.Error), Role.StatusError)
    assertEquals(StatusLevel.values.map(_.symbol).toList, List("", "✓", "!", "✗"))
