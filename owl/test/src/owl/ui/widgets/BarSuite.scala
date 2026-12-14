// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Role, ScreenBuffer, Theme}

class BarSuite extends munit.FunSuite:
  private def filled(s: String): Int = s.count(_ == '█')

  test("0, 50 and 100 percent give empty, half and full bars of the full width"):
    assertEquals(Bar.text(10, 0), " " * 10)
    assertEquals(Bar.text(10, 0.5), "█████     ")
    assertEquals(Bar.text(10, 1), "█" * 10)
    for f <- List(0.0, 0.25, 0.5, 0.99, 1.0) do assertEquals(Bar.text(10, f).length, 10)

  test("the remainder is drawn as a partial block in eighths"):
    assertEquals(Bar.text(4, 1.0 / 32), "▏   ")
    assertEquals(Bar.text(4, 2.0 / 32), "▎   ")
    assertEquals(Bar.text(4, 3.0 / 32), "▍   ")
    assertEquals(Bar.text(4, 4.0 / 32), "▌   ")
    assertEquals(Bar.text(4, 5.0 / 32), "▋   ")
    assertEquals(Bar.text(4, 6.0 / 32), "▊   ")
    assertEquals(Bar.text(4, 7.0 / 32), "▉   ")
    assertEquals(Bar.text(4, 8.0 / 32), "█   ")
    assertEquals(Bar.text(4, 0.42), "█▋  ")

  test("the bar grows with the fraction"):
    val lengths = (0 to 100).map(p => filled(Bar.text(20, p / 100.0)))
    assertEquals(lengths, lengths.sorted)

  test("fractions are clamped, NaN is empty, width 0 is nothing"):
    assertEquals(Bar.text(5, -0.5), "     ")
    assertEquals(Bar.text(5, 7), "█████")
    assertEquals(Bar.text(5, Double.NaN), "     ")
    assertEquals(Bar.text(0, 0.5), "")
    assertEquals(Bar.text(-2, 0.5), "")

  test("the default role follows the meter thresholds"):
    def styleOf(f: Double) =
      val buf = ScreenBuffer(10, 1)
      Bar.draw(buf, 0, 0, 10, f)
      buf.styleAt(0, 0)
    assertEquals(styleOf(0.2), Theme(Role.MeterLow))
    assertEquals(styleOf(0.5), Theme(Role.MeterMid))
    assertEquals(styleOf(0.8), Theme(Role.MeterMid))
    assertEquals(styleOf(0.81), Theme(Role.MeterHigh))

  test("draw uses a role override and stays inside its width"):
    val buf = ScreenBuffer(8, 1)
    Bar.draw(buf, 1, 0, 4, 0.9, Some(Role.Selection))
    assertEquals(buf.lines(0), " ███▋   ")
    assertEquals(buf.styleAt(1, 0), Theme(Role.Selection))
    assertEquals(buf.styleAt(4, 0), Theme(Role.Selection))
    assertEquals(buf.styleAt(5, 0), Theme(Role.Normal))

  test("meter draws label, brackets, bar and percentage"):
    val buf = ScreenBuffer(20, 1)
    Bar.meter(buf, 0, 0, 20, "CPU0", 0.42)
    assertEquals(buf.lines(0), "CPU0 [███▍      42%]")
    assertEquals(buf.styleAt(6, 0), Theme(Role.MeterLow))
    assertEquals(buf.styleAt(0, 0), Theme(Role.Normal))
    assertEquals(buf.styleAt(18, 0), Theme(Role.Normal))
    assertEquals(buf.styleAt(19, 0), Theme(Role.Normal))

  test("meter at 100 percent and with its own text"):
    val buf = ScreenBuffer(20, 2)
    Bar.meter(buf, 0, 0, 20, "CPU1", 1.0)
    assertEquals(buf.lines(0), "CPU1 [████████ 100%]")
    assertEquals(buf.styleAt(6, 0), Theme(Role.MeterHigh))
    Bar.meter(buf, 0, 1, 20, "Mem", 0.5, Some("2.0G/4.0G"))
    assertEquals(buf.lines(1), "Mem [██   2.0G/4.0G]")
    assertEquals(buf.styleAt(5, 1), Theme(Role.MeterMid))

  test("on narrow meters the text goes before the bar does"):
    val buf = ScreenBuffer(10, 1)
    Bar.meter(buf, 0, 0, 10, "", 0.5)
    assertEquals(buf.lines(0), "[█▌   50%]")
    val narrow = ScreenBuffer(8, 1)
    Bar.meter(narrow, 0, 0, 8, "C", 1.0)
    assertEquals(narrow.lines(0), "C [████]")
