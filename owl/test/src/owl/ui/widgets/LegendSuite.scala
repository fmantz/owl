// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Theme}

class LegendSuite extends munit.FunSuite:
  private val features = Seq("Alt+1" -> "Files", "Alt+2" -> "Network", "Alt+3" -> "Processes", "Alt+4" -> "REST")

  test("snapshot: heading and one row per feature, the active one marked"):
    val buf = ScreenBuffer(22, 5)
    Legend.draw(buf, buf.rect, 1, features)
    assertEquals(
      buf.lines,
      Vector(
        "Legend                ",
        "  [Alt+1] Files       ",
        "→ [Alt+2] Network     ",
        "  [Alt+3] Processes   ",
        "  [Alt+4] REST        "
      )
    )

  test("the active feature is LegendActive, the others LegendNormal"):
    val buf = ScreenBuffer(22, 5)
    Legend.draw(buf, buf.rect, 1, features)
    assertEquals(buf.styleAt(0, 0), Theme(Role.Heading))
    assertEquals(buf.styleAt(0, 2), Theme(Role.LegendActive))
    assertEquals(buf.styleAt(10, 2), Theme(Role.LegendActive))
    assertEquals(buf.styleAt(16, 2), Theme(Role.LegendActive))
    assertEquals(buf.styleAt(17, 2), Theme(Role.Normal))
    for y <- List(1, 3, 4) do assertEquals(buf.styleAt(10, y), Theme(Role.LegendNormal), s"row $y")
    assertEquals(Theme(Role.LegendActive).fg, owl.ui.Colour.Yellow)
    assert(Theme(Role.LegendActive).bold)

  test("without a spare row the heading is left out; rows are cut to the width"):
    val buf = ScreenBuffer(16, 6)
    buf.put(0, 5, "garbage", Theme(Role.Selection))
    Legend.draw(buf, Rect(0, 1, 15, 4), 0, features)
    assertEquals(
      buf.lines,
      Vector(
        "                ",
        "→ [Alt+1] Files ",
        "  [Alt+2] Netw… ",
        "  [Alt+3] Proc… ",
        "  [Alt+4] REST  ",
        "garbage         "
      )
    )
    assertEquals(buf.styleAt(0, 1), Theme(Role.LegendActive))

  test("a short rect shows the first rows, an out-of-range active index marks nothing"):
    val buf = ScreenBuffer(20, 2)
    Legend.draw(buf, buf.rect, 7, features)
    assertEquals(buf.lines, Vector("  [Alt+1] Files     ", "  [Alt+2] Network   "))
    assertEquals(buf.styleAt(2, 0), Theme(Role.LegendNormal))
