// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.testkit.AppHarness
import owl.ui.{Key, Role, Theme}

class LayoutSuite extends munit.FunSuite:
  /** A menu row at 80 columns: the entries start after a blank column and run up to the right border. */
  private def menuLine(text: String): String = "│ " + text.padTo(77, ' ') + "│"

  test("snapshot at 80×24 with the placeholders"):
    assertEquals(
      AppHarness.placeholders().tick(14, 2).lines,
      Vector(
        "┌─ owl ─ [1] Files ──────────────────────────────────────────────────── 14:02 ─┐",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "│                         Files is not implemented yet                         │",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "├──────────────────────────────┬───────────────────────────────────────────────┤",
        "│ Legend                       │ Nothing to show yet                           │",
        "│ → [Alt+1] Files              │                                               │",
        "│   [Alt+2] Network            │                                               │",
        "│   [Alt+3] Processes          │                                               │",
        "│   [Alt+4] REST               │                                               │",
        "├──────────────────────────────┴───────────────────────────────────────────────┤",
        "│                                                                              │",
        "│ [↑↓]Move [PgUp/PgDn]Pg [Home/End]End [Alt+1-4]Feat [Tab]Next [F1]Help [q]Quit│",
        "└──────────────────────────────────────────────────────────────────────────────┘"
      )
    )

  test("snapshot at 120×40 with Network active: full menu labels"):
    val blank = "│" + " " * 118 + "│"
    def panels(legend: String, status: String) = "│ " + legend.padTo(29, ' ') + "│ " + status.padTo(86, ' ') + "│"
    val expected =
      Vector("┌─ owl ─ [2] Network " + "─" * 90 + " 14:02 ─┐") ++
        Vector.fill(14)(blank) ++
        Vector("│" + " " * 44 + "Network is not implemented yet" + " " * 44 + "│") ++
        Vector.fill(14)(blank) ++
        Vector(
          "├" + "─" * 30 + "┬" + "─" * 87 + "┤",
          panels("Legend", "Nothing to show yet"),
          panels("  [Alt+1] Files", ""),
          panels("→ [Alt+2] Network", ""),
          panels("  [Alt+3] Processes", ""),
          panels("  [Alt+4] REST", ""),
          "├" + "─" * 30 + "┴" + "─" * 87 + "┤",
          blank,
          "│ " + "[↑↓] Move  [PgUp/PgDn] Page  [Home/End] Ends  [Alt+1-4] Feature  [Tab] Next  [F1] Help  [q] Quit"
            .padTo(117, ' ') + "│",
          "└" + "─" * 118 + "┘"
        )
    assertEquals(AppHarness.placeholders(120, 40).tick(14, 2).press(Key.Alt('2')).lines, expected)

  test("below 80×24 only a centred message is drawn"):
    val message = "Terminal too small (need 80×24, have 79×24)"
    val narrow = AppHarness.placeholders(79, 24)
    assertEquals(
      narrow.lines,
      Vector.fill(11)(" " * 79) ++ Vector(" " * 18 + message + " " * 18) ++ Vector.fill(12)(" " * 79)
    )
    assertEquals(narrow.screen.styleAt(18, 11), Theme(Role.StatusWarn))
    assertEquals(
      AppHarness.placeholders(80, 23).lines(11),
      (" " * 18 + "Terminal too small (need 80×24, have 80×23)").padTo(80, ' ')
    )
    assertEquals(
      AppHarness.placeholders(20, 6).lines,
      Vector(
        "                    ",
        " Terminal too small ",
        " (need 80×24, have  ",
        "       20×6)        ",
        "                    ",
        "                    "
      )
    )

  test("growing back to 80×24 shows the full layout again"):
    val h = AppHarness.placeholders(60, 20).resize(80, 24)
    assertEquals(h.lines(7), "│" + " " * 25 + "Files is not implemented yet" + " " * 25 + "│")

  test("title bar: owl and the clock in Title, the active feature in TitleActive, the rest in Border"):
    val screen = AppHarness.placeholders().tick(14, 2).screen
    for x <- List(0, 1, 7, 19, 70, 78, 79) do assertEquals(screen.styleAt(x, 0), Theme(Role.Border), s"x=$x")
    for x <- 2 to 6 do assertEquals(screen.styleAt(x, 0), Theme(Role.Title), s"x=$x")
    for x <- 8 to 18 do assertEquals(screen.styleAt(x, 0), Theme(Role.TitleActive), s"x=$x")
    for x <- 71 to 77 do assertEquals(screen.styleAt(x, 0), Theme(Role.Title), s"x=$x")
    assert(Theme(Role.TitleActive).bold)

  test("the legend highlights the active feature"):
    for (id, i) <- FeatureId.values.zipWithIndex do
      val h = AppHarness.placeholders().press(Key.Alt(('0' + id.number).toChar))
      val screen = h.screen
      for (other, row) <- FeatureId.values.zipWithIndex do
        val y = 16 + row
        val isActive = other == id
        assertEquals(
          screen.styleAt(4, y),
          Theme(if isActive then Role.LegendActive else Role.LegendNormal),
          s"$id: $other"
        )
        assertEquals(h.lines(y).substring(2, 5), if isActive then "→ [" else "  [", s"$id: $other")
      assertEquals(h.lines(16 + i).substring(4, 12), s"[Alt+${id.number}] ")

  test("the content area and the status panel show the active module"):
    val h = AppHarness.fakes().press(Key.Alt('3'))
    assertEquals(h.lines(1), "│Processes List item 1/3".padTo(79, ' ') + "│")
    assertEquals(h.lines(15).substring(31), "│ Fake Processes".padTo(48, ' ') + "│")
    assertEquals(h.lines(16).substring(31), "│ Context: List".padTo(48, ' ') + "│")

  test("menu row 1 holds the feature's actions; a disabled one is dimmed"):
    val h = AppHarness.fakes()
    val row = h.lines(21)
    assertEquals(row, menuLine("[Enter] Open  [d] Delete  [e] Edit  [r] Rescan"))
    val screen = h.screen
    assertEquals(screen.styleAt(row.indexOf("[d]"), 21), Theme(Role.MenuKey))
    assertEquals(screen.styleAt(row.indexOf("Delete"), 21), Theme(Role.MenuLabelDim))
    assertEquals(screen.styleAt(row.indexOf("Edit"), 21), Theme(Role.MenuLabel))
    val moved = h.press(Key.Down).screen
    assertEquals(moved.styleAt(row.indexOf("Delete"), 21), Theme(Role.MenuLabel))

  test("menu rows follow the context: Dialog and TextField have no global row, Detail no navigation"):
    val dialog = AppHarness.fakes().press(Key.Down, Key.Ch('d')).lines
    assertEquals(dialog(21), menuLine("[o] OK  [c] Cancel"))
    assertEquals(dialog(22), menuLine(""))
    val field = AppHarness.fakes().press(Key.Ch('e')).lines
    assertEquals(field(21), menuLine("[Enter] Apply  [Esc] Cancel  [←→] Cursor"))
    assertEquals(field(22), menuLine(""))
    val detail = AppHarness.fakes().press(Key.Enter).lines
    assertEquals(detail(21), menuLine("[Esc] Back  [r] Rescan"))
    assertEquals(detail(22), menuLine("[Alt+1-4] Feature  [Tab] Next  [F1] Help  [q] Quit"))

  test("the help overlay lists the feature's keys and a Global section; the menu shows how to close and scroll it"):
    val h = AppHarness.placeholders().press(Key.Alt('2'), Key.F(1))
    val lines = h.lines
    assertEquals(lines(2), "│     ┌─ Help: Network " + "─" * 49 + "┐      │")
    assertEquals(lines(3).substring(6, 17), "│ Network  ")
    assertEquals(lines(4).substring(6, 52), "│   ↑ ↓        Move the selection up or down  ")
    assertEquals(lines(8).substring(6, 15), "│ Global ")
    assertEquals(lines(9).substring(6, 39), "│   Alt+1 F2   Switch to Files   ")
    assertEquals(lines(18).substring(57, 73), "─── 1-15/16 ▼ ─┘")
    assertEquals(lines(21), menuLine("[Esc] Close"))
    assertEquals(lines(22), menuLine("[↑↓] Scroll  [PgUp/PgDn] Page  [Home/End] Ends  [q] Quit"))
    val scrolled = h.press(Key.End).lines
    assertEquals(scrolled(17).substring(6, 73), "│   Esc        Close a dialog or this help, cancel input, go back │")
    assertEquals(scrolled(18).substring(57, 73), "─── 2-16/16 ▲ ─┘")
