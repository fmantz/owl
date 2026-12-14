// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Theme}

class HelpOverlaySuite extends munit.FunSuite:
  private val sections = Seq(
    "Files" -> Seq(
      "↑ ↓" -> "Move selection",
      "Enter" -> "Open the directory",
      "Bksp ←" -> "Go to the parent directory"
    ),
    "Global" -> Seq("F1 ?" -> "Help", "q F10" -> "Quit")
  )

  test("snapshot: a centred box with sections, a key column and wrapped descriptions"):
    val buf = ScreenBuffer(40, 14)
    HelpOverlay.draw(buf, buf.rect, "Help: Files", sections)
    assertEquals(
      buf.lines,
      Vector(
        "                                        ",
        " ┌─ Help: Files ──────────────────────┐ ",
        " │ Files                              │ ",
        " │   ↑ ↓     Move selection           │ ",
        " │   Enter   Open the directory       │ ",
        " │   Bksp ←  Go to the parent         │ ",
        " │           directory                │ ",
        " │                                    │ ",
        " │ Global                             │ ",
        " │   F1 ?    Help                     │ ",
        " │   q F10   Quit                     │ ",
        " └────────────────────────────────────┘ ",
        "                                        ",
        "                                        "
      )
    )
    assertEquals(HelpOverlay.maxOffset(buf.rect, "Help: Files", sections), 0)

  test("styles: frame, title, headings, keys and descriptions"):
    val buf = ScreenBuffer(40, 14)
    HelpOverlay.draw(buf, buf.rect, "Help: Files", sections)
    assertEquals(buf.styleAt(1, 1), Theme(Role.Border))
    assertEquals(buf.styleAt(4, 1), Theme(Role.Title))
    assertEquals(buf.styleAt(3, 2), Theme(Role.Heading))
    assertEquals(buf.styleAt(5, 3), Theme(Role.MenuKey))
    assertEquals(buf.styleAt(7, 3), Theme(Role.MenuKey))
    assertEquals(buf.styleAt(8, 3), Theme(Role.Normal))
    assertEquals(buf.styleAt(13, 3), Theme(Role.Normal))
    assertEquals(buf.styleAt(3, 8), Theme(Role.Heading))

  test("a box too short for the content scrolls by the offset and shows where it is"):
    val area = Rect(0, 0, 40, 10)
    assertEquals(HelpOverlay.maxOffset(area, "Help: Files", sections), 3)
    def lines(offset: Int): Vector[String] =
      val buf = ScreenBuffer(40, 10)
      HelpOverlay.draw(buf, area, "Help: Files", sections, offset)
      buf.lines
    assertEquals(
      lines(0),
      Vector(
        "                                        ",
        " ┌─ Help: Files ──────────────────────┐ ",
        " │ Files                              │ ",
        " │   ↑ ↓     Move selection           │ ",
        " │   Enter   Open the directory       │ ",
        " │   Bksp ←  Go to the parent         │ ",
        " │           directory                │ ",
        " │                                    │ ",
        " └────────────────────────── 1-6/9 ▼ ─┘ ",
        "                                        "
      )
    )
    assertEquals(
      lines(3),
      Vector(
        "                                        ",
        " ┌─ Help: Files ──────────────────────┐ ",
        " │   Bksp ←  Go to the parent         │ ",
        " │           directory                │ ",
        " │                                    │ ",
        " │ Global                             │ ",
        " │   F1 ?    Help                     │ ",
        " │   q F10   Quit                     │ ",
        " └────────────────────────── 4-9/9 ▲ ─┘ ",
        "                                        "
      )
    )
    assertEquals(lines(1)(8), " └───────────────────────── 2-7/9 ▲▼ ─┘ ")
    assertEquals(lines(1)(2), " │   ↑ ↓     Move selection           │ ")
    assertEquals(lines(99), lines(3))
    assertEquals(lines(-5), lines(0))

  test("the scroll position is drawn in the title role"):
    val buf = ScreenBuffer(40, 10)
    HelpOverlay.draw(buf, buf.rect, "Help: Files", sections)
    assertEquals(buf.styleAt(30, 8), Theme(Role.Title))
    assertEquals(buf.styleAt(37, 8), Theme(Role.Border))

  test("long keys are cut, the box keeps a margin in a narrow area"):
    val buf = ScreenBuffer(30, 7)
    HelpOverlay.draw(buf, buf.rect, "Help", Seq("Keys" -> Seq("Ctrl+Alt+Shift+Delete+Ins" -> "Do it")))
    assertEquals(
      buf.lines,
      Vector(
        "                              ",
        " ┌─ Help ───────────────────┐ ",
        " │ Keys                     │ ",
        " │   Ctrl+Alt+Sh…  Do it    │ ",
        " └──────────────────────────┘ ",
        "                              ",
        "                              "
      )
    )
