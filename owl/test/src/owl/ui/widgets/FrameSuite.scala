// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Theme}

class FrameSuite extends munit.FunSuite:
  test("a frame draws the box and leaves the inside alone"):
    val buf = ScreenBuffer(6, 4)
    buf.put(2, 1, "xy", Theme(Role.Normal))
    Frame.draw(buf, Rect(0, 0, 6, 4), Role.Border)
    assertEquals(buf.lines, Vector("┌────┐", "│ xy │", "│    │", "└────┘"))
    assertEquals(buf.styleAt(0, 0), Theme(Role.Border))
    assertEquals(buf.styleAt(5, 2), Theme(Role.Border))
    assertEquals(buf.styleAt(2, 1), Theme(Role.Normal))

  test("the title goes into the top edge"):
    val buf = ScreenBuffer(16, 3)
    Frame.draw(buf, Rect(0, 0, 16, 3), Role.Border, Some("Files"))
    assertEquals(buf.lines(0), "┌─ Files ──────┐")
    assertEquals(buf.styleAt(2, 0), Theme(Role.Title))
    assertEquals(buf.styleAt(4, 0), Theme(Role.Title))
    assertEquals(buf.styleAt(8, 0), Theme(Role.Title))
    assertEquals(buf.styleAt(9, 0), Theme(Role.Border))

  test("a long title is cut, and the title role can be chosen"):
    val buf = ScreenBuffer(12, 3)
    Frame.draw(buf, Rect(0, 0, 12, 3), Role.DialogFrame, Some("Delete everything"), Role.DialogFrame)
    assertEquals(buf.lines(0), "┌─ Delet… ─┐")
    assertEquals(buf.styleAt(4, 0), Theme(Role.DialogFrame))

  test("titles can be aligned right or centred"):
    val r = Rect(0, 0, 20, 3)
    val right = ScreenBuffer(20, 3)
    Frame.draw(right, r, Role.Border)
    Frame.title(right, r, "14:02", Role.Title, Align.Right)
    assertEquals(right.lines(0), "┌────────── 14:02 ─┐")
    assertEquals(right.styleAt(11, 0), Theme(Role.Title))
    assertEquals(right.styleAt(18, 0), Theme(Role.Border))
    val centred = ScreenBuffer(20, 3)
    Frame.draw(centred, r, Role.Border)
    Frame.title(centred, r, "ab", Role.Title, Align.Center)
    assertEquals(centred.lines(0), "┌─────── ab ───────┐")

  test("a title is sanitized and skipped when no character fits"):
    val buf = ScreenBuffer(10, 2)
    Frame.draw(buf, Rect(0, 0, 10, 2), Role.Border, Some("a\nb"))
    assertEquals(buf.lines(0), "┌─ ab ───┐")
    val tiny = ScreenBuffer(7, 2)
    Frame.draw(tiny, Rect(0, 0, 7, 2), Role.Border, Some("abc"))
    assertEquals(tiny.lines(0), "┌─ … ─┐")
    val small = ScreenBuffer(6, 2)
    Frame.draw(small, Rect(0, 0, 6, 2), Role.Border, Some("x"))
    assertEquals(small.lines, Vector("┌────┐", "└────┘"))

  test("frames smaller than 2x2 draw nothing, frames are clipped to the buffer"):
    val buf = ScreenBuffer(4, 3)
    Frame.draw(buf, Rect(0, 0, 1, 3), Role.Border)
    Frame.draw(buf, Rect(0, 0, 4, 1), Role.Border)
    assertEquals(buf.lines, Vector("    ", "    ", "    "))
    Frame.draw(buf, Rect(2, 1, 5, 5), Role.Border)
    assertEquals(buf.lines, Vector("    ", "  ┌─", "  │ "))

  test("dividers join the borders with junctions"):
    val buf = ScreenBuffer(9, 6)
    val r = Rect(0, 0, 9, 6)
    Frame.draw(buf, r, Role.Border)
    Frame.horizontalDivider(buf, r, 2, Role.Border)
    Frame.horizontalDivider(buf, r, 4, Role.Border)
    Frame.verticalDivider(buf, 4, 2, 4, Role.Border)
    assertEquals(
      buf.lines,
      Vector(
        "┌───────┐",
        "│       │",
        "├───┬───┤",
        "│   │   │",
        "├───┴───┤",
        "└───────┘"
      )
    )
    assertEquals(buf.styleAt(4, 3), Theme(Role.Border))
