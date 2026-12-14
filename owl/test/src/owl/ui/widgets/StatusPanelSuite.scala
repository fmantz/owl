// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Span, Theme}

class StatusPanelSuite extends munit.FunSuite:
  private val view = StatusView(
    Vector(
      StatusLine.of(Span("Path: "), Span("/home/user", Role.Heading)),
      StatusLine.of(Span("✓ ", Role.StatusOk), Span("2 hosts found"))
    ),
    Some((12L, 254L, "Scanning"))
  )

  test("snapshot: lines on top, the progress bar with done/total on the last row"):
    val buf = ScreenBuffer(40, 4)
    StatusPanel.draw(buf, buf.rect, view)
    assertEquals(
      buf.lines,
      Vector(
        "Path: /home/user                        ",
        "✓ 2 hosts found                         ",
        "                                        ",
        "Scanning [█                      12/254]"
      )
    )
    assertEquals(buf.styleAt(0, 0), Theme(Role.Normal))
    assertEquals(buf.styleAt(6, 0), Theme(Role.Heading))
    assertEquals(buf.styleAt(0, 1), Theme(Role.StatusOk))
    assertEquals(buf.styleAt(2, 1), Theme(Role.Normal))
    assertEquals(buf.styleAt(10, 3), Theme(Role.MeterLow))

  test("without progress the lines use every row; lines that don't fit are left out"):
    val buf = ScreenBuffer(20, 2)
    StatusPanel.draw(buf, buf.rect, StatusView.text("one", "two", "three"))
    assertEquals(buf.lines, Vector("one                 ", "two                 "))
    val small = ScreenBuffer(20, 2)
    StatusPanel.draw(small, small.rect, view)
    assertEquals(small.lines(0), "Path: /home/user    ")
    assert(small.lines(1).startsWith("Scanning ["), small.lines(1))

  test("long lines are cut with …, text is sanitized, earlier content is cleared"):
    val buf = ScreenBuffer(14, 3)
    buf.put(0, 2, "garbage", Theme(Role.Selection))
    StatusPanel.draw(buf, Rect(0, 0, 12, 3), StatusView.text("a\tvery long line", "x\ny"))
    assertEquals(buf.lines, Vector("a very long…  ", "xy            ", "              "))
    assertEquals(buf.styleAt(0, 2), Theme(Role.Normal))

  test("path lines are cut at the start of their path, so the file name stays visible"):
    val buf = ScreenBuffer(24, 2)
    val note = StatusLine(
      Vector(Span("✓ Exported to ", Role.StatusOk), Span("/home/user/projects/api.md", Role.StatusOk)),
      LineFit.CutStart()
    )
    StatusPanel.draw(buf, buf.rect, StatusView(Vector(note, StatusLine.of(Span("/home/user/projects")))))
    assertEquals(buf.lines, Vector("✓ Exported to …ts/api.md", "/home/user/projects     "))
    assertEquals(buf.styleAt(14, 0), Theme(Role.StatusOk))
    val path = StatusLine(Vector(Span("/home/user/projects/owl/src")), LineFit.CutStart())
    StatusPanel.draw(buf, buf.rect, StatusView(Vector(path)))
    assertEquals(buf.lines(0), "…e/user/projects/owl/src")

  private val long = StatusLine(Vector(Span("abcdefghijklmnopqrstuvwxyz")), LineFit.Wrap)

  /** A one-row line that may be left out when the rows run short. */
  private def spare(text: String, priority: Int) = StatusLine(Vector(Span(text)), LineFit.Cut(Some(priority)))

  test("wrapped lines take several rows, and spare lines make room for them, the lowest priority first"):
    val buf = ScreenBuffer(10, 3)
    StatusPanel.draw(buf, buf.rect, StatusView(Vector(StatusLine.of(Span("one")), StatusLine.of(Span("two")), long)))
    assertEquals(buf.lines, Vector("one       ", "two       ", "abcdefghij"))
    StatusPanel.draw(buf, buf.rect, StatusView(Vector(spare("one", 1), spare("two", 0), long)))
    assertEquals(buf.lines, Vector("abcdefghij", "klmnopqrst", "uvwxyz    "))
    val short = StatusLine(Vector(Span("abc")), LineFit.Wrap)
    StatusPanel.draw(buf, buf.rect, StatusView(Vector(spare("one", 1), spare("two", 0), short)))
    assertEquals(buf.lines, Vector("one       ", "two       ", "abc       "))

  test("the spare line with the lowest priority goes first, and the others stay while there is room"):
    val buf = ScreenBuffer(10, 3)
    val two = StatusLine(Vector(Span("abcdefghijklmno")), LineFit.Wrap)
    StatusPanel.draw(buf, buf.rect, StatusView(Vector(spare("one", 1), spare("two", 0), two)))
    assertEquals(buf.lines, Vector("one       ", "abcdefghij", "klmno     "))
    StatusPanel.draw(buf, buf.rect, StatusView(Vector(spare("one", 0), spare("two", 1), two)))
    assertEquals(buf.lines, Vector("two       ", "abcdefghij", "klmno     "))

  test("a wrapped path keeps every space, also two in a row and one at the end of a row"):
    val buf = ScreenBuffer(10, 3)
    val text = "/my  dir /a b/c"
    StatusPanel.draw(buf, buf.rect, StatusView(Vector(StatusLine(Vector(Span(text)), LineFit.Wrap))))
    assertEquals(buf.lines, Vector("/my  dir /", "a b/c     ", "          "))
    val atEnd = "/my  dir a b"
    StatusPanel.draw(buf, buf.rect, StatusView(Vector(StatusLine(Vector(Span(atEnd)), LineFit.Wrap))))
    assertEquals(buf.lines.mkString.take(atEnd.length), atEnd)

  test("spare lines leave the row of the progress bar free"):
    val buf = ScreenBuffer(10, 4)
    val view = StatusView(Vector(spare("one", 1), spare("two", 0), long), Some((1L, 2L, "x")))
    StatusPanel.draw(buf, buf.rect, view)
    assertEquals(buf.lines.take(3), Vector("abcdefghij", "klmnopqrst", "uvwxyz    "))
    assert(buf.lines(3).startsWith("x ["), buf.lines(3))

  test("progress numbers are grouped, a zero total shows an empty bar"):
    val buf = ScreenBuffer(40, 2)
    StatusPanel.draw(buf, buf.rect, StatusView(progress = Some((65535L, 65535L, "Ports"))))
    assertEquals(buf.lines(1), "Ports [██████████████████ 65 535/65 535]")
    StatusPanel.draw(buf, buf.rect, StatusView(progress = Some((0L, 0L, "Hosts"))))
    assertEquals(buf.lines(1), "Hosts [                             0/0]")
    assertEquals(StatusView.empty, StatusView(Vector.empty, None))
