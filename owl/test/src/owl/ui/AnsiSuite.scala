// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

import scala.util.Random

class AnsiSuite extends munit.FunSuite:
  private val Esc = "\u001b["
  private val normal = Theme(Role.Normal)
  private val sel = Theme(Role.Selection)
  private val cursorMove = "\u001b\\[\\d+;\\d+H".r

  private def moves(s: String): Int = cursorMove.findAllIn(s).size

  test("sgr in true colour"):
    val style = Style(Colour(0x102030, 100, 3), Colour(0x0000af, 19, 4), bold = true)
    assertEquals(Ansi.sgr(style, ColorMode.TrueColor), s"${Esc}0;1;38;2;16;32;48;48;2;0;0;175m")

  test("sgr in 256 colours"):
    val style = Style(Colour(0x102030, 100, 3), Colour(0x0000af, 19, 4), bold = true)
    assertEquals(Ansi.sgr(style, ColorMode.Ansi256), s"${Esc}0;1;38;5;100;48;5;19m")

  test("sgr in 16 colours uses 30–37/40–47 and 90–97/100–107"):
    val style = Style(Colour(0x102030, 100, 3), Colour(0x0000af, 19, 4), bold = true)
    assertEquals(Ansi.sgr(style, ColorMode.Ansi16), s"${Esc}0;1;33;44m")
    val bright = Style(Colour(0xff5f5f, 203, 9), Colour(0xffffff, 231, 15))
    assertEquals(Ansi.sgr(bright, ColorMode.Ansi16), s"${Esc}0;91;107m")
    assertEquals(Ansi.sgr(Style(Colour.Black, Colour.LightGrey), ColorMode.Ansi16), s"${Esc}0;30;47m")

  test("sgr with dim and with no attributes"):
    assertEquals(Ansi.sgr(Style(Colour.Grey, Colour.Blue, dim = true), ColorMode.Ansi16), s"${Esc}0;2;90;44m")
    assertEquals(
      Ansi.sgr(Style(Colour.Grey, Colour.Blue, bold = true, dim = true), ColorMode.Ansi16),
      s"${Esc}0;1;2;90;44m"
    )
    assertEquals(Ansi.sgr(normal, ColorMode.Ansi256), s"${Esc}0;38;5;252;48;5;19m")

  test("terminal control constants"):
    assertEquals(Ansi.EnterAltScreen, s"$Esc?1049h")
    assertEquals(Ansi.LeaveAltScreen, s"$Esc?1049l")
    assertEquals(Ansi.HideCursor, s"$Esc?25l")
    assertEquals(Ansi.ShowCursor, s"$Esc?25h")
    assertEquals(Ansi.Reset, s"${Esc}0m")
    assertEquals(Ansi.moveTo(0, 0), s"${Esc}1;1H")
    assertEquals(Ansi.moveTo(4, 2), s"${Esc}3;5H")

  test("the first frame clears, homes and draws every cell, with SGR only on style changes"):
    val buf = ScreenBuffer(3, 2)
    buf.put(0, 0, "ab", normal)
    buf.put(1, 1, "x", sel)
    val mode = ColorMode.Ansi16
    val expected = Ansi.Reset + Ansi.ClearScreen + Ansi.Home + Ansi.sgr(normal, mode) + "ab " + Ansi.moveTo(0, 1) +
      " " + Ansi.sgr(sel, mode) + "x" + Ansi.sgr(normal, mode) + " "
    assertEquals(Ansi.frame(None, buf, mode), expected)

  test("an identical buffer emits nothing"):
    val a = ScreenBuffer(5, 3)
    val b = ScreenBuffer(5, 3)
    a.put(1, 1, "┌─┐", sel)
    b.put(1, 1, "┌─┐", sel)
    assertEquals(Ansi.frame(Some(a), b, ColorMode.TrueColor), "")

  test("a single changed cell emits exactly one cursor move plus that cell"):
    val prev = ScreenBuffer(10, 4)
    val next = ScreenBuffer(10, 4)
    next.put(5, 3, "X", sel)
    val out = Ansi.frame(Some(prev), next, ColorMode.Ansi256)
    assertEquals(out, Ansi.moveTo(5, 3) + Ansi.sgr(sel, ColorMode.Ansi256) + "X")
    assertEquals(moves(out), 1)

  test("a run of changed cells needs one move, and SGR only where the style changes"):
    val prev = ScreenBuffer(10, 2)
    val next = ScreenBuffer(10, 2)
    next.put(2, 0, "ab", sel)
    next.put(4, 0, "c", normal.copy(bold = true))
    next.put(7, 1, "d", sel)
    val mode = ColorMode.Ansi16
    val expected = Ansi.moveTo(2, 0) + Ansi.sgr(sel, mode) + "ab" + Ansi.sgr(normal.copy(bold = true), mode) + "c" +
      Ansi.moveTo(7, 1) + Ansi.sgr(sel, mode) + "d"
    assertEquals(Ansi.frame(Some(prev), next, mode), expected)

  test("a wide code point is written once and the cursor moves past both its cells"):
    val prev = ScreenBuffer(6, 1)
    val next = ScreenBuffer(6, 1)
    next.put(1, 0, "报告x", sel)
    val mode = ColorMode.Ansi16
    assertEquals(Ansi.frame(Some(prev), next, mode), Ansi.moveTo(1, 0) + Ansi.sgr(sel, mode) + "报告x")
    val after = ScreenBuffer(6, 1)
    after.put(1, 0, "报告x", sel)
    after.put(4, 0, "y", sel)
    assertEquals(Ansi.frame(Some(next), after, mode), Ansi.moveTo(3, 0) + Ansi.sgr(sel, mode) + " y")

  test("a style-only change is redrawn"):
    val prev = ScreenBuffer(3, 1)
    val next = ScreenBuffer(3, 1)
    next.fill(Rect(1, 0, 1, 1), sel)
    assertEquals(
      Ansi.frame(Some(prev), next, ColorMode.Ansi16),
      Ansi.moveTo(1, 0) + Ansi.sgr(sel, ColorMode.Ansi16) + " "
    )

  test("a resize triggers a full redraw"):
    val prev = ScreenBuffer(4, 2)
    val next = ScreenBuffer(5, 2)
    val out = Ansi.frame(Some(prev), next, ColorMode.Ansi16)
    assert(out.startsWith(Ansi.Reset + Ansi.ClearScreen + Ansi.Home), out)
    assertEquals(moves(out), 1) // row 0 starts at home; row 1 needs a move
    assertEquals(out, Ansi.frame(None, next, ColorMode.Ansi16))
    assert(Ansi.frame(Some(ScreenBuffer(5, 3)), next, ColorMode.Ansi16).startsWith(Ansi.Reset + Ansi.ClearScreen))

  test("replaying frames on a terminal reproduces each buffer"):
    val rnd = Random(42)
    val styles = Vector(normal, sel, Theme(Role.Heading), Theme(Role.Border), Theme(Role.MenuLabelDim))
    val glyphs = Vector(" ", "a", "Z", "─", "│", "┌", "█", "▃", "✓", "→", "报", "🎉")
    for mode <- ColorMode.values do
      var prev: Option[ScreenBuffer] = None
      var term = VirtualTerminal(0, 0)
      for step <- 0 until 40 do
        val (w, h) = if step < 20 then (12, 5) else (9, 7)
        val next = ScreenBuffer(w, h)
        prev.filter(p => p.width == w && p.height == h).foreach(p => copyInto(p, next))
        for _ <- 0 until rnd.nextInt(6) do
          val text = Vector.fill(1 + rnd.nextInt(5))(glyphs(rnd.nextInt(glyphs.size))).mkString
          next.put(rnd.nextInt(w + 2) - 1, rnd.nextInt(h), text, styles(rnd.nextInt(styles.size)))
        if term.width != w || term.height != h then term = VirtualTerminal(w, h)
        term.feed(Ansi.frame(prev, next, mode))
        assertEquals(term.lines, next.lines, s"$mode step $step")
        for
          y <- 0 until h
          x <- 0 until w
        do assertEquals(term.sgrAt(x, y), Ansi.sgr(next.styleAt(x, y), mode), s"$mode step $step cell ($x, $y)")
        prev = Some(next)

  private def copyInto(from: ScreenBuffer, to: ScreenBuffer): Unit =
    for
      y <- 0 until from.height
      x <- 0 until from.width
    do
      val c = from.cell(x, y)
      to.put(x, y, c.text, c.style)

  /** A minimal terminal for the sequences [[Ansi.frame]] emits: cursor position, clear screen, SGR and text. */
  private final class VirtualTerminal(val width: Int, val height: Int):
    private val chars = Array.fill(height, width)(" ")
    private val sgrs = Array.fill(height, width)("")
    private var x = 0
    private var y = 0
    private var sgr = ""

    def lines: Vector[String] = chars.map(_.mkString).toVector
    def sgrAt(cx: Int, cy: Int): String = sgrs(cy)(cx)

    def feed(s: String): Unit =
      var i = 0
      while i < s.length do
        if s.charAt(i) == '\u001b' then
          assertEquals(s.charAt(i + 1), '[')
          var j = i + 2
          while !s.charAt(j).isLetter do j += 1
          val params = s.substring(i + 2, j)
          s.charAt(j) match
            case 'H' =>
              val pos = if params.isEmpty then Array("1", "1") else params.split(';')
              assertEquals(pos.length, 2, s"bad cursor position: $params")
              y = pos(0).toInt - 1
              x = pos(1).toInt - 1
            case 'J' =>
              assertEquals(params, "2")
              for row <- chars do row.mapInPlace(_ => " ")
            case 'm'   => sgr = s.substring(i, j + 1)
            case other => fail(s"unexpected sequence ending in $other")
          i = j + 1
        else
          val cp = s.codePointAt(i)
          val n = Character.charCount(cp)
          val w = owl.util.Text.cellWidth(cp)
          assert(x >= 0 && x + w <= width && y >= 0 && y < height, s"text written outside the screen at ($x, $y)")
          // Like a real terminal, writing over one half of a wide character blanks the other half.
          if chars(y)(x).isEmpty then chars(y)(x - 1) = " "
          if x + w < width && chars(y)(x + w).isEmpty then chars(y)(x + w) = " "
          chars(y)(x) = s.substring(i, i + n)
          sgrs(y)(x) = sgr
          if w == 2 then
            chars(y)(x + 1) = ""
            sgrs(y)(x + 1) = sgr
          x += w
          i += n
