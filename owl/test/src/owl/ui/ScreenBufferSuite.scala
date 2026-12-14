// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

class ScreenBufferSuite extends munit.FunSuite:
  private val normal = Theme(Role.Normal)
  private val sel = Theme(Role.Selection)

  test("a new buffer is filled with normal blanks"):
    val buf = ScreenBuffer(4, 2)
    assertEquals(buf.width, 4)
    assertEquals(buf.height, 2)
    assertEquals(buf.rect, Rect(0, 0, 4, 2))
    assertEquals(buf.lines, Vector("    ", "    "))
    assertEquals(buf.cell(3, 1), Cell(" ", normal))
    assertEquals(buf.styleAt(0, 0), normal)

  test("put writes one cell per character with its style"):
    val buf = ScreenBuffer(6, 2)
    assertEquals(buf.put(1, 1, "abc", sel), 3)
    assertEquals(buf.lines, Vector("      ", " abc  "))
    assertEquals(buf.styleAt(1, 1), sel)
    assertEquals(buf.styleAt(3, 1), sel)
    assertEquals(buf.styleAt(4, 1), normal)
    assertEquals(buf.styleAt(0, 1), normal)

  test("put clips at the right edge"):
    val buf = ScreenBuffer(5, 1)
    assertEquals(buf.put(3, 0, "abcd", normal), 2)
    assertEquals(buf.lines, Vector("   ab"))
    assertEquals(buf.put(5, 0, "x", normal), 0)
    assertEquals(buf.put(99, 0, "x", normal), 0)

  test("put clips at the left edge"):
    val buf = ScreenBuffer(5, 1)
    assertEquals(buf.put(-2, 0, "abcd", sel), 2)
    assertEquals(buf.lines, Vector("cd   "))
    assertEquals(buf.styleAt(1, 0), sel)
    assertEquals(buf.put(-9, 0, "abcd", sel), 0)

  test("put outside the rows writes nothing"):
    val buf = ScreenBuffer(3, 2)
    assertEquals(buf.put(0, -1, "abc", sel), 0)
    assertEquals(buf.put(0, 2, "abc", sel), 0)
    assertEquals(buf.lines, Vector("   ", "   "))

  test("box drawing, block and sparkline characters take one cell each"):
    val buf = ScreenBuffer(9, 3)
    assertEquals(buf.put(0, 0, "┌─┬─┐", normal), 5)
    assertEquals(buf.put(0, 1, "├█▏▎▍▌▋▊▉", normal), 9)
    assertEquals(buf.put(0, 2, "└▁▂▃▄▅▆▇█", normal), 9)
    assertEquals(buf.lines, Vector("┌─┬─┐    ", "├█▏▎▍▌▋▊▉", "└▁▂▃▄▅▆▇█"))
    assertEquals(buf.cell(1, 0).text, "─")
    assertEquals(buf.put(0, 0, "✓!✗→…▲▼↓", normal), 8)

  test("a code point outside the BMP takes one cell"):
    val buf = ScreenBuffer(3, 1)
    assertEquals(buf.put(0, 0, "a𝟘b", normal), 3)
    assertEquals(buf.cell(1, 0).text, "𝟘")
    assertEquals(buf.cell(2, 0).text, "b")

  test("a wide code point takes its cell and a continuation cell"):
    val buf = ScreenBuffer(9, 1)
    assertEquals(buf.put(0, 0, "报告.txt", sel), 8)
    assertEquals(buf.cell(0, 0), Cell("报", sel))
    assertEquals(buf.cell(1, 0), Cell.continuation(sel))
    assertEquals(buf.cell(2, 0).text, "告")
    assertEquals(buf.cell(4, 0).text, ".")
    assertEquals(buf.lines, Vector("报告.txt "))
    assertEquals(buf.put(7, 0, "🎉", normal), 2)
    assertEquals(buf.lines, Vector("报告.tx🎉"))

  test("a wide code point cut by an edge leaves a blank"):
    val buf = ScreenBuffer(3, 1)
    assertEquals(buf.put(0, 0, "ab报", sel), 3)
    assertEquals(buf.lines, Vector("ab "))
    assertEquals(buf.styleAt(2, 0), sel)
    assertEquals(buf.put(-1, 0, "报c", normal), 2)
    assertEquals(buf.lines, Vector(" c "))

  test("overwriting one half of a wide code point blanks the other"):
    val buf = ScreenBuffer(4, 1)
    buf.put(0, 0, "报告", sel)
    buf.put(1, 0, "x", normal)
    assertEquals(buf.lines, Vector(" x告"))
    assertEquals(buf.styleAt(0, 0), sel)
    buf.put(2, 0, "y", normal)
    assertEquals(buf.lines, Vector(" xy "))
    buf.put(0, 0, "日志", sel)
    buf.put(1, 0, "本", normal)
    assertEquals(buf.lines, Vector(" 本 "))
    buf.put(0, 0, "日志", sel)
    buf.fill(Rect(1, 0, 2, 1), normal)
    assertEquals(buf.lines, Vector("    "))
    assert((0 until 4).forall(x => !buf.cell(x, 0).isContinuation))

  test("control characters and lone surrogates are drawn as ?"):
    val buf = ScreenBuffer(11, 1)
    assertEquals(buf.put(0, 0, "a\u001b[1m\tb\n\u009b\u007f\uD800", normal), 11)
    assertEquals(buf.lines, Vector("a?[1m?b????"))

  test("fill clips to the buffer and replaces text with blanks"):
    val buf = ScreenBuffer(4, 3)
    buf.put(0, 0, "abcd", normal)
    buf.fill(Rect(-1, -1, 3, 3), sel)
    assertEquals(buf.lines, Vector("  cd", "    ", "    "))
    for (x, y) <- List((0, 0), (1, 0), (0, 1), (1, 1)) do assertEquals(buf.styleAt(x, y), sel)
    for (x, y) <- List((2, 0), (2, 1), (0, 2), (3, 2)) do assertEquals(buf.styleAt(x, y), normal)
    buf.fill(Rect(10, 10, 5, 5), sel)
    assertEquals(buf.styleAt(3, 2), normal)

  test("clear resets every cell"):
    val buf = ScreenBuffer(3, 1)
    buf.put(0, 0, "xyz", sel)
    buf.clear()
    assertEquals(buf.lines, Vector("   "))
    assertEquals(buf.styleAt(2, 0), normal)

  test("text joins the lines"):
    val buf = ScreenBuffer(2, 2)
    buf.put(0, 0, "ab", normal)
    buf.put(0, 1, "cd", normal)
    assertEquals(buf.text, "ab\ncd")

  test("cell outside the buffer throws"):
    val buf = ScreenBuffer(2, 2)
    intercept[IndexOutOfBoundsException](buf.cell(2, 0))
    intercept[IndexOutOfBoundsException](buf.cell(0, -1))

  test("negative sizes give an empty buffer"):
    val buf = ScreenBuffer(-3, -1)
    assertEquals(buf.width, 0)
    assertEquals(buf.height, 0)
    assertEquals(buf.lines, Vector.empty)
    assertEquals(buf.put(0, 0, "a", normal), 0)
