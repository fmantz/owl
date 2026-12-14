// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

class ColorModeSuite extends munit.FunSuite:
  private def detect(vars: (String, String)*): ColorMode = ColorMode.detect(vars.toMap)

  test("COLORTERM truecolor or 24bit means true colour"):
    assertEquals(detect("COLORTERM" -> "truecolor"), ColorMode.TrueColor)
    assertEquals(detect("COLORTERM" -> "24bit"), ColorMode.TrueColor)
    assertEquals(detect("COLORTERM" -> "TrueColor"), ColorMode.TrueColor)

  test("COLORTERM wins over TERM"):
    assertEquals(detect("COLORTERM" -> "truecolor", "TERM" -> "xterm"), ColorMode.TrueColor)
    assertEquals(detect("COLORTERM" -> "24bit", "TERM" -> "xterm-256color"), ColorMode.TrueColor)

  test("a TERM with 256color means 256 colours"):
    assertEquals(detect("TERM" -> "xterm-256color"), ColorMode.Ansi256)
    assertEquals(detect("TERM" -> "screen-256color"), ColorMode.Ansi256)
    assertEquals(detect("TERM" -> "tmux-256color", "COLORTERM" -> "yes"), ColorMode.Ansi256)

  test("anything else falls back to 16 colours"):
    assertEquals(detect(), ColorMode.Ansi16)
    assertEquals(detect("TERM" -> "xterm"), ColorMode.Ansi16)
    assertEquals(detect("TERM" -> "linux"), ColorMode.Ansi16)
    assertEquals(detect("TERM" -> "vt100", "COLORTERM" -> ""), ColorMode.Ansi16)
    assertEquals(detect("COLORTERM" -> "rxvt"), ColorMode.Ansi16)
