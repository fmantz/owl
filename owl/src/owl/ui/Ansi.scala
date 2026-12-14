// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

/** ANSI escape sequences, and the frame writer that turns screen buffers into terminal output. */
object Ansi:
  private val Csi = "\u001b["

  val EnterAltScreen: String = Csi + "?1049h"
  val LeaveAltScreen: String = Csi + "?1049l"
  val HideCursor: String = Csi + "?25l"
  val ShowCursor: String = Csi + "?25h"

  /** Bracketed paste: the terminal sends pasted text between `ESC[200~` and `ESC[201~`, see [[KeyDecoder]]. */
  val EnablePaste: String = Csi + "?2004h"
  val DisablePaste: String = Csi + "?2004l"

  /** Resets all SGR attributes to the terminal defaults. */
  val Reset: String = Csi + "0m"
  val ClearScreen: String = Csi + "2J"
  val Home: String = Csi + "H"

  /** Moves the cursor to column `x`, row `y`, both 0-based. */
  def moveTo(x: Int, y: Int): String = s"$Csi${y + 1};${x + 1}H"

  /** The SGR sequence that selects `style` in `mode`. It starts with a reset, so no attribute of an earlier style
    * survives.
    */
  def sgr(style: Style, mode: ColorMode): String =
    val sb = StringBuilder(Csi).append('0')
    if style.bold then sb.append(";1")
    if style.dim then sb.append(";2")
    appendColour(sb, style.fg, mode, foreground = true)
    appendColour(sb, style.bg, mode, foreground = false)
    sb.append('m').toString

  /** The output that turns the screen showing `prev` into `next`.
    *
    * Without `prev`, or when the size changed, it clears the screen and draws every cell. Otherwise it writes only the
    * changed cells, moving the cursor only where a run of changed cells starts and emitting SGR only when the style
    * changes. A wide code point is written once, from its left cell. Identical buffers produce an empty string.
    */
  def frame(prev: Option[ScreenBuffer], next: ScreenBuffer, mode: ColorMode): String =
    val old = prev.filter(p => p.width == next.width && p.height == next.height)
    val out = StringBuilder()
    var cursorX = -1
    var cursorY = -1
    if old.isEmpty then
      out.append(Reset).append(ClearScreen).append(Home)
      cursorX = 0
      cursorY = 0
    var current: Option[Style] = None
    for
      y <- 0 until next.height
      x <- 0 until next.width
    do
      val c = next.cell(x, y)
      if !c.isContinuation && old.forall(_.cell(x, y) != c) then
        if x != cursorX || y != cursorY then out.append(moveTo(x, y))
        if !current.contains(c.style) then
          out.append(sgr(c.style, mode))
          current = Some(c.style)
        out.append(c.text)
        cursorX = if x + 1 < next.width && next.cell(x + 1, y).isContinuation then x + 2 else x + 1
        cursorY = y
    out.toString

  private def appendColour(sb: StringBuilder, c: Colour, mode: ColorMode, foreground: Boolean): Unit =
    mode match
      case ColorMode.TrueColor =>
        sb.append(if foreground then ";38;2;" else ";48;2;")
        sb.append(c.red).append(';').append(c.green).append(';').append(c.blue)
      case ColorMode.Ansi256 =>
        sb.append(if foreground then ";38;5;" else ";48;5;").append(c.ansi256.max(0).min(255))
      case ColorMode.Ansi16 =>
        val i = c.ansi16.max(0).min(15)
        val base = if i < 8 then (if foreground then 30 else 40) else (if foreground then 90 else 100)
        sb.append(';').append(base + i % 8)
