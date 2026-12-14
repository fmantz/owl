// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

import owl.util.Text

/** One screen cell: a single code point and its style. A wide code point takes its cell and the next one, a
  * continuation cell with empty text.
  */
final case class Cell(text: String, style: Style):
  /** True if this is the right half of a wide code point. */
  def isContinuation: Boolean = text.isEmpty

object Cell:
  /** A space in `style`. */
  def blank(style: Style): Cell = Cell(" ", style)

  /** The right half of a wide code point drawn in `style`. */
  def continuation(style: Style): Cell = Cell("", style)

/** A mutable grid of cells that rendering draws into; [[Ansi.frame]] turns it into terminal output.
  *
  * It starts filled with blanks in `Theme(Role.Normal)`. Drawing outside the buffer is clipped. Each code point takes
  * the cells that [[Text.cellWidth]] gives it, so a wide one takes two; one cut by an edge leaves a blank. Overwriting
  * one half of a wide code point blanks the other. Control characters and lone surrogates are drawn as `?` so they can
  * never reach the terminal.
  */
final class ScreenBuffer(cols: Int, rows: Int):
  val width: Int = cols.max(0)
  val height: Int = rows.max(0)

  // cells are immutable, so one blank serves them all
  private val cells: Array[Cell] = Array.fill(width * height)(ScreenBuffer.Blank)

  /** The whole buffer as a rectangle. */
  def rect: Rect = Rect(0, 0, width, height)

  /** The cell at column `x`, row `y`. Throws `IndexOutOfBoundsException` outside the buffer. */
  def cell(x: Int, y: Int): Cell =
    if x < 0 || x >= width || y < 0 || y >= height then
      throw IndexOutOfBoundsException(s"cell ($x, $y) outside ${width}x$height")
    cells(y * width + x)

  /** The style of the cell at column `x`, row `y`. */
  def styleAt(x: Int, y: Int): Style = cell(x, y).style

  /** Writes `text` rightwards from `(x, y)`, one or two cells per code point, clipped at the edges. Returns the number
    * of cells written.
    */
  def put(x: Int, y: Int, text: String, style: Style): Int =
    if y < 0 || y >= height then 0
    else
      var i = 0
      var col = x
      var written = 0
      while i < text.length && col < width do
        val cp = text.codePointAt(i)
        val n = Character.charCount(cp)
        val w = Text.cellWidth(cp)
        if col >= 0 && col + w <= width then
          set(col, y, Cell(ScreenBuffer.printable(text, i, cp, n), style))
          if w == 2 then set(col + 1, y, Cell.continuation(style))
          written += w
        else if col + w > 0 then
          set(col.max(0), y, Cell.blank(style))
          written += 1
        i += n
        col += w
      written

  /** Fills `area` (clipped to the buffer) with blanks in `style`. */
  def fill(area: Rect, style: Style): Unit =
    val r = area.intersect(rect)
    val blank = Cell.blank(style)
    for
      row <- r.y until r.bottom
      col <- r.x until r.right
    do set(col, row, blank)

  /** Sets the cell at `(x, y)` to `c`, first blanking the other half of a wide code point that it overwrites. */
  private def set(x: Int, y: Int, c: Cell): Unit =
    val i = y * width + x
    if cells(i).isContinuation then cells(i - 1) = Cell.blank(cells(i - 1).style)
    else if x + 1 < width && cells(i + 1).isContinuation then cells(i + 1) = Cell.blank(cells(i + 1).style)
    cells(i) = c

  /** Resets every cell to a blank in `Theme(Role.Normal)`. */
  def clear(): Unit = fill(rect, Theme(Role.Normal))

  /** The plain text of each row, without styles, for snapshot tests. */
  def lines: Vector[String] = Vector.tabulate(height)(line)

  /** All rows joined with newlines. */
  def text: String = lines.mkString("\n")

  private def line(y: Int): String =
    val sb = StringBuilder(width)
    for x <- 0 until width do sb.append(cells(y * width + x).text)
    sb.toString

object ScreenBuffer:
  private val Blank = Cell.blank(Theme(Role.Normal))

  private val ascii: Array[String] = Array.tabulate(128)(_.toChar.toString)

  /** The code point `cp` (`n` chars at `text(i)`) as cell text, with unprintable code points replaced by `?`. */
  private def printable(text: String, i: Int, cp: Int, n: Int): String =
    if cp < 0x20 || (cp >= 0x7f && cp < 0xa0) || (cp >= 0xd800 && cp <= 0xdfff) then "?"
    else if cp < 128 then ascii(cp)
    else text.substring(i, i + n)
