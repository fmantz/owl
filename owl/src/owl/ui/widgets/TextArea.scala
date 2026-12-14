// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Key, Rect, Role, ScreenBuffer, Theme}
import owl.util.Text

/** A multi-line text field, e.g. for a JSON body: `lines`, the cursor at column `col` of line `row`, and `top`, the
  * first line shown. The text is kept as it is, so editing it changes only what was edited; it is drawn one cell per
  * char through [[Text.cells]], so a wide character shows as `?`.
  *
  * An out-of-range cursor is treated as clamped, and one inside a surrogate pair as before it. `↑` and `↓` keep `col`
  * as it is, so the cursor goes back to its column after passing a shorter line. After a change, call [[fit]] with the
  * view height to scroll the cursor into view; [[handle]] does that itself.
  */
final case class TextArea(lines: Vector[String] = Vector(""), row: Int = 0, col: Int = 0, top: Int = 0):
  /** The lines, at least one. */
  private def all: Vector[String] = if lines.isEmpty then Vector("") else lines

  /** The text, the lines joined with `\n`. */
  def text: String = all.mkString("\n")

  /** The cursor line, clamped. */
  def line: Int = row.max(0).min(all.size - 1)

  /** The cursor column, clamped to the cursor line. */
  def column: Int = Text.codePointStart(all(line), col.max(0).min(all(line).length))

  private def current: String = all(line)

  private def at(r: Int, c: Int): TextArea = copy(lines = all, row = r, col = c)

  /** The column one character (a whole surrogate pair) before and after the cursor. */
  private def previous: Int = current.offsetByCodePoints(column, -1)
  private def next: Int = current.offsetByCodePoints(column, 1)

  /** Inserts the character with code point `cp` at the cursor. Control characters and lone surrogates are ignored. */
  def insert(cp: Int): TextArea = insertText(Character.toString(cp))

  /** Inserts the characters of `s` at the cursor in one edit, e.g. pasted text. A `\n` splits the line without adding
    * indentation, so pasted lines keep their own; other control characters and lone surrogates are left out, as by
    * [[insert]].
    */
  def insertText(s: String): TextArea =
    val parts = s.split("\n", -1).toVector.map(Text.typeable)
    if parts == Vector("") then this
    else
      val l = current
      val inserted = (l.substring(0, column) + parts.head) +: parts.tail
      copy(
        lines = all.patch(line, inserted.init :+ (inserted.last + l.substring(column)), 1),
        row = line + parts.size - 1,
        col = (if parts.size == 1 then column else 0) + parts.last.length
      )

  /** Splits the line at the cursor. The new line starts with the indentation of the old one. */
  def newline: TextArea =
    val l = current
    val before = l.substring(0, column)
    val indent = before.takeWhile(_ == ' ')
    copy(lines = all.patch(line, Vector(before, indent + l.substring(column)), 1), row = line + 1, col = indent.length)

  /** Deletes the character before the cursor; at the start of a line, joins it to the line above. */
  def backspace: TextArea =
    if column > 0 then
      val l = current
      copy(lines = all.updated(line, l.substring(0, previous) + l.substring(column)), row = line, col = previous)
    else if line > 0 then
      val above = all(line - 1)
      copy(lines = all.patch(line - 1, Vector(above + current), 2), row = line - 1, col = above.length)
    else this

  /** Deletes the character at the cursor; at the end of a line, joins the line below to it. */
  def delete: TextArea =
    val l = current
    if column < l.length then
      copy(lines = all.updated(line, l.substring(0, column) + l.substring(next)), row = line, col = column)
    else if line < all.size - 1 then
      copy(lines = all.patch(line, Vector(l + all(line + 1)), 2), row = line, col = column)
    else this

  /** One character left, or to the end of the line above. */
  def left: TextArea =
    if column > 0 then at(line, previous)
    else if line > 0 then at(line - 1, all(line - 1).length)
    else at(line, 0)

  /** One character right, or to the start of the line below. */
  def right: TextArea =
    if column < current.length then at(line, next)
    else if line < all.size - 1 then at(line + 1, 0)
    else at(line, column)

  def up: TextArea = at((line - 1).max(0), col)
  def down: TextArea = at((line + 1).min(all.size - 1), col)
  def home: TextArea = at(line, 0)
  def end: TextArea = at(line, current.length)

  /** Moves the cursor up by `h` lines, the view height. */
  def pageUp(h: Int): TextArea = at((line - h.max(1)).max(0), col)

  /** Moves the cursor down by `h` lines, the view height. */
  def pageDown(h: Int): TextArea = at((line + h.max(1)).min(all.size - 1), col)

  /** Scrolls as little as possible so the cursor line is one of the `height` lines shown, without leaving lines empty
    * at the bottom while lines are scrolled out at the top.
    */
  def fit(height: Int): TextArea =
    val h = height.max(1)
    val t =
      if line < top then line
      else if line >= top + h then line - h + 1
      else top
    copy(top = t.min(all.size - h).max(0))

  /** Applies an editing key in a view `height` lines high, then [[fit]]s it: a character, the text of a paste (its
    * lines as they are), Enter (a new line, indented like the old one), Tab (two spaces), Backspace, Delete, the
    * arrows, Home and End (of the line), PgUp and PgDn. Other keys leave the text unchanged.
    */
  def handle(key: Key, height: Int): TextArea =
    val next = key match
      case Key.Ch(cp)    => insert(cp)
      case Key.Paste(ks) => insertText(Key.text(ks))
      case Key.Enter     => newline
      case Key.Tab       => insert(' ').insert(' ')
      case Key.Backspace => backspace
      case Key.Delete    => delete
      case Key.Left      => left
      case Key.Right     => right
      case Key.Up        => up
      case Key.Down      => down
      case Key.Home      => home
      case Key.End       => end
      case Key.PageUp    => pageUp(height)
      case Key.PageDown  => pageDown(height)
      case _             => this
    next.fit(height)

  /** The index of the first column shown in a view `width` cells wide; it jumps by half a view, like
    * [[TextInput.window]], so the cursor is always visible.
    */
  def window(width: Int): Int = TextInput(current, column).window(width)

  /** Draws the lines from `top` into `rect` in [[Role.Input]]. With `focused`, all lines are scrolled sideways to the
    * cursor and the cursor cell is drawn inverted; otherwise the lines start at their first column and are cut with `…`
    * if they are too long.
    */
  def draw(buf: ScreenBuffer, rect: Rect, focused: Boolean = true): Unit =
    if !rect.isEmpty then
      val style = Theme(Role.Input)
      buf.fill(rect, style)
      val shift = if focused then window(rect.w) else 0
      for
        i <- 0 until rect.h
        index = top.max(0) + i
        if index < all.size
      do
        val l = all(index)
        val shown = if focused then Text.cells(l.slice(shift, shift + rect.w))
        else Text.fit(Text.cells(l.take(rect.w + 1)), rect.w)
        buf.put(rect.x, rect.y + i, shown, style)
      val y = line - top.max(0)
      if focused && y >= 0 && y < rect.h then
        val under = if column < current.length then Text.cells(current.charAt(column).toString) else " "
        buf.put(rect.x + column - shift, rect.y + y, under, style.inverted)

object TextArea:
  /** An area holding `text`, split at newlines (a `\r` before one is dropped), with the cursor at the start. */
  def of(text: String): TextArea = TextArea(text.split("\n", -1).toVector.map(_.stripSuffix("\r")))
