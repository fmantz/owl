// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Key, Rect, Role, ScreenBuffer, Theme}
import owl.util.Text

/** A one-line text field: `value` and the `cursor` position in it, from 0 to `value.length`. The value is kept as it
  * is, so editing a field changes only what was edited; it is drawn one cell per char through [[Text.cells]], so a wide
  * character shows as `?`. An out-of-range cursor is treated as clamped, and one inside a surrogate pair as before it.
  */
final case class TextInput(value: String = "", cursor: Int = 0):
  /** The cursor clamped to the value. */
  def position: Int = Text.codePointStart(value, cursor.max(0).min(value.length))

  /** Inserts the character with code point `cp` at the cursor. Control characters and lone surrogates are ignored. */
  def insert(cp: Int): TextInput = insertText(Character.toString(cp))

  /** Inserts the characters of `s` at the cursor in one edit, e.g. pasted text. Control characters and lone surrogates
    * are left out, as by [[insert]].
    */
  def insertText(s: String): TextInput =
    val t = Text.typeable(s)
    if t.isEmpty then this
    else TextInput(value.substring(0, position) + t + value.substring(position), position + t.length)

  /** Deletes the character before the cursor. */
  def backspace: TextInput =
    if position == 0 then this
    else TextInput(value.substring(0, previous) + value.substring(position), previous)

  /** Deletes the character at the cursor. */
  def delete: TextInput =
    if position >= value.length then this
    else TextInput(value.substring(0, position) + value.substring(next), position)

  def left: TextInput = copy(cursor = if position == 0 then 0 else previous)
  def right: TextInput = copy(cursor = if position >= value.length then value.length else next)

  /** The position one character (a whole surrogate pair) before and after the cursor. */
  private def previous: Int = value.offsetByCodePoints(position, -1)
  private def next: Int = value.offsetByCodePoints(position, 1)
  def home: TextInput = copy(cursor = 0)
  def end: TextInput = copy(cursor = value.length)

  /** Applies an editing key: a character, the characters of a paste (without its newlines), Backspace, Delete, ←, →,
    * Home or End. Other keys leave the field unchanged; Enter and Esc are for the caller.
    */
  def handle(key: Key): TextInput = key match
    case Key.Ch(cp)    => insert(cp)
    case Key.Paste(ks) => insertText(Key.text(ks))
    case Key.Backspace => backspace
    case Key.Delete    => delete
    case Key.Left      => left
    case Key.Right     => right
    case Key.Home      => home
    case Key.End       => end
    case _             => this

  /** The index of the first character shown in a field `width` cells wide. The view jumps by half a field when the
    * cursor would leave it, so the cursor (which may sit after the last character) is always visible.
    */
  def window(width: Int): Int =
    val w = width.max(1)
    if position < w then 0
    else
      val step = (w / 2).max(1)
      ((position - w) / step + 1) * step

  /** Draws the field at `(x, y)` in `width` cells in `role`, [[Role.Input]] unless e.g. a disabled field is dimmed.
    * With `focused`, the text is scrolled to the cursor and the cursor cell is drawn inverted; otherwise the start of
    * the text is shown, cut with `…` if it is too long.
    */
  def draw(buf: ScreenBuffer, x: Int, y: Int, width: Int, focused: Boolean = true, role: Role = Role.Input): Unit =
    if width > 0 then
      val style = Theme(role)
      buf.fill(Rect(x, y, width, 1), style)
      if focused then
        val start = window(width)
        buf.put(x, y, Text.cells(value.slice(start, start + width)), style)
        val under = if position < value.length then Text.cells(value.charAt(position).toString) else " "
        buf.put(x + position - start, y, under, style.inverted)
      else buf.put(x, y, Text.fit(Text.cells(value), width), style)

object TextInput:
  /** A field holding `value`, with the cursor at its end. */
  def of(value: String): TextInput = TextInput(value, value.length)
