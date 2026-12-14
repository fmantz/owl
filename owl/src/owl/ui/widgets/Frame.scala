// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Theme}
import owl.util.Text

/** Box-drawing borders: `┌─┐│└┘`, with `├ ┤ ┬ ┴` junctions for dividers. */
object Frame:
  /** Draws a border around `rect` in `role`, leaving the inside as it is. A title goes into the top edge in
    * `titleRole`. Rects smaller than 2×2 draw nothing.
    */
  def draw(
      buf: ScreenBuffer,
      rect: Rect,
      role: Role,
      title: Option[String] = None,
      titleRole: Role = Role.Title
  ): Unit =
    if rect.w >= 2 && rect.h >= 2 then
      val style = Theme(role)
      val edge = "─" * (rect.w - 2)
      buf.put(rect.x, rect.y, "┌" + edge + "┐", style)
      for row <- rect.y + 1 until rect.bottom - 1 do
        buf.put(rect.x, row, "│", style)
        buf.put(rect.right - 1, row, "│", style)
      buf.put(rect.x, rect.bottom - 1, "└" + edge + "┘", style)
      title.foreach(this.title(buf, rect, _, titleRole))

  /** Draws ` text ` into the top edge of `rect`, keeping a corner and one `─` free at each end: `┌─ text ───┐`. The
    * text is sanitized and cut with `…` to fit; nothing is drawn if not even one character fits.
    */
  def title(buf: ScreenBuffer, rect: Rect, text: String, role: Role, align: Align = Align.Left): Unit =
    val room = rect.w - 6
    if room >= 1 && rect.h >= 1 then
      val label = " " + Text.fit(Text.sanitize(text), room) + " "
      val w = Text.width(label)
      val x = align match
        case Align.Left   => rect.x + 2
        case Align.Right  => rect.right - 2 - w
        case Align.Center => rect.x + (rect.w - w) / 2
      buf.put(x, rect.y, label, Theme(role))

  /** Draws a divider `├───┤` across the full width of `rect` at row `y`, joining its side borders. */
  def horizontalDivider(buf: ScreenBuffer, rect: Rect, y: Int, role: Role): Unit =
    if rect.w >= 2 then buf.put(rect.x, y, "├" + "─" * (rect.w - 2) + "┤", Theme(role))

  /** Draws a divider at column `x` from row `top` to row `bottom`, both inclusive: `┬` joins the border or divider
    * above, `┴` the one below.
    */
  def verticalDivider(buf: ScreenBuffer, x: Int, top: Int, bottom: Int, role: Role): Unit =
    if bottom > top then
      val style = Theme(role)
      buf.put(x, top, "┬", style)
      for row <- top + 1 until bottom do buf.put(x, row, "│", style)
      buf.put(x, bottom, "┴", style)
