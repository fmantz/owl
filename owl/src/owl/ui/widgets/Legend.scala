// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Theme}
import owl.util.Text

/** The fixed list of features and the keys that switch to them, with the active feature highlighted. */
object Legend:
  /** The heading above the entries. */
  val Heading = "Legend"

  /** Draws the legend into `rect`: the heading (if there is a row to spare), then one row `[keyLabel] name` per entry.
    * The entry at index `active` is marked with `→` and drawn in [[Role.LegendActive]], the others in
    * [[Role.LegendNormal]]. Rows are cut with `…` to the width.
    */
  def draw(buf: ScreenBuffer, rect: Rect, active: Int, entries: Seq[(String, String)]): Unit =
    if !rect.isEmpty then
      buf.fill(rect, Theme(Role.Normal))
      val withHeading = rect.h > entries.size
      if withHeading then buf.put(rect.x, rect.y, Text.fit(Heading, rect.w), Theme(Role.Heading))
      val top = if withHeading then rect.y + 1 else rect.y
      for ((key, name), i) <- entries.zipWithIndex if top + i < rect.bottom do
        val isActive = i == active
        val row = (if isActive then "→ " else "  ") + s"[$key] " + Text.sanitize(name)
        buf.put(
          rect.x,
          top + i,
          Text.fit(row, rect.w),
          Theme(if isActive then Role.LegendActive else Role.LegendNormal)
        )
