// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Theme}
import owl.util.{Text, Units}

/** Horizontal bars made of full blocks plus one partial block, at a resolution of 1/8 cell. */
object Bar:
  private val Partials = Vector("", "▏", "▎", "▍", "▌", "▋", "▊", "▉")

  /** The bar for `fraction` (clamped to 0–1, NaN counts as 0) in exactly `width` cells: full blocks, at most one
    * partial block, then spaces.
    */
  def text(width: Int, fraction: Double): String =
    if width <= 0 then ""
    else
      val eighths = Math.round(clampFraction(fraction) * width * 8).toInt
      val bar = "█" * (eighths / 8) + Partials(eighths % 8)
      bar + " " * (width - Text.width(bar))

  /** Draws the bar for `fraction` at `(x, y)` in `width` cells, in `role` or by default in the meter role of the
    * fraction ([[Theme.meter]]).
    */
  def draw(buf: ScreenBuffer, x: Int, y: Int, width: Int, fraction: Double, role: Option[Role] = None): Unit =
    buf.put(x, y, text(width, fraction), Theme(role.getOrElse(defaultRole(fraction))))

  /** Draws a labelled meter in `width` cells, e.g. `CPU0 [████      42%]`. The text at the right end defaults to the
    * percentage of `fraction`; the bar takes the room left between the brackets. If the text leaves no room for the
    * bar, the text is left out.
    */
  def meter(
      buf: ScreenBuffer,
      x: Int,
      y: Int,
      width: Int,
      label: String,
      fraction: Double,
      text: Option[String] = None,
      role: Option[Role] = None
  ): Unit =
    if width > 0 then
      val normal = Theme(Role.Normal)
      buf.fill(Rect(x, y, width, 1), normal)
      val prefix = if label.isEmpty then "[" else Text.sanitize(label) + " ["
      val shown = Text.fit(prefix, width - 1)
      buf.put(x, y, shown, normal)
      val start = x + Text.width(shown)
      val inner = width - Text.width(prefix) - 1
      if inner > 0 then
        val value = text.map(Text.sanitize).getOrElse(Text.padLeft(Units.percent(clampFraction(fraction) * 100), 4))
        val barWidth = inner - Text.width(value) - 1
        if barWidth >= 1 then
          draw(buf, start, y, barWidth, fraction, role)
          buf.put(start + barWidth + 1, y, value, normal)
        else draw(buf, start, y, inner, fraction, role)
        buf.put(start + inner, y, "]", normal)

  private def defaultRole(fraction: Double): Role = Theme.meter(clampFraction(fraction) * 100)

  private def clampFraction(f: Double): Double = if f.isNaN then 0.0 else f.max(0.0).min(1.0)
