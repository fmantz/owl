// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

/** A one-cell activity indicator that turns once per tick. */
object Spinner:
  private val Frames = Vector("|", "/", "-", "\\")

  /** The frame for `tick`; any Int works, including negative ones. */
  def frame(tick: Int): String = Frames(Math.floorMod(tick, Frames.size))
