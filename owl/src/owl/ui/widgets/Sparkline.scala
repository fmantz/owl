// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

/** One-row charts of a series with the block characters `▁▂▃▄▅▆▇█`. */
object Sparkline:
  private val Levels = "▁▂▃▄▅▆▇█"

  /** The last `width` values as a sparkline of exactly `width` cells, the newest on the right and left-padded with
    * spaces while there are fewer values. Heights are scaled to the largest shown value; zero, negative and NaN values
    * get the lowest block.
    */
  def render(values: Seq[Double], width: Int): String =
    if width <= 0 then ""
    else
      val shown = values.takeRight(width).map(v => if v.isNaN then 0.0 else v.max(0.0))
      val max = shown.maxOption.getOrElse(0.0)
      val bars = shown.map: v =>
        val level = if max <= 0 || max.isInfinite then 0 else Math.round(v / max * 7).toInt
        Levels.charAt(level.max(0).min(7))
      " " * (width - shown.size) + bars.mkString

  /** The last `span` values as a sparkline of exactly `width` cells. When they do not fit, each cell shows the largest
    * of `ceil(span / width)` consecutive values, grouped from the newest, so the line still covers all of `span`; while
    * there are fewer values it is left-padded with spaces as if the rest were there.
    */
  def render(values: Seq[Double], width: Int, span: Int): String =
    if width <= 0 then ""
    else
      val per = ((span.max(1) + width - 1) / width).max(1)
      val merged = values.takeRight(span).reverse.grouped(per).map(_.filterNot(_.isNaN).maxOption.getOrElse(0.0))
      render(merged.toVector.reverse, width)
