// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Span, Theme}
import owl.util.Text

/** The F1 help: a centred framed box listing keys and what they do, in titled sections, scrollable by an offset. */
object HelpOverlay:
  /** The widest the box gets, including the frame. */
  val MaxWidth = 76

  private val MaxKeyWidth = 16

  /** The largest useful scroll offset for [[draw]] with the same arguments: the number of lines that don't fit. */
  def maxOffset(area: Rect, title: String, sections: Seq[(String, Seq[(String, String)])]): Int =
    val (box, lines) = layout(area, title, sections)
    (lines.size - (box.h - 2).max(0)).max(0)

  /** Draws the box centred in `area` with `title` in its frame. Each section is its heading followed by one row per
    * key: the key in [[Role.MenuKey]] in a column, then the description, wrapped under itself. The lines start at
    * `offset` (clamped to 0 – [[maxOffset]]); when they don't all fit, the bottom edge shows the range shown and
    * `▲`/`▼` for the directions that have more.
    */
  def draw(
      buf: ScreenBuffer,
      area: Rect,
      title: String,
      sections: Seq[(String, Seq[(String, String)])],
      offset: Int = 0
  ): Unit =
    val (box, lines) = layout(area, title, sections)
    if box.w >= 5 && box.h >= 3 then
      buf.fill(box, Theme(Role.Normal))
      Frame.draw(buf, box, Role.Border, Some(title), Role.Title)
      val inner = box.inset(2, 1)
      val off = offset.min(lines.size - inner.h).max(0)
      for i <- 0 until inner.h if off + i < lines.size do
        DialogBox.line(buf, inner.x, inner.y + i, inner.w, lines(off + i))
      if lines.size > inner.h then
        val up = if off > 0 then "▲" else ""
        val down = if off + inner.h < lines.size then "▼" else ""
        val label = s" ${off + 1}-${off + inner.h}/${lines.size} $up$down "
        if Text.width(label) <= box.w - 4 then
          buf.put(box.right - 2 - Text.width(label), box.bottom - 1, label, Theme(Role.Title))

  /** The box in `area` and all content lines. The text width fits the widest line, leaving a margin in `area`. */
  private def layout(
      area: Rect,
      title: String,
      sections: Seq[(String, Seq[(String, String)])]
  ): (Rect, Vector[Seq[Span]]) =
    val keys = sections.flatMap(_._2)
    val keyWidth = keys.map((k, _) => Text.width(Text.sanitize(k))).maxOption.getOrElse(0).min(MaxKeyWidth)
    val wanted = sections.map((h, _) => Text.width(Text.sanitize(h))) ++
      keys.map((_, d) => keyWidth + 4 + Text.width(Text.sanitize(d))) :+
      (Text.width(Text.sanitize(title)) + 2)
    val w = wanted.max.min(MaxWidth - 4).min(area.w - 6).max(1)
    val lines = content(sections, keyWidth.min(w / 2), w)
    (DialogBox.centred(area, w + 4, (lines.size + 2).min(area.h - 2)), lines)

  private def content(sections: Seq[(String, Seq[(String, String)])], keyWidth: Int, w: Int): Vector[Seq[Span]] =
    val descWidth = (w - keyWidth - 4).max(1)
    val indent = " " * (keyWidth + 4)
    sections.toVector.zipWithIndex.flatMap { case ((heading, keys), s) =>
      val gap = if s > 0 then Vector(Nil) else Vector.empty
      val rows = keys.toVector.flatMap: (key, description) =>
        val k = Text.fit(Text.sanitize(key), keyWidth)
        val desc = Text.wrap(description, descWidth)
        val first = List(Span("  "), Span(k, Role.MenuKey), Span(" " * (keyWidth - Text.width(k) + 2)), Span(desc.head))
        first +: desc.tail.map(d => List(Span(indent + d)))
      gap ++ (List(Span(Text.sanitize(heading), Role.Heading)) +: rows)
    }
