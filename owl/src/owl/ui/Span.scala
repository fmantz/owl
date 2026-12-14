// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

import owl.util.Text

/** A run of text drawn in one role. Widgets take styled text as a sequence of spans. */
final case class Span(text: String, role: Role = Role.Normal)

object Span:
  /** The width of `spans` in cells. */
  def width(spans: Seq[Span]): Int = spans.iterator.map(s => Text.width(s.text)).sum

  /** `spans` cut to at most `width` cells. A cut is marked with `…` in the role of the span it falls into. */
  def fit(spans: Seq[Span], width: Int): Vector[Span] =
    if width <= 0 then Vector.empty
    else if this.width(spans) <= width then spans.toVector
    else
      val out = Vector.newBuilder[Span]
      var left = width - 1
      var cutRole = spans.head.role
      val it = spans.iterator
      var cut = false
      while !cut && it.hasNext do
        val s = it.next()
        val w = Text.width(s.text)
        if w <= left then
          out += s
          left -= w
        else
          if left > 0 then out += Span(Text.take(s.text, left), s.role)
          cutRole = s.role
          cut = true
      out += Span(Text.Ellipsis, cutRole)
      out.result()

  /** `spans` cut to at most `width` cells at the start of the last span, as [[Text.fitStart]] does, so that a path in
    * it keeps its end. If the spans before it leave less than two cells, it falls back to [[fit]].
    */
  def fitEnd(spans: Seq[Span], width: Int): Vector[Span] =
    if spans.isEmpty || this.width(spans) <= width then fit(spans, width)
    else
      val room = width - this.width(spans.init)
      if room < 2 then fit(spans, width)
      else spans.init.toVector :+ spans.last.copy(text = Text.fitStart(spans.last.text, room))

  /** Draws `spans` rightwards from `(x, y)`, each in its role, or all in `role` if given. Returns the cells written. */
  def draw(buf: ScreenBuffer, x: Int, y: Int, spans: Seq[Span], role: Option[Role] = None): Int =
    var col = x
    var written = 0
    for s <- spans do
      written += buf.put(col, y, s.text, Theme(role.getOrElse(s.role)))
      col += Text.width(s.text)
    written
