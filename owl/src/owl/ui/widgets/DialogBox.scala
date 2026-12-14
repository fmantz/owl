// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Span, Theme}
import owl.util.Text

/** Shared geometry and drawing of the centred dialog boxes. */
private[owl] object DialogBox:
  /** A `w`×`h` box centred in `area`, shrunk to fit it. */
  def centred(area: Rect, w: Int, h: Int): Rect =
    val bw = w.min(area.w).max(0)
    val bh = h.min(area.h).max(0)
    Rect(area.x + (area.w - bw) / 2, area.y + (area.h - bh) / 2, bw, bh)

  /** The width of a form dialog in `area`: [[FormDialog.Width]], shrunk to leave a cell on either side. */
  def formWidth(area: Rect): Int = FormDialog.Width.min(area.w - 2)

  /** The area inside the frame of `box`, with a margin of one cell left and right. */
  def inner(box: Rect): Rect = box.inset(2, 1)

  /** The width of [[inner]] for a box `w` cells wide. */
  def innerWidth(w: Int): Int = inner(Rect(0, 0, w, 0)).w

  /** The inline `error` of a dialog, marked `✗` and wrapped to `width` cells. */
  def errorLines(error: Option[String], width: Int): Vector[String] =
    error.map(e => Text.wrap("✗ " + e, width)).getOrElse(Vector.empty)

  /** Fills `box` in `fill` and draws its frame in `frame`, with an optional title in the frame role. */
  def draw(buf: ScreenBuffer, box: Rect, fill: Role, frame: Role, title: Option[String] = None): Unit =
    buf.fill(box, Theme(fill))
    Frame.draw(buf, box, frame, title, frame)

  /** Draws `spans` at `(x, y)`, cut with `…` to `width` cells. */
  def line(buf: ScreenBuffer, x: Int, y: Int, width: Int, spans: Seq[Span]): Unit =
    Span.draw(buf, x, y, Span.fit(spans, width))
