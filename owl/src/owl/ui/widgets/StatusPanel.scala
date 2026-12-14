// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Span, Theme}
import owl.util.{Text, Units}

/** How a [[StatusLine]] fits the width of the status area. A one-row line with a spare `priority` is left out when the
  * rows run short, the lowest priority first.
  */
enum LineFit:
  /** Cut with `…` at the end. */
  case Cut(priority: Option[Int] = None)

  /** Cut at the start of its last span, for a line that ends in a path, so that the file name or the current directory
    * stays visible.
    */
  case CutStart(priority: Option[Int] = None)

  /** Cut into several rows by cells, keeping every space, as a path must stay what it is. */
  case Wrap

  /** The priority of a line that may be left out. */
  def spare: Option[Int] = this match
    case Cut(priority)      => priority
    case CutStart(priority) => priority
    case Wrap               => None

/** One line of the status area: styled text, and how it fits the width. */
final case class StatusLine(spans: Vector[Span], fit: LineFit = LineFit.Cut()):
  /** The text without its styles. */
  def text: String = spans.map(_.text).mkString

object StatusLine:
  /** A line of `spans` that is cut at the end. */
  def of(spans: Span*): StatusLine = StatusLine(spans.toVector)

/** What a feature shows in the status area: lines of styled text and, while work is running, its progress as
  * `(done, total, label)`.
  */
final case class StatusView(lines: Vector[StatusLine] = Vector.empty, progress: Option[(Long, Long, String)] = None)

object StatusView:
  val empty: StatusView = StatusView()

  /** A view of plain text lines in [[Role.Normal]]. */
  def text(lines: String*): StatusView = StatusView(lines.toVector.map(l => StatusLine.of(Span(l))))

/** Draws a [[StatusView]] into the status area. */
object StatusPanel:
  /** Draws the lines of `view` from the top of `rect`, sanitized and fitted to the width as each says (see
    * [[LineFit]]), and the progress, if any, on the last row as a bar with `done/total` text:
    * `Scanning [████      12/254]`. Spare lines make room as needed, and lines that still don't fit are left out.
    */
  def draw(buf: ScreenBuffer, rect: Rect, view: StatusView): Unit =
    if !rect.isEmpty then
      buf.fill(rect, Theme(Role.Normal))
      val textRows = if view.progress.isDefined then rect.h - 1 else rect.h
      for (row, y) <- fitRows(view.lines, rect.w, textRows).zipWithIndex do Span.draw(buf, rect.x, rect.y + y, row)
      for (done, total, label) <- view.progress do
        val fraction = if total > 0 then done.toDouble / total else 0.0
        val text = s"${Units.grouped(done)}/${Units.grouped(total)}"
        Bar.meter(buf, rect.x, rect.bottom - 1, rect.w, label, fraction, Some(text), Some(Role.MeterLow))

  /** The rows to draw of `lines` at the width `w`: at most `rowsAvailable`, after the spare lines that have to go. */
  private[widgets] def fitRows(lines: Vector[StatusLine], w: Int, rowsAvailable: Int): Vector[Vector[Span]] =
    val rows = lines.map(rowsOf(_, w))
    val overflow = (rows.map(_.size).sum - rowsAvailable).max(0)
    val dropped = lines.zipWithIndex
      .flatMap((line, i) => line.fit.spare.map(_ -> i))
      .sorted
      .take(overflow)
      .map(_._2)
      .toSet
    rows.zipWithIndex.collect { case (r, i) if !dropped.contains(i) => r }.flatten.take(rowsAvailable)

  /** The rows of `line` at the width `w`. */
  private def rowsOf(line: StatusLine, w: Int): Vector[Vector[Span]] =
    val clean = line.spans.map(s => s.copy(text = Text.sanitize(s.text)))
    line.fit match
      case LineFit.Cut(_)      => Vector(Span.fit(clean, w))
      case LineFit.CutStart(_) => Vector(Span.fitEnd(clean, w))
      case LineFit.Wrap        => clean.flatMap(s => Text.wrapCells(s.text, w).map(t => Vector(s.copy(text = t))))
