// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Span, Theme}
import owl.util.Text

/** How wide a table column is. */
enum ColumnWidth:
  /** Exactly `cells` wide. */
  case Fixed(cells: Int)

  /** A share of the width the fixed columns leave, proportional to `weight` (at least 1). */
  case Flex(weight: Int = 1)

/** A table column: header title, width and the alignment of its header and cells. */
final case class Column(title: String, width: ColumnWidth, align: Align = Align.Left)

/** A table with a header row and a scrolling body; one space separates the columns. */
object Table:
  /** One row of the table: the spans of each column's cell, in column order. Missing cells are empty. */
  type Row = Seq[Seq[Span]]

  /** A cell of plain text in one role. */
  def cell(text: String, role: Role = Role.Normal): Seq[Span] = List(Span(text, role))

  /** The width of each column in a table `total` cells wide. Flex columns share what the fixed columns and separators
    * leave; the remainder of an uneven split goes to the first flex columns. Columns past the right edge are cut, down
    * to width 0.
    */
  def widths(columns: Seq[Column], total: Int): Vector[Int] =
    val separators = (columns.size - 1).max(0)
    val fixed = columns.map(_.width).collect { case ColumnWidth.Fixed(n) => n.max(0) }.sum
    val weights = columns.map(_.width).collect { case ColumnWidth.Flex(w) => w.max(1) }
    val free = (total - separators - fixed).max(0)
    val weightSum = weights.sum.max(1)
    val shares = weights.map(w => free * w / weightSum)
    val extra = free - shares.sum
    val flexWidths = shares.zipWithIndex.map((s, i) => if i < extra then s + 1 else s).iterator
    val wanted = columns.map: c =>
      c.width match
        case ColumnWidth.Fixed(n) => n.max(0)
        case ColumnWidth.Flex(_)  => flexWidths.next()
    val starts = wanted.scanLeft(0)((x, w) => x + w + 1)
    wanted.zip(starts).map((w, x) => w.min(total - x).max(0)).toVector

  /** Draws a table of `size` rows into `area`: the header row in [[Role.Heading]], then the rows that fit, scrolled
    * with `cursor` (see [[ListCursor.fit]]). Only the rows on screen are built, row `i` by `row(i)`. With `highlight`,
    * the selected row is painted across the full width in [[Role.Selection]]. Cell text is sanitized and cut with `…`
    * when it is wider than its column; only the start that can show is looked at, so a long cell costs no more.
    */
  def draw(
      buf: ScreenBuffer,
      area: Rect,
      columns: Seq[Column],
      size: Int,
      cursor: ListCursor,
      highlight: Boolean = true
  )(row: Int => Row): Unit =
    if !area.isEmpty then
      buf.fill(area, Theme(Role.Normal))
      val ws = widths(columns, area.w)
      drawRow(buf, area.x, area.y, columns, ws, columns.map(c => cell(c.title, Role.Heading)), None)
      val bodyHeight = area.h - 1
      if bodyHeight > 0 then
        val c = cursor.fit(size, bodyHeight)
        for
          i <- 0 until bodyHeight
          index = c.offset + i
          if index < size
        do
          val y = area.y + 1 + i
          val selected = highlight && index == c.selected
          if selected then buf.fill(Rect(area.x, y, area.w, 1), Theme(Role.Selection))
          drawRow(buf, area.x, y, columns, ws, row(index), Option.when(selected)(Role.Selection))

  private def drawRow(
      buf: ScreenBuffer,
      x0: Int,
      y: Int,
      columns: Seq[Column],
      ws: Vector[Int],
      row: Row,
      role: Option[Role]
  ): Unit =
    var x = x0
    for (col, i) <- columns.zipWithIndex if ws(i) > 0 do
      val w = ws(i)
      val spans = Span.fit(row.lift(i).getOrElse(Nil).map(s => s.copy(text = Text.sanitize(s.text, w + 1))), w)
      val gap = w - Span.width(spans)
      val lead = col.align match
        case Align.Left   => 0
        case Align.Right  => gap
        case Align.Center => gap / 2
      Span.draw(buf, x + lead, y, spans, role)
      x += w + 1
