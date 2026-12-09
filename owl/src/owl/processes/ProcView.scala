// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import owl.ui.{Rect, Role, ScreenBuffer, Span, Theme}
import owl.ui.widgets.{Align, Bar, Column, ColumnWidth, ListCursor, Spinner, Table}
import owl.util.{Text, Units}

/** The CPU meters of the header: `cols` columns of `rows` meters each. */
final case class MeterGrid(cols: Int, rows: Int):
  def slots: Int = cols * rows

/** The layout and drawing of the Processes feature: the header meters and the process table, or the detail view. */
object ProcView:
  /** The narrowest CPU meter. */
  val MinMeterWidth = 20

  /** The fewest bar cells of a narrow CPU meter, one without the percentage, for many cores. */
  val MinCompactBar = 3

  /** The rows of the process table, its header included, that the meters always leave. */
  val MinTableRows = 5

  /** A command column at least this wide shows the command line, a narrower one only the name. */
  val CommandLineWidth = 24

  /** The width of the mini bar in the CPU% column. */
  val CpuBarWidth = 5

  /** The thread table rows, its header included, that the command line always leaves in the detail view. */
  val MinThreadRows = 4

  private val Columns: Vector[Column] = Vector(
    Column("PID", ColumnWidth.Fixed(7), Align.Right),
    Column("USER", ColumnWidth.Fixed(8)),
    Column(Text.padLeft("CPU%", 6), ColumnWidth.Fixed(7 + CpuBarWidth)),
    Column(Text.padLeft("MEM", 10), ColumnWidth.Fixed(16)),
    Column("THR", ColumnWidth.Fixed(4), Align.Right),
    Column("LAST", ColumnWidth.Fixed(4), Align.Right),
    Column("CORES", ColumnWidth.Fixed(7)),
    Column("COMMAND", ColumnWidth.Flex())
  )

  private val ThreadColumns: Vector[Column] = Vector(
    Column("TID", ColumnWidth.Fixed(8), Align.Right),
    Column("CORE", ColumnWidth.Fixed(5), Align.Right),
    Column("NAME", ColumnWidth.Flex())
  )

  /** The meter grid for `cores` cores in `area`: 2 to 4 columns, one more for every 4 cores as far as the width allows
    * meters of [[MinMeterWidth]], and as many rows as the cores need, but no more than leave [[MinTableRows]] and the
    * memory row. If that holds too few cores, more and narrower columns follow, down to [[compactWidth]].
    */
  def grid(cores: Int, area: Rect): MeterGrid =
    val fit = (area.w / MinMeterWidth).min(4).max(2)
    val maxRows = (area.h - 1 - MinTableRows).max(1)
    val wanted = ((cores + 3) / 4).max(2).min(fit)
    val needed = (cores + maxRows - 1) / maxRows
    val compactFit = (area.w + 1) / (compactWidth(cores) + 1)
    val cols = if needed <= wanted then wanted else needed.min(compactFit).max(wanted)
    MeterGrid(cols, ((cores + cols - 1) / cols).max(1).min(maxRows))

  /** The narrowest meter for `cores` cores: the widest core number, ` [`, [[MinCompactBar]] cells and `]`. */
  def compactWidth(cores: Int): Int = (cores - 1).max(0).toString.length + 3 + MinCompactBar

  /** The meters for `usage` in `slots` places, as `(label, percent)`. If the cores don't fit, the last place sums up
    * the rest: labelled `+N` for N cores, with their average usage.
    */
  def coreMeters(usage: CpuUsage, slots: Int): Vector[(String, Double)] =
    val cores = usage.cores
    if cores.size <= slots then cores.map(c => (c.core.toString, c.percent))
    else
      val (shown, rest) = cores.splitAt((slots - 1).max(0))
      shown.map(c => (c.core.toString, c.percent)) :+ (s"+${rest.size}", rest.map(_.percent).sum / rest.size)

  /** The header height: the CPU meter rows and the memory row. */
  def headerHeight(s: ProcState): Int = grid(s.usage.cores.size, s.area).rows + 1

  /** Where the process table goes: below the header, above the search field while it is open. */
  def tableRect(s: ProcState): Rect =
    val rest = s.area.splitTop(headerHeight(s))._2
    if s.searchField.isDefined then rest.splitBottom(1)._1 else rest

  /** The rows of the table body, the view height of the cursor. */
  def bodyHeight(s: ProcState): Int = (tableRect(s).h - 1).max(1)

  /** Draws the list view into `area`: the header meters, the process table and the search field while it is open. */
  def drawList(buf: ScreenBuffer, s: ProcState): Unit =
    val area = s.area
    buf.fill(area, Theme(Role.Normal))
    drawHeader(buf, area.splitTop(headerHeight(s))._1, s)
    drawTable(buf, tableRect(s), s)
    for field <- s.searchField do
      val y = area.bottom - 1
      val label = "Search: "
      buf.put(area.x, y, label, Theme(Role.Heading))
      field.draw(buf, area.x + Text.width(label), y, (area.w - Text.width(label)).max(0))

  /** Draws the CPU meters, in columns from top to bottom (`0 [████ 37%]`, too narrow for the percentage `0 [███]`), the
    * last column taking any spare cell, and below them the Mem and Swap bars with used and total size. Before the first
    * snapshot only a note is shown.
    */
  def drawHeader(buf: ScreenBuffer, rect: Rect, s: ProcState): Unit =
    s.snapshot match
      case None =>
        buf.put(rect.x, rect.y, Text.fit(s"${Spinner.frame(s.tick)} Reading /proc…", rect.w), Theme(Role.Normal))
      case Some(snap) =>
        val g = grid(s.usage.cores.size, s.area)
        val width = (rect.w - (g.cols - 1)) / g.cols
        val meters = coreMeters(s.usage, g.slots)
        val labelWidth = meters.map(m => Text.width(m._1)).maxOption.getOrElse(1)
        for ((label, percent), i) <- meters.zipWithIndex do
          val (col, row) = (i / g.rows, i % g.rows)
          val x = rect.x + col * (width + 1)
          val w = if col == g.cols - 1 then rect.right - x else width
          Bar.meter(buf, x, rect.y + row, w, Text.padLeft(label, labelWidth), percent / 100)
        val y = rect.y + g.rows
        val half = (rect.w - 1) / 2
        val mem = snap.mem
        memMeter(buf, rect.x, y, half, "Mem", mem.memUsed, mem.memTotal)
        memMeter(buf, rect.x + half + 1, y, rect.w - half - 1, "Swap", mem.swapUsed, mem.swapTotal)

  /** `Mem  [██████       3.8 GiB/7.8 GiB]`; without any of it, `none`. */
  private def memMeter(buf: ScreenBuffer, x: Int, y: Int, width: Int, label: String, used: Long, total: Long): Unit =
    val text = if total <= 0 then "none" else s"${Units.bytes(used)}/${Units.bytes(total)}"
    val fraction = if total <= 0 then 0.0 else used.toDouble / total
    Bar.meter(buf, x, y, width, Text.padRight(label, 4), fraction, Some(text))

  /** Draws the process table into `rect`; without rows, a hint in the middle of its body. */
  def drawTable(buf: ScreenBuffer, rect: Rect, s: ProcState): Unit =
    if !rect.isEmpty then
      val wide = Table.widths(Columns, rect.w).last >= CommandLineWidth
      Table.draw(buf, rect, Columns, s.rows.size, s.cursor)(i => tableRow(s.rows(i), wide))
      if s.rows.isEmpty then drawHint(buf, Rect(rect.x, rect.y + 1, rect.w, rect.h - 1), hint(s))

  /** The table row of `r`: the CPU% with a mini bar (full at one busy core), RSS and MEM%, and the command line if
    * `wide`, else the name.
    */
  def tableRow(r: ProcRow, wide: Boolean): Table.Row =
    Vector(
      Table.cell(r.pid.toString),
      Table.cell(r.user),
      List(
        Span(Text.padLeft(Units.decimal(r.cpu, 1), 6) + " "),
        Span(Bar.text(CpuBarWidth, r.cpu / 100), Theme.meter(r.cpu))
      ),
      Table.cell(Text.padLeft(Units.bytes(r.rssBytes), 10) + " " + Text.padLeft(memPercent(r.memPercent), 5)),
      Table.cell(r.threads.toString),
      Table.cell(r.lastCore.toString),
      Table.cell(r.allowedCores),
      Table.cell(if wide then r.command else r.name)
    )

  /** `5.1%`, and `100%` without a decimal so it fits five cells. */
  private def memPercent(p: Double): String = Units.percent(p, if p >= 99.95 then 0 else 1)

  /** What the empty table says. */
  def hint(s: ProcState): String =
    if s.snapshot.isEmpty then
      if s.error.isDefined then "The process list could not be read" else "Reading the process list…"
    else if s.search.nonEmpty then s"No process matches \"${s.search}\""
    else if s.ownOnly then s"No processes of uid ${s.uid}"
    else "No processes"

  private def drawHint(buf: ScreenBuffer, body: Rect, text: String): Unit =
    if !body.isEmpty then
      val lines = Text.wrap(text, body.w).take(body.h)
      val top = body.y + (body.h - lines.size) / 2
      for (line, i) <- lines.zipWithIndex do
        buf.put(body.x + (body.w - Text.width(line)) / 2, top + i, line, Theme(Role.Normal))

  /** The lines above the thread table of the detail view `d`, `width` cells wide: the process figures from the latest
    * snapshot (or that the process is gone), then its command line, wrapped, and a blank line. The command line gets as
    * many lines as leave [[MinThreadRows]] of `height` to the threads; if it needs more, they show it from line
    * `d.commandScroll` (clamped), and `▲` and `▼` in the right column say that lines are scrolled out.
    */
  def detailLines(s: ProcState, d: Detail, width: Int, height: Int): Vector[Vector[Span]] =
    val row = s.all.find(_.pid == d.pid)
    val head = Vector(Span(s"PID ${d.pid}", Role.Heading), Span(s" · ${d.name}")) ++
      row.toVector.flatMap(r => Vector(Span(s" · user ${r.user} · state ${r.state}")))
    val figures = row match
      case Some(r) =>
        Vector(
          Span(
            s"CPU ${Units.percent(r.cpu, 1)} · MEM ${Units.bytes(r.rssBytes)} (${memPercent(r.memPercent)}) · " +
              s"threads ${r.threads} · last core ${r.lastCore} · cores ${r.allowedCores}"
          )
        )
      case None if s.snapshot.isDefined => Vector(Span(s"! Process ${d.pid} is no longer running", Role.StatusWarn))
      case None                         => Vector.empty
    val (wrapped, room) = commandLines(d, width, height)
    val max = (wrapped.size - room).max(0)
    val offset = d.commandScroll.max(0).min(max)
    val command = wrapped
      .slice(offset, offset + room)
      .zipWithIndex
      .map: (l, i) =>
        val mark = if i == 0 && offset > 0 then "▲" else if i == room - 1 && offset < max then "▼" else ""
        if max == 0 then Vector(Span(l)) else Vector(Span(Text.padRight(l, width - 1)), Span(mark, Role.Heading))
    Vector(head, figures, Vector(Span("Command line", Role.Heading))) ++ command :+ Vector()

  /** The command line of `d` wrapped to `width` cells, and the lines it gets in the detail view of `height` rows. A
    * command line that needs more is wrapped one cell narrower, leaving the right column to `▲` and `▼`.
    */
  def commandLines(d: Detail, width: Int, height: Int): (Vector[String], Int) =
    val room = (height - 4 - MinThreadRows).max(1)
    val wrapped = wrapCommand(d.command, width)
    (if wrapped.size <= room then wrapped else wrapCommand(d.command, width - 1), room)

  /** The latest command lines wrapped by [[wrapCommand]], with the text and width they were wrapped at. */
  @volatile private var wraps: List[(String, Int, Vector[String])] = Nil

  /** `command` wrapped to `width` cells. The detail view needs this several times a frame and on every tick, and a
    * command line can be megabytes long, so the last two results (at the width with and without the scroll marks) are
    * kept; the copies of a [[Detail]] share its command string, which is matched by identity.
    */
  private def wrapCommand(command: String, width: Int): Vector[String] =
    val known = wraps
    known.collectFirst { case (c, w, lines) if (c eq command) && w == width => lines } match
      case Some(lines) => lines
      case None        =>
        val lines = Text.wrap(command, width, keepSpaces = true)
        wraps = ((command, width, lines) :: known).take(2)
        lines

  /** The largest useful [[Detail.commandScroll]] in `area`: 0 unless the command line needs more lines than it gets. */
  def maxCommandScroll(d: Detail, area: Rect): Int =
    val (wrapped, room) = commandLines(d, area.w, area.h)
    (wrapped.size - room).max(0)

  /** Where the thread table of the detail view goes in `area`. */
  def threadsRect(s: ProcState, d: Detail, area: Rect): Rect =
    area.splitTop(detailLines(s, d, area.w, area.h).size)._2

  /** Draws the detail view `d` into `area`: [[detailLines]], then the threads with the core each runs on. */
  def drawDetail(buf: ScreenBuffer, area: Rect, s: ProcState, d: Detail): Unit =
    buf.fill(area, Theme(Role.Normal))
    val lines = detailLines(s, d, area.w, area.h)
    for (line, i) <- lines.zipWithIndex if i < area.h do
      Span.draw(buf, area.x, area.y + i, Span.fit(line.map(sp => sp.copy(text = Text.sanitize(sp.text))), area.w))
    val rect = threadsRect(s, d, area)
    if !rect.isEmpty then
      Table.draw(buf, rect, ThreadColumns, d.threadCount, d.cursor): i =>
        d.threadAt(i).fold(Vector.empty[Seq[Span]]) { t =>
          Vector(Table.cell(t.tid.toString), Table.cell(t.core.toString), Table.cell(t.name))
        }
      val body = Rect(rect.x, rect.y + 1, rect.w, rect.h - 1)
      d.error match
        case Some(e)           => drawHint(buf, body, s"✗ $e")
        case None if !d.loaded => drawHint(buf, body, s"${Spinner.frame(s.tick)} Reading the threads…")
        case None              => ()

  /** The rows of the thread table body in `area`, the view height of the detail cursor. */
  def threadsBodyHeight(s: ProcState, d: Detail, area: Rect): Int = (threadsRect(s, d, area).h - 1).max(1)

  /** `c` fitted to the threads of `d` in `area`. */
  def fitThreads(s: ProcState, d: Detail, c: ListCursor, area: Rect): ListCursor =
    c.fit(d.threadCount, threadsBodyHeight(s, d, area))
