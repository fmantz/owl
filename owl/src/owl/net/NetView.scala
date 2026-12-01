// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.sys.{Conn, SockAddr}
import owl.ui.{Rect, Role, ScreenBuffer, Span, Theme}
import owl.ui.widgets.{ListCursor, Sparkline, Spinner}
import owl.util.{Text, Units}

/** The widths of the host list's columns: IP, hostname, MAC and open ports. If `stacked`, the ports are not a column:
  * they go on lines of their own under the host's other columns.
  */
final case class HostColumns(ip: Int, name: Int, mac: Int, ports: Int, stacked: Boolean = false)

/** The layout and drawing of the Network feature: the host list on the left, a separator, and the traffic panel on the
  * right.
  */
object NetView:
  /** The most lines the open ports of a host wrap to unless it is selected; more ports are summed up as `+3 more`. */
  val MaxPortLines = 3

  /** The narrowest column of ports beside the other columns: `22/ssh, 80/http,` fits. */
  val MinPortsWidth = 16

  /** The narrowest column of hostnames beside the ports: its header fits. */
  val MinNameWidth = 8

  /** How far stacked port lines are indented, to tell them from the lines with the IPs. */
  private val PortsIndent = 2

  /** The width of a MAC address such as `aa:bb:cc:00:11:22`. */
  val MacWidth = 17

  /** The width of a rate such as `1023.9 KiB/s`. */
  private val RateWidth = 12

  /** The content `area` split into the host list (3/5 of the width, less a blank column), the column of the separator,
    * and the traffic panel after another blank column.
    */
  def split(area: Rect): (Rect, Int, Rect) =
    val left = area.w * 3 / 5
    val sep = area.x + left
    (
      Rect(area.x, area.y, (left - 1).max(0), area.h),
      sep,
      Rect(sep + 2, area.y, (area.right - sep - 2).max(0), area.h)
    )

  def listRect(area: Rect): Rect = split(area)._1

  def trafficRect(area: Rect): Rect = split(area)._3

  /** The column widths for `hosts` in a list `width` cells wide. IP and MAC take what their longest value needs (MAC
    * only its header while no host has one), the hostname what the longest name needs but at most half the rest and
    * without taking the ports below [[MinPortsWidth]], and the ports the remaining width. If the hostname and the ports
    * don't both fit, as with a MAC at 80 columns, the hostname takes all the rest and the ports are stacked.
    */
  def columns(hosts: HostTable, width: Int): HostColumns =
    val ip = hosts.ipWidth.max(2)
    val mac = if hosts.hasMac then MacWidth else 3
    val rest = (width - ip - mac - 3).max(0)
    if rest < MinNameWidth + MinPortsWidth then
      HostColumns(ip, (width - ip - mac - 2).max(0), mac, (width - PortsIndent).max(1), stacked = true)
    else
      val name = hosts.nameWidth.max(MinNameWidth).min(rest / 2).min(rest - MinPortsWidth)
      HostColumns(ip, name, mac, rest - name)

  /** The open `ports` as `22/ssh, 443/https`, wrapped at the spaces into lines of at most `width` cells. Beyond
    * `maxLines` lines the last line ends with the number of ports left out, e.g. `8080/http-alt, +3 more`. A host
    * without open ports gets `none`.
    */
  def portLines(ports: Vector[Int], width: Int, maxLines: Int = MaxPortLines): Vector[String] =
    val w = width.max(1)
    if ports.isEmpty then Vector("none")
    else
      val (lines, more) = pack(pieces(ports, 0), w, maxLines.max(1))
      if !more then lines.map(l => Text.fit(l.mkString(" "), w))
      else
        var last = lines.last
        var hidden = ports.size - lines.map(_.size).sum
        def withRest = (last :+ s"+$hidden more").mkString(" ")
        while last.nonEmpty && Text.width(withRest) > w do
          last = last.init
          hidden += 1
        lines.init.map(l => Text.fit(l.mkString(" "), w)) :+ Text.fit(withRest, w)

  /** The last result of [[allPortLines]] for `ports` at `width`, as fitted `lines` and as the `packed` pieces of each
    * line.
    */
  private final case class AllLines(
      ports: Vector[Int],
      width: Int,
      packed: Vector[Vector[String]],
      lines: Vector[String]
  )

  /** The last result of [[allPortLines]]: it is asked for several times per key press and frame, and a host can have
    * all 65535 ports open.
    */
  private var lastAllLines = AllLines(Vector.empty, 0, Vector.empty, Vector.empty)

  /** [[portLines]] with no port left out, for the selected host. The lines of the last result before the first port
    * that differs from it are kept, so ports a scan adds near the end cost about as much as they and the last line.
    */
  def allPortLines(ports: Vector[Int], width: Int): Vector[String] =
    val last = lastAllLines
    if (last.ports eq ports) && last.width == width then last.lines
    else if ports.isEmpty then portLines(ports, width)
    else
      val w = width.max(1)
      var same = 0
      if last.width == width then
        val (a, b) = (last.ports.iterator, ports.iterator)
        while a.hasNext && b.hasNext && a.next() == b.next() do same += 1
      // greedy packing breaks the lines before a piece as before if all pieces up to it are the same; the last same
      // port's piece may lose or gain its comma
      var kept = last.packed.size
      var from = last.ports.size
      while kept > 0 && from > same - 1 do
        kept -= 1
        from -= last.packed(kept).size
      val (more, _) = pack(pieces(ports, from.max(0)), w, Int.MaxValue)
      val next = AllLines(
        ports,
        width,
        last.packed.take(kept) ++ more,
        last.lines.take(kept) ++ more.map(l => Text.fit(l.mkString(" "), w))
      )
      lastAllLines = next
      next.lines

  /** The pieces of [[portLines]] for `ports` from index `from` on: their labels, each but the last with a comma. */
  private def pieces(ports: Vector[Int], from: Int): Iterator[String] =
    (from until ports.size).iterator.map(i => Services.label(ports(i)) + (if i < ports.size - 1 then "," else ""))

  /** The first `maxLines` lines of `pieces` packed greedily into lines of at most `w` cells, joined by spaces, and
    * whether pieces are left over; a piece wider than `w` gets its own line. No piece after these lines is taken, so
    * this costs O(`maxLines` × `w`) however many pieces there are.
    */
  private def pack(pieces: Iterator[String], w: Int, maxLines: Int): (Vector[Vector[String]], Boolean) =
    val lines = Vector.newBuilder[Vector[String]]
    var line = Vector.empty[String]
    var lineWidth = 0
    var count = 0
    var more = false
    while !more && pieces.hasNext do
      val piece = pieces.next()
      val pw = Text.width(piece)
      if line.nonEmpty && lineWidth + 1 + pw <= w then
        line :+= piece
        lineWidth += 1 + pw
      else if count == maxLines then more = true
      else
        if line.nonEmpty then lines += line
        line = Vector(piece)
        lineWidth = pw
        count += 1
    (lines += line).result() -> more

  /** The port lines of `host` in columns `cols`, with no port left out if it is `selected`. Stacked, no header says
    * what `none` would be about, so it is spelled out.
    */
  private def hostPorts(host: HostInfo, cols: HostColumns, selected: Boolean): Vector[String] =
    if cols.stacked && host.openPorts.isEmpty then Vector("no open ports")
    else if selected then allPortLines(host.openPorts, cols.ports)
    else portLines(host.openPorts, cols.ports)

  /** The number of lines the host at an index of `hosts` takes in a list `width` cells wide, with the host at index
    * `selected` showing all its ports.
    */
  def hostHeights(hosts: HostTable, width: Int, selected: Int = -1): Int => Int =
    val cols = columns(hosts, width)
    val above = if cols.stacked then 1 else 0
    i => hosts.at(i).fold(1)(h => above + hostPorts(h, cols, i == selected).size)

  /** The number of lines of the selected host's ports that can be scrolled out: those that don't fit the host list. */
  def maxPortScroll(s: NetState): Int =
    val list = listRect(s.area)
    val height = hostHeights(s.hosts, list.w, s.cursor.selected)(s.cursor.selected)
    (height - (list.h - 1).max(1)).max(0)

  /** `c` for a list of `n` items, item `i` `height(i)` lines tall, in a view of `view` lines: the selection is clamped
    * to the list, and the view (`offset`, the first item shown) scrolls as little as possible to show all of the
    * selected item (its top, if it is taller than the view). The view also never leaves lines empty at the bottom while
    * items are scrolled out at the top. Only the heights of the items about a view above the selection and the end are
    * asked for.
    */
  def fitTall(c: ListCursor, n: Int, height: Int => Int, view: Int): ListCursor =
    if n == 0 then ListCursor()
    else
      val h = view.max(1)
      // the first item from which the items up to `last` fit into the view; `last` if it alone does not fit
      def firstFitting(last: Int): Int =
        var first = last
        var lines = height(last)
        var fits = true
        while fits && first > 0 do
          val above = height(first - 1)
          fits = lines + above <= h
          if fits then
            first -= 1
            lines += above
        first
      val sel = c.selected.min(n - 1).max(0)
      val off = c.offset.min(sel).max(0).max(firstFitting(sel))
      ListCursor(sel, off.min(firstFitting(n - 1)))

  /** The number of hosts fully shown in the host list of `s` from the cursor's offset, at least 1: the page that PgUp
    * and PgDn move the selection by.
    */
  def pageHosts(s: NetState): Int =
    val list = listRect(s.area)
    val height = hostHeights(s.hosts, list.w, s.cursor.selected)
    var i = s.cursor.offset
    var lines = height(i)
    while i < s.hosts.size && lines <= list.h - 1 do
      i += 1
      lines += height(i)
    (i - s.cursor.offset).max(1)

  /** [[fitTall]] for items `heights` lines tall. */
  def fitTall(c: ListCursor, heights: IndexedSeq[Int], view: Int): ListCursor = fitTall(c, heights.size, heights, view)

  /** `common ports`, `all ports`, `port 22` or `ports 22,80,8000-8100`. */
  def portsHint(ports: PortSpec): String = ports match
    case PortSpec.Common                        => "common ports"
    case PortSpec.All                           => "all ports"
    case p @ PortSpec.Custom(_) if p.count == 1 => s"port ${p.text}"
    case p                                      => s"ports ${p.text}"

  /** What the empty host list says, e.g. `Press [S] to scan 192.168.1.0/24 or [s] for this host (common ports)`. */
  def hint(s: NetState): String =
    val target = s.subnet.cidr.fold("")(_.toString)
    val thisHost = s.mode.contains(ScanMode.ThisHost)
    s.phase match
      case ScanPhase.Running if thisHost => s"${Spinner.frame(s.tick)} Scanning this host"
      case ScanPhase.Running             => s"${Spinner.frame(s.tick)} Scanning $target, no hosts found yet"
      case ScanPhase.Done if thisHost    => "Nothing found on this host. Press [r] to scan again"
      case ScanPhase.Done                => s"No hosts found in $target. Press [r] to scan again"
      case _                             =>
        s.subnet match
          case SubnetSetting.Detecting => "Detecting the subnet…"
          case SubnetSetting.Failed(_) => "No subnet to scan: press [p] to set one, or [s] to scan this host"
          case _                       => s"Press [S] to scan $target or [s] for this host (${portsHint(s.ports)})"

  /** Draws the host list into `rect`: the header, then the hosts from the cursor's offset, each with its ports wrapped
    * in the Ports column or stacked under it, and the selected host highlighted on all its lines and showing all its
    * ports from line `s.portScroll`. While such lines are scrolled out, `▲` and `▼` in the right column say so. Without
    * hosts, [[hint]] is shown in the middle.
    */
  def drawHosts(buf: ScreenBuffer, rect: Rect, s: NetState): Unit =
    if !rect.isEmpty then
      buf.fill(rect, Theme(Role.Normal))
      val cols = columns(s.hosts, rect.w)
      val widths = Vector(cols.ip, cols.name, cols.mac, cols.ports)
      val columnXs = widths.scanLeft(rect.x)((x, w) => x + w + 1)
      val xs = if cols.stacked then columnXs.updated(3, rect.x + PortsIndent) else columnXs
      def row(y: Int, texts: Seq[String], role: Role): Unit =
        for (text, i) <- texts.zipWithIndex if widths(i) > 0 do
          buf.put(xs(i), y, Text.fit(Text.sanitize(text), widths(i).min(rect.right - xs(i))), Theme(role))
      row(rect.y, Vector("IP", "Hostname", "MAC", if cols.stacked then "" else "Ports"), Role.Heading)
      val body = Rect(rect.x, rect.y + 1, rect.w, rect.h - 1)
      if s.hosts.isEmpty then drawHint(buf, body, hint(s))
      else
        val hosts = s.hosts.from(s.cursor.offset)
        var y = body.y
        var i = s.cursor.offset
        while y < body.bottom && hosts.hasNext do
          val host = hosts.next()
          val selected = i == s.cursor.selected
          val role = if selected then Role.Selection else Role.Normal
          val ports = hostPorts(host, cols, selected).drop(if selected then s.portScroll else 0)
          val lines = if cols.stacked then "" +: ports else ports
          for (line, j) <- lines.take(body.bottom - y).zipWithIndex do
            buf.fill(Rect(rect.x, y + j, rect.w, 1), Theme(role))
            val first = j == 0
            def cell(text: => String) = if first then text else ""
            row(
              y + j,
              Vector(cell(host.ip.format), cell(host.hostname.getOrElse("")), cell(host.mac.getOrElse("")), line),
              role
            )
          if selected && s.portScroll > 0 then buf.put(rect.right - 1, y + lines.size - ports.size, "▲", Theme(role))
          if selected && lines.size > body.bottom - y then buf.put(rect.right - 1, body.bottom - 1, "▼", Theme(role))
          y += lines.size
          i += 1

  private def drawHint(buf: ScreenBuffer, body: Rect, text: String): Unit =
    if !body.isEmpty then
      val lines = Text.wrap(text, body.w).take(body.h)
      val top = body.y + (body.h - lines.size) / 2
      for (line, i) <- lines.zipWithIndex do
        buf.put(body.x + (body.w - Text.width(line)) / 2, top + i, line, Theme(Role.Normal))

  /** The lines of the traffic panel, `width` cells wide: per interface its name and totals, then its RX and TX rates
    * with a sparkline of the last minute; then the connections per protocol, `TCP (12)` and per connection one line, or
    * up to three where it doesn't fit the width (see [[connLineCount]]).
    */
  def trafficLines(s: NetState, width: Int): Vector[Vector[Span]] =
    trafficSlice(s, width, 0, trafficLineCount(s, width))

  /** The number of [[trafficLines]], counted without formatting an interface or a connection. */
  def trafficLineCount(s: NetState, width: Int): Int =
    headLineCount(s) + s.connGroups.map((_, conns) => conns.iterator.map(connLineCount(_, width)).sum + 1).sum

  /** The [[trafficLines]] `from` until `until`; only the interfaces and connections among them are formatted. */
  private def trafficSlice(s: NetState, width: Int, from: Int, until: Int): Vector[Vector[Span]] =
    val out = Vector.newBuilder[Vector[Span]]
    out ++= headLines(s, width, from, until)
    var line = headLineCount(s)
    for (proto, conns) <- s.connGroups if line < until do
      if line >= from then out += Vector(Span(s"${proto.label} (${Units.grouped(conns.size.toLong)})", Role.Heading))
      line += 1
      val it = conns.iterator
      while line < until && it.hasNext do
        val c = it.next()
        val n = connLineCount(c, width)
        if line + n > from then
          for text <- connLines(c, n).slice(from - line, until - line) do out += Vector(Span(text))
        line += n
    out.result()

  /** The number of [[headLines]]: the error, then `Reading the traffic counters…` or 3 per interface, the blank line
    * and `No connections`.
    */
  private def headLineCount(s: NetState): Int =
    s.trafficError.size + (
      if s.traffic.sampledAt.isEmpty then (if s.trafficError.isEmpty then 1 else 0)
      else 3 * s.traffic.ifaces.size + 1 + (if s.connGroups.isEmpty then 1 else 0)
    )

  /** The traffic panel's lines before the connection groups, `from` until `until`: the error, the interfaces, and `No
    * connections`. Only the lines among them are formatted.
    */
  private def headLines(s: NetState, width: Int, from: Int, until: Int): Vector[Vector[Span]] =
    val out = Vector.newBuilder[Vector[Span]]
    var line = 0
    def add(spans: => Vector[Span]): Unit =
      if line >= from && line < until then out += spans
      line += 1
    for e <- s.trafficError do add(Vector(Span(s"✗ $e", Role.StatusError)))
    if s.traffic.sampledAt.isEmpty then
      if s.trafficError.isEmpty then add(Vector(Span("Reading the traffic counters…")))
    else
      for i <- s.traffic.ifaces if line < until do
        add(Vector(Span(i.name, Role.Heading), Span(s"  RX ${Units.bytes(i.rxBytes)} · TX ${Units.bytes(i.txBytes)}")))
        add(rateLine("RX", i.rxRate, i.rxHistory, width))
        add(rateLine("TX", i.txRate, i.txHistory, width))
      add(Vector.empty)
      if s.connGroups.isEmpty then add(Vector(Span("No connections")))
    out.result()

  /** ` RX   12.3 KiB/s ▁▂▃▅▇`: the rate (`-` before the second sample) and the sparkline of the last minute of
    * `history` in the rest of the `width`, merged to fit when it is narrower than a cell per second.
    */
  private def rateLine(label: String, rate: Option[Double], history: Vector[Double], width: Int): Vector[Span] =
    val text = s" $label " + Text.padLeft(rate.fold("-")(Units.rate), RateWidth) + " "
    val cells = (width - Text.width(text)).min(TrafficModel.HistorySize)
    val spark = Sparkline.render(history, cells, TrafficModel.HistorySize)
    Vector(Span(text), Span(spark, Role.MeterLow))

  /** `local → remote STATE service`, e.g. `10.0.0.5:51234 → 140.82.112.4:443 ESTABLISHED https`. */
  def connText(c: Conn): String = s"${c.local} → ${c.remote} " + stateText(c)

  /** `STATE service`, e.g. `ESTABLISHED https`, or just the state for an unknown service. */
  private def stateText(c: Conn): String = c.state + c.service.fold("")(" " + _)

  /** The lines of `c` in a panel `width` cells wide: 1 if its [[connText]] fits, 2 if `local → remote` fits on the
    * first and the state and service go to the second, else 3 with the remote address on a line of its own.
    */
  private def connLineCount(c: Conn, width: Int): Int =
    val pair = 1 + addrWidth(c.local) + 3 + addrWidth(c.remote)
    if pair + 1 + c.state.length + c.service.fold(0)(_.length + 1) <= width then 1
    else if pair <= width then 2
    else 3

  /** The width of `a.format` without formatting it. */
  private def addrWidth(a: SockAddr): Int =
    a.ip.length + (if a.isV6 then 2 else 0) + 1 + (if a.port == 0 then 1 else a.port.toString.length)

  /** The `n` lines of `c` (see [[connLineCount]]), the second and third indented under the first. */
  private def connLines(c: Conn, n: Int): Vector[String] = n match
    case 1 => Vector(" " + connText(c))
    case 2 => Vector(s" ${c.local} → ${c.remote}", "   " + stateText(c))
    case _ => Vector(s" ${c.local}", s"   → ${c.remote}", "   " + stateText(c))

  /** The first line of the traffic panel that can be shown in `rect`: 0 unless the lines overflow it. */
  def maxTrafficScroll(s: NetState, rect: Rect): Int = (trafficLineCount(s, rect.w) - rect.h).max(0)

  /** Draws the traffic panel into `rect` from line `s.trafficScroll` (clamped), lines cut with `…` to the width. While
    * lines are scrolled out, `▲` and `▼` in the right column say so.
    */
  def drawTraffic(buf: ScreenBuffer, rect: Rect, s: NetState): Unit =
    if !rect.isEmpty then
      buf.fill(rect, Theme(Role.Normal))
      val max = maxTrafficScroll(s, rect)
      val offset = s.trafficScroll.max(0).min(max)
      for (line, i) <- trafficSlice(s, rect.w, offset, offset + rect.h).zipWithIndex do
        Span.draw(buf, rect.x, rect.y + i, Span.fit(line.map(sp => sp.copy(text = Text.sanitize(sp.text))), rect.w))
      if offset > 0 then buf.put(rect.right - 1, rect.y, "▲", Theme(Role.Heading))
      if offset < max then buf.put(rect.right - 1, rect.bottom - 1, "▼", Theme(Role.Heading))
