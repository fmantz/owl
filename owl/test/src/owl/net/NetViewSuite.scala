// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.ui.{Rect, ScreenBuffer}
import owl.ui.widgets.ListCursor

class NetViewSuite extends munit.FunSuite:
  private def ip(s: String): Ipv4 = Ipv4.parse(s).fold(fail(_), identity)
  private def cidr(s: String): Cidr = Cidr.parse(s).fold(fail(_), identity)

  test("the content area splits into a 3/5 host list, the separator and the traffic panel"):
    val (list, sep, panel) = NetView.split(Rect(1, 1, 98, 19))
    assertEquals((list, sep, panel), (Rect(1, 1, 57, 19), 59, Rect(61, 1, 38, 19)))
    val (narrow, sep80, panel80) = NetView.split(Rect(1, 1, 78, 13))
    assertEquals((narrow.w, sep80, panel80.w), (45, 47, 30))

  test("ports are listed with their service names and wrapped at the spaces"):
    assertEquals(NetView.portLines(Vector(22, 443), 40), Vector("22/ssh, 443/https"))
    assertEquals(NetView.portLines(Vector(22, 80, 443), 16), Vector("22/ssh, 80/http,", "443/https"))
    assertEquals(NetView.portLines(Vector(22, 12345), 40), Vector("22/ssh, 12345"), "no name for 12345")
    assertEquals(NetView.portLines(Vector.empty, 40), Vector("none"))
    assertEquals(NetView.portLines(Vector(15672), 8), Vector("15672/r…"), "a label wider than the column is cut")

  test("beyond the most lines, the last line says how many ports are left out"):
    val ports = Vector(21, 22, 25, 53, 80, 110, 143, 443)
    assertEquals(
      NetView.portLines(ports, 16, maxLines = 2),
      Vector("21/ftp, 22/ssh,", "25/smtp, +5 more")
    )
    assertEquals(NetView.portLines(ports, 7, maxLines = 1), Vector("+8 more"))
    assertEquals(NetView.portLines(ports, 4, maxLines = 1), Vector("+8 …"))

  test("the port lines of a host with all 65535 ports open take no longer than those of a few"):
    val all = (1 to 65535).toVector
    val start = System.nanoTime()
    for _ <- 1 to 2000 do assertEquals(NetView.portLines(all, 20).size, NetView.MaxPortLines)
    assert(System.nanoTime() - start < 10_000_000_000L, "every port is formatted")
    assertEquals(NetView.portLines(all, 20), Vector("1, 2, 3, 4, 5, 6,", "7/echo, 8,", "+65527 more"))

  test("the selected host's port lines stay those of all its ports as ports are added, inserted or removed"):
    val steps = Vector(
      (1 to 30).toVector -> 43,
      (1 to 31).toVector -> 43, // the last port gets a comma and may move to the next line
      ((1 to 31) ++ (100 to 140)).toVector -> 43,
      ((1 to 31) ++ (50 to 60) ++ (100 to 140)).toVector -> 43, // inserted before the tail
      ((1 to 5) ++ (7 to 31) ++ (50 to 60) ++ (100 to 140)).toVector -> 43, // removed near the start
      ((1 to 5) ++ (7 to 31) ++ (50 to 60) ++ (100 to 140)).toVector -> 20, // another width
      Vector(443, 8080) -> 20,
      Vector.empty[Int] -> 20,
      (8000 to 8100).toVector -> 20
    )
    for (ports, width) <- steps do
      assertEquals(NetView.allPortLines(ports, width), NetView.portLines(ports, width, Int.MaxValue), (ports, width))

  test("the port lines of a selected host whose 65535 ports come in 64 at a time are not rebuilt for every message"):
    val all = (1 to 65535).toVector
    // chunks of 8 ports, each pair of neighbouring chunks swapped, as concurrent probes report them, and 8 chunks to a
    // message, as the scan merges them
    val chunks = all.grouped(8).toVector.grouped(2).flatMap(_.reverse).toVector
    val host = ip("10.0.0.4")
    var t = HostTable.empty
    var nanos = 0L
    for (msg, i) <- chunks.grouped(8).zipWithIndex do
      t = msg.foldLeft(t)((t, c) => t.merge(HostInfo(host, None, None, c)))
      val ports = t.get(host).fold(Vector.empty)(_.openPorts)
      val start = System.nanoTime()
      val lines = NetView.allPortLines(ports, 43)
      nanos += System.nanoTime() - start
      if i % 512 == 0 then assertEquals(lines, NetView.portLines(ports, 43, Int.MaxValue))
    assert(nanos < 10_000_000_000L, "the lines of all known ports are packed again per message")
    assertEquals(NetView.allPortLines(t.get(host).get.openPorts, 43), NetView.portLines(all, 43, Int.MaxValue))

  test("columns fit the longest IP, MAC and hostname, and leave the rest to the ports"):
    val hosts = Vector(
      HostInfo(ip("10.0.0.1"), Some("gateway.example.org"), Some("aa:bb:cc:00:11:22"), Vector(80)),
      HostInfo(ip("10.0.0.20"), None, None, Vector.empty)
    )
    assertEquals(NetView.columns(HostTable.of(hosts), 57), HostColumns(9, 12, 17, 16), "the ports keep their minimum")
    assertEquals(NetView.columns(HostTable.of(hosts), 62), HostColumns(9, 16, 17, 17), "half the rest")
    val nas = hosts.take(1).map(_.copy(hostname = Some("nas")))
    assertEquals(NetView.columns(HostTable.of(nas), 57), HostColumns(8, 8, 17, 21))
    assertEquals(NetView.columns(HostTable.of(hosts).merge(nas.head), 57), HostColumns(9, 8, 17, 20), "name replaced")
    assertEquals(NetView.columns(HostTable.empty, 57), HostColumns(2, 8, 3, 41))

  private val lan = cidr("192.168.1.0/24")

  private def netState(hosts: HostInfo*): NetState =
    val results = ScanResults.Network(HostTable.of(hosts.toVector))
    NetState(SubnetSetting.Detected(lan, "eth0"), results = Some(results)).withCursor(ListCursor())

  /** The host list of `s` as drawn in an 80×24 terminal, without the spaces at the ends of its lines. */
  private def hostList(s: NetState): Vector[String] =
    val list = NetView.listRect(s.area)
    val buf = ScreenBuffer(80, 24)
    NetView.drawHosts(buf, list, s)
    buf.lines.slice(list.y, list.bottom).map(_.substring(list.x, list.right).replaceAll(" +$", ""))

  test("at 80 columns the hostname keeps its header's width and the ports their minimum, or the ports are stacked"):
    val noMac = HostInfo(ip("192.168.1.100"), Some("gateway.example.org"), None, Vector(80))
    assertEquals(NetView.columns(HostTable.of(Vector(noMac)), 45), HostColumns(13, 10, 3, 16))
    val widest = noMac.copy(ip = ip("192.168.100.100"))
    assertEquals(NetView.columns(HostTable.of(Vector(widest)), 45), HostColumns(15, 8, 3, 16))
    val mac = noMac.copy(mac = Some("aa:bb:cc:00:11:22"))
    assertEquals(NetView.columns(HostTable.of(Vector(mac)), 45), HostColumns(13, 13, 17, 43, stacked = true))
    assertEquals(NetView.columns(HostTable.of(Vector(mac)), 5), HostColumns(13, 0, 17, 3, stacked = true))
    assertEquals(NetView.columns(HostTable.of(Vector(mac)), 0), HostColumns(13, 0, 17, 1, stacked = true))

  test("at 80×24 a host with a MAC shows its open ports and service names uncut under its other columns"):
    val mac = Some("aa:bb:cc:00:11:22")
    val s = netState(
      HostInfo(ip("192.168.1.100"), Some("gateway"), mac, Vector(22, 80, 443, 8080)),
      HostInfo(ip("192.168.1.101"), Some("nas.example.org"), mac, Vector(22, 80, 443, 8080)),
      HostInfo(ip("192.168.1.102"), None, None, Vector.empty)
    )
    assertEquals(
      hostList(s).take(7),
      Vector(
        "IP            Hostname      MAC",
        "192.168.1.100 gateway       aa:bb:cc:00:11:22",
        "  22/ssh, 80/http, 443/https, 8080/http-alt",
        "192.168.1.101 nas.example.… aa:bb:cc:00:11:22",
        "  22/ssh, 80/http, 443/https, 8080/http-alt",
        "192.168.1.102",
        "  no open ports"
      )
    )
    assertEquals(NetView.hostHeights(s.hosts, 45, 0)(1), 2)

  test("only the selected host shows all its ports, others say how many are left out"):
    val ports = Vector(7, 9, 13, 20, 21, 22, 23, 25, 37, 43, 53, 80, 443, 3306, 5432, 6379, 8080, 8443, 9200, 27017)
    val mac = Some("aa:bb:cc:00:11:22")
    val hosts = Vector(HostInfo(ip("10.0.0.1"), None, mac, ports), HostInfo(ip("10.0.0.2"), None, mac, ports))
    val s = netState(hosts*)
    val lines = NetView.portLines(ports, 43, Int.MaxValue)
    assert(lines.size > NetView.MaxPortLines, lines.toString)
    assertEquals(NetView.allPortLines(ports, 43), lines)
    assertEquals(NetView.hostHeights(s.hosts, 45, 0)(0), lines.size + 1)
    assertEquals(NetView.hostHeights(s.hosts, 45, 0)(1), NetView.MaxPortLines + 1)
    val shown = hostList(s).map(_.trim)
    assertEquals(shown.slice(2, 2 + lines.size), lines)
    assert(shown(2 + lines.size + 1 + NetView.MaxPortLines - 1).endsWith(" more"), shown.toString)
    val second = hostList(s.withCursor(ListCursor(1, 0))).map(_.trim)
    assertEquals(second.slice(2, 2 + NetView.MaxPortLines - 1), lines.take(NetView.MaxPortLines - 1))
    assert(second(2 + NetView.MaxPortLines - 1).endsWith(" more"), second.toString)
    assert(second.containsSlice(lines), second.toString)

  test("the ports of a selected host too long for the list scroll under its other columns"):
    val ports = (1 to 400).toVector
    val mac = Some("aa:bb:cc:00:11:22")
    val s =
      netState(HostInfo(ip("10.0.0.1"), Some("big"), mac, ports), HostInfo(ip("10.0.0.2"), None, None, Vector(22)))
    val lines = NetView.allPortLines(ports, 43)
    val view = NetView.listRect(s.area).h - 1
    val max = lines.size + 1 - view
    assert(max > 0)
    assertEquals(NetView.maxPortScroll(s), max)
    def body(scroll: Int) = hostList(s.copy(portScroll = scroll)).drop(1)
    val top = "10.0.0.1 big                aa:bb:cc:00:11:22"
    assertEquals(body(0).head, top)
    assertEquals(body(0).tail.init.map(_.trim), lines.take(view - 2))
    assert(body(0).last.endsWith("▼"), body(0).last)
    val middle = body(3)
    assertEquals(middle.head, top)
    assert(middle(1).endsWith("▲"), middle(1))
    assertEquals(middle.drop(2).init.map(_.trim), lines.slice(4, 3 + view - 2))
    assert(middle.last.endsWith("▼"), middle.last)
    val end = body(max)
    assert(end(1).endsWith("▲"), end(1))
    assertEquals(end.last.trim, lines.last, "the last port is in reach")
    val resized = s.copy(portScroll = max).copy(area = NetState.DefaultArea.copy(h = NetState.DefaultArea.h + 2))
    assertEquals(resized.withCursor(resized.cursor).portScroll, max - 2, "a taller list clamps the scroll")

  test("the ports of a selected host scroll with its IP on their first line when they are a column"):
    val s = netState(
      HostInfo(ip("10.0.0.1"), None, None, (1 to 400).toVector),
      HostInfo(ip("10.0.0.2"), None, None, Vector())
    )
    val cols = NetView.columns(s.hosts, NetView.listRect(s.area).w)
    assert(!cols.stacked)
    val lines = NetView.allPortLines(s.hosts.at(0).get.openPorts, cols.ports)
    val body = hostList(s.copy(portScroll = 2)).drop(1)
    assert(body.head.startsWith("10.0.0.1 "), body.head)
    assert(body.head.contains(lines(2).take(cols.ports - 1)), body.head)
    assert(body.head.endsWith("▲"), body.head)
    assertEquals(body(1).trim, lines(3))

  test("drawing a selected host with all 65535 ports open takes no longer than one with a few"):
    val all = (1 to 65535).toVector
    val s = netState(HostInfo(ip("10.0.0.1"), None, Some("aa:bb:cc:00:11:22"), all))
    val rect = NetView.listRect(s.area)
    val buf = ScreenBuffer(80, 24)
    val lines = NetView.allPortLines(all, 43)
    assert(lines.last.contains("65535"), lines.last)
    val start = System.nanoTime()
    for _ <- 1 to 2000 do
      NetView.drawHosts(buf, rect, s)
      s.withCursor(s.cursor)
    assert(System.nanoTime() - start < 10_000_000_000L, "the port lines are built anew")

  test("the cursor scrolls just enough to show all lines of the selected host"):
    val heights = Vector(1, 3, 1, 2, 1)
    assertEquals(NetView.fitTall(ListCursor(1, 0), heights, 4), ListCursor(1, 0))
    assertEquals(NetView.fitTall(ListCursor(3, 0), heights, 4), ListCursor(3, 2), "items 2 and 3 take 3 lines")
    assertEquals(NetView.fitTall(ListCursor(1, 3), heights, 4), ListCursor(1, 1), "up to the selection")
    assertEquals(NetView.fitTall(ListCursor(4, 2), heights, 4), ListCursor(4, 2))
    assertEquals(NetView.fitTall(ListCursor(1, 0), heights, 2), ListCursor(1, 1), "taller than the view: its top")
    assertEquals(NetView.fitTall(ListCursor(4, 4), heights, 4), ListCursor(4, 2), "no empty lines at the bottom")
    assertEquals(NetView.fitTall(ListCursor(9, 0), heights, 20), ListCursor(4, 0), "clamped to the list")
    assertEquals(NetView.fitTall(ListCursor(3, 2), Vector.empty, 4), ListCursor())

  test("fitting the cursor asks only for the heights near the selection and the end, as a full pass would place it"):
    def reference(c: ListCursor, heights: Vector[Int], h: Int): ListCursor =
      val n = heights.size
      val prefix = heights.scanLeft(0)(_ + _)
      def lines(from: Int, to: Int) = prefix(to + 1) - prefix(from)
      val sel = c.selected.min(n - 1).max(0)
      var off = c.offset.min(sel).max(0)
      while off < sel && lines(off, sel) > h do off += 1
      while off > 0 && lines(off - 1, n - 1) <= h do off -= 1
      ListCursor(sel, off)
    val random = scala.util.Random(5)
    for _ <- 1 to 2000 do
      val heights = Vector.fill(1 + random.nextInt(12))(1 + random.nextInt(3))
      val c = ListCursor(random.nextInt(14), random.nextInt(14))
      val view = 1 + random.nextInt(8)
      assertEquals(NetView.fitTall(c, heights, view), reference(c, heights, view), s"$c $heights $view")
    var asked = 0
    val fitted = NetView.fitTall(ListCursor(50_000, 0), 100_000, _ => { asked += 1; 1 }, 10)
    assertEquals(fitted, ListCursor(50_000, 49_991))
    assert(asked <= 2 * 11, s"asked for $asked heights")

  test("the hint of the empty list says what to do"):
    val subnet = cidr("192.168.1.0/24")
    val idle = NetState(SubnetSetting.Detected(subnet, "eth0"))
    assertEquals(NetView.hint(idle), "Press [S] to scan 192.168.1.0/24 or [s] for this host (common ports)")
    assertEquals(
      NetView.hint(idle.copy(ports = PortSpec.All)),
      "Press [S] to scan 192.168.1.0/24 or [s] for this host (all ports)"
    )
    val custom = PortSpec.parse("22,80").fold(fail(_), identity)
    assertEquals(
      NetView.hint(idle.copy(ports = custom)),
      "Press [S] to scan 192.168.1.0/24 or [s] for this host (ports 22,80)"
    )
    assertEquals(NetView.portsHint(PortSpec.parse("22").fold(fail(_), identity)), "port 22")
    assertEquals(NetView.hint(NetState(SubnetSetting.Detecting)), "Detecting the subnet…")
    assertEquals(
      NetView.hint(NetState(SubnetSetting.Failed("no route"))),
      "No subnet to scan: press [p] to set one, or [s] to scan this host"
    )
    val network = idle.copy(results = Some(ScanResults.Network(HostTable.empty)))
    assertEquals(
      NetView.hint(network.copy(phase = ScanPhase.Running, tick = 1)),
      "/ Scanning 192.168.1.0/24, no hosts found yet"
    )
    assertEquals(
      NetView.hint(network.copy(phase = ScanPhase.Done)),
      "No hosts found in 192.168.1.0/24. Press [r] to scan again"
    )
    val thisHost = NetState(SubnetSetting.Failed("no route"), results = Some(ScanResults.ThisHost(HostScan())))
    assertEquals(NetView.hint(thisHost.copy(phase = ScanPhase.Running, tick = 1)), "/ Scanning this host")
    assertEquals(
      NetView.hint(thisHost.copy(phase = ScanPhase.Done)),
      "Nothing found on this host. Press [r] to scan again"
    )
    assertEquals(
      NetView.hint(thisHost.copy(phase = ScanPhase.Stopped)),
      "No subnet to scan: press [p] to set one, or [s] to scan this host"
    )

  test("the hint fits the host list at 80×24"):
    val list = NetView.listRect(NetState.DefaultArea)
    val idle = NetState(SubnetSetting.Detected(cidr("192.168.100.0/24"), "eth0"))
    val ports = PortSpec.parse("22,80,443,8000-8100").fold(fail(_), identity)
    val buf = ScreenBuffer(80, 24)
    NetView.drawHosts(buf, list, idle.copy(ports = ports))
    val shown = buf.lines.slice(list.y, list.bottom).map(_.substring(list.x, list.right).trim).filter(_.nonEmpty)
    assertEquals(
      shown,
      Vector(
        "IP Hostname MAC Ports",
        "Press [S] to scan 192.168.100.0/24 or [s] for",
        "this host (ports 22,80,443,8000-8100)"
      )
    )
