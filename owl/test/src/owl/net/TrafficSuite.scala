// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import scala.util.Random

import owl.sys.{Conn, IfCounters, ProcNet, Proto, SockAddr}
import owl.testkit.{FakeTrafficSource, Fixtures, SyncJobs}
import owl.testkit.TempDirs.withTempDir

class TrafficSuite extends munit.FunSuite:
  private def eth0(rx: Long, tx: Long) = IfCounters("eth0", rx, tx)

  /** The model after sampling each of `samples` (counters at a time) in order, starting empty. */
  private def run(samples: (Vector[IfCounters], Long)*): TrafficModel =
    samples.foldLeft(TrafficModel.empty)((m, s) => TrafficModel.sample(m, s._1, s._2))

  private def only(m: TrafficModel): IfTraffic =
    assertEquals(m.ifaces.size, 1)
    m.ifaces.head

  test("the first sample has the totals but no rates yet"):
    val m = run((Vector(eth0(1000, 500), IfCounters("lo", 7, 7)), 10000L))
    assertEquals(m.sampledAt, Some(10000L))
    assertEquals(m.ifaces, Vector(IfTraffic("eth0", 1000, 500), IfTraffic("lo", 7, 7)))
    assertEquals(m.iface("eth0").flatMap(_.rxRate), None)

  test("the rates are the deltas per second between two samples"):
    val m = run(
      (Vector(eth0(1000, 0), IfCounters("lo", 7, 7)), 10000L),
      (Vector(eth0(3500, 250), IfCounters("lo", 7, 7)), 12500L)
    )
    assertEquals(
      m.iface("eth0"),
      Some(IfTraffic("eth0", 3500, 250, Some(1000.0), Some(100.0), Vector(1000.0), Vector(100.0)))
    )
    assertEquals(m.iface("lo").map(i => (i.rxRate, i.txRate)), Some((Some(0.0), Some(0.0))))
    assertEquals(m.sampledAt, Some(12500L))

  test("the histories keep the last 60 rates, oldest first"):
    // rx grows by 100 * k bytes in second k, so the rate of second k is 100 * k
    val samples = (0 to 75).map(k => (Vector(eth0(50L * k * (k + 1), 0)), 1000L * k))
    val i = only(run(samples*))
    assertEquals(i.rxHistory.size, TrafficModel.HistorySize)
    assertEquals(i.rxHistory, (16 to 75).map(k => 100.0 * k).toVector)
    assertEquals(i.txHistory, Vector.fill(60)(0.0))
    assertEquals(i.rxRate, Some(7500.0))

  test("a counter that went down was reset, so its whole value is new"):
    val i = only(run((Vector(eth0(10000, 9000)), 0L), (Vector(eth0(400, 9500)), 1000L)))
    assertEquals((i.rxRate, i.txRate), (Some(400.0), Some(500.0)))
    assertEquals((i.rxBytes, i.txBytes), (400L, 9500L))

  test("a new interface starts without rates; a vanished one is dropped"):
    val m = run(
      (Vector(eth0(0, 0), IfCounters("wg0", 5, 5)), 0L),
      (Vector(IfCounters("tun0", 100, 100), eth0(2000, 1000)), 1000L)
    )
    assertEquals(m.ifaces.map(_.name), Vector("tun0", "eth0"))
    assertEquals(m.iface("tun0"), Some(IfTraffic("tun0", 100, 100)))
    assertEquals(m.iface("eth0").flatMap(_.rxRate), Some(2000.0))

  test("a sample not later than the last one only updates the counters"):
    val before = run((Vector(eth0(0, 0)), 0L), (Vector(eth0(1000, 0)), 1000L))
    val same = TrafficModel.sample(before, Vector(eth0(1500, 0)), 1000L)
    assertEquals(only(same), only(before).copy(rxBytes = 1500))
    val next = only(TrafficModel.sample(same, Vector(eth0(2500, 0)), 2000L))
    assertEquals(next.rxRate, Some(1000.0))
    assertEquals(next.rxHistory, Vector(1000.0, 1000.0))

  test("connections group by protocol in a fixed order, with their counts"):
    val conns = FakeTrafficSource.fixtureTables.toVector.flatMap((p, t) => ProcNet.parseSockets(t.toOption.get, p))
    val groups = ConnGroups.group(conns)
    assertEquals(
      groups.map((p, cs) => (p, cs.size)),
      Vector(Proto.Tcp -> 9, Proto.Tcp6 -> 6, Proto.Udp -> 5, Proto.Udp6 -> 2)
    )
    assert(groups.forall((p, cs) => cs.forall(_.proto == p)))
    assertEquals(ConnGroups.group(conns.filter(_.proto.isUdp)).map(_._1), Vector(Proto.Udp, Proto.Udp6))
    assertEquals(ConnGroups.group(Vector.empty), Vector.empty)

  test("inside a group listening sockets come first, then by local port, whatever the table order"):
    val tcp = ProcNet.parseSockets(Fixtures.read("proc/net_tcp"), Proto.Tcp)
    val rows = ConnGroups.group(tcp).head._2
    assertEquals(
      rows.map(c => (c.local.port, c.state)).take(4),
      Vector(22 -> "LISTEN", 53 -> "LISTEN", 3306 -> "LISTEN", 8080 -> "LISTEN")
    )
    assertEquals(rows.drop(4).map(_.local.port), Vector(22, 8080, 41422, 47228, 53778))
    for seed <- 1 to 5 do assertEquals(ConnGroups.group(Random(seed).shuffle(tcp)).head._2, rows)
    val a = Conn(Proto.Udp, SockAddr("10.0.0.2", 53), SockAddr("10.0.0.9", 0), "UNCONN")
    val b = a.copy(local = SockAddr("10.0.0.1", 53))
    assertEquals(ConnGroups.group(Vector(a, b)), Vector(Proto.Udp -> Vector(b, a)))

  test("trafficJob emits the counters, every socket grouped and sorted, and the time of the counters"):
    val msgs = SyncJobs.run(Traffic.JobKey, Traffic.trafficJob(FakeTrafficSource(), () => 42L))
    msgs match
      case List(TrafficMsg.TrafficSample(counters, groups, now)) =>
        assertEquals(counters, ProcNet.parseDev(Fixtures.read("proc/net_dev")))
        val conns = FakeTrafficSource.fixtureTables.toVector.flatMap((p, t) => ProcNet.parseSockets(t.toOption.get, p))
        assertEquals(groups, Some(ConnGroups.group(conns)))
        assertEquals(groups.map(_.map(_._2.size).sum), Some(22))
        assertEquals(now, 42L)
      case other => fail(s"unexpected messages $other")

  test("trafficJob leaves out unreadable socket tables and fails only without the counters"):
    val noV6 = FakeTrafficSource(tables = FakeTrafficSource.fixtureTables.filter((p, _) => !p.isV6))
    SyncJobs.run(Traffic.JobKey, Traffic.trafficJob(noV6, () => 1L)) match
      case List(TrafficMsg.TrafficSample(_, groups, _)) =>
        assertEquals(groups.map(_.map(_._1)), Some(Vector(Proto.Tcp, Proto.Udp)))
      case other => fail(s"unexpected messages $other")
    val broken = FakeTrafficSource(devText = Left("cannot read /proc/net/dev: Permission denied"))
    assertEquals(
      SyncJobs.run(Traffic.JobKey, Traffic.trafficJob(broken)),
      List(TrafficMsg.TrafficFailed("cannot read /proc/net/dev: Permission denied"))
    )

  test("trafficJob without sockets reads only the counters"):
    val src = new TrafficSource:
      def dev(): Either[String, String] = Right(Fixtures.read("proc/net_dev"))
      def sockets(p: Proto): Either[String, String] = fail(s"read ${p.table} without sockets")
    assertEquals(
      SyncJobs.run(Traffic.JobKey, Traffic.trafficJob(src, () => 7L, withSockets = false)),
      List(TrafficMsg.TrafficSample(ProcNet.parseDev(Fixtures.read("proc/net_dev")), None, 7L))
    )

  test("the samples of trafficJob feed the model"):
    var clock = 0L
    val job = Traffic.trafficJob(FakeTrafficSource(), () => clock)
    def counters = SyncJobs.run(Traffic.JobKey, job).collect { case TrafficMsg.TrafficSample(c, _, t) => (c, t) }.head
    val first = counters
    clock = 1000L
    val m = run(first, counters)
    assertEquals(m.ifaces.map(_.name), Vector("lo", "eth0", "wlan0", "docker0"))
    assert(m.ifaces.forall(i => i.rxRate.contains(0.0) && i.txHistory == Vector(0.0)), m)

  test("ProcTrafficSource reads dev and the socket tables from its directory"):
    withTempDir: dir =>
      os.write(dir / "dev", "Inter-|\n")
      os.write(dir / "tcp6", "  sl  local_address\n")
      val src = ProcTrafficSource(dir)
      assertEquals(src.dev(), Right("Inter-|\n"))
      assertEquals(src.sockets(Proto.Tcp6), Right("  sl  local_address\n"))
      assertEquals(src.sockets(Proto.Udp), Left(s"cannot read ${dir / "udp"}: No such file or directory"))

  test("the real /proc/net tables parse"):
    val real = os.root / "proc" / "net" / "dev"
    assume(os.exists(real), "no /proc/net/dev")
    val src = ProcTrafficSource()
    val text = src.dev().fold(fail(_), identity)
    assertEquals(ProcNet.parseDev(text).size, text.linesIterator.count(_.contains(':')))
    val tcp = src.sockets(Proto.Tcp).fold(fail(_), identity)
    assertEquals(ProcNet.parseSockets(tcp, Proto.Tcp).size, tcp.linesIterator.count(_.trim.nonEmpty) - 1)
