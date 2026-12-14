// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import scala.collection.mutable

import owl.app.{FeatureMsg, JobContext}
import owl.net.ProbeResult.{Open, Refused}
import owl.net.ScanMsg.*
import owl.sys.{ArpCache, ArpEntry}
import owl.testkit.{FakeNetSource, FakeProber, FakeResolver, SyncJobs}

class ScannerSuite extends munit.FunSuite:
  private def ip(s: String): Ipv4 = Ipv4.parse(s).fold(fail(_), identity)
  private def subnet(s: String): ScanTarget = ScanTarget.Subnet(Cidr.parse(s).fold(fail(_), identity))
  private def ports(s: String): PortSpec = PortSpec.parse(s).fold(fail(_), identity)

  /** A context that records the messages and the threads that emitted them; it reports cancelled once `cancelWhen`
    * holds.
    */
  private final class Recorder(cancelWhen: () => Boolean = () => false) extends JobContext:
    private val emitted = mutable.ArrayBuffer.empty[(FeatureMsg, Thread)]
    def emit(msg: FeatureMsg): Unit = synchronized(emitted += ((msg, Thread.currentThread())))
    def isCancelled: Boolean = cancelWhen()
    def msgs: Vector[FeatureMsg] = synchronized(emitted.map(_._1).toVector)
    def threads: Set[Thread] = synchronized(emitted.map(_._2).toSet)

  private def scan(
      cfg: ScanConfig,
      prober: PortProber,
      resolver: Resolver = FakeResolver(),
      arp: Vector[ArpEntry] = Vector.empty
  ): List[FeatureMsg] =
    SyncJobs.run("scan", ctx => Scanner.run(cfg, () => ArpCache(arp), prober, resolver, ctx))

  private def table(msgs: Seq[FeatureMsg]): HostTable = HostTable.of(msgs.collect { case HostFound(h) => h })

  test("open ports are found, listed ascending and reverse-resolved"):
    val nas = ip("10.0.0.2")
    val prober = FakeProber(Map((nas, 8080) -> Open, (nas, 22) -> Open, (nas, 443) -> Open, (nas, 80) -> Refused))
    val resolver = FakeResolver(Map(nas -> "nas.lan"))
    val msgs = scan(ScanConfig(subnet("10.0.0.0/29"), ports("22,80,443,8080")), prober, resolver)
    val complete = HostInfo(nas, Some("nas.lan"), None, Vector(22, 443, 8080))
    assertEquals(table(msgs).rows, Vector(complete))
    assertEquals(msgs.collect { case HostFound(h) => h }.last, complete)
    assertEquals(resolver.lookups, Vector(nas))

  test("the sweep stops at the first answer, and no port is probed twice"):
    val alive = ip("10.0.0.1")
    val prober = FakeProber(Map((alive, 443) -> Refused))
    scan(ScanConfig(subnet("10.0.0.0/30"), ports("22,80,443,8080")), prober)
    val probes = prober.probes
    assertEquals(probes.distinct.size, probes.size)
    assertEquals(probes.filter(_._1 == ip("10.0.0.2")).map(_._2).sorted, Scanner.SweepPorts.sorted)
    // 80 timed out and 443 refused in the sweep, so the port scan only needs 22 and 8080
    assertEquals(probes.filter(_._1 == alive).map(_._2), Vector(80, 443, 22, 8080))

  test("a host that only refuses is listed as alive without ports; silent addresses are not listed"):
    val quiet = ip("10.0.0.5")
    val prober = FakeProber(Map((quiet, 80) -> Refused, (quiet, 22) -> Refused))
    val msgs = scan(ScanConfig(subnet("10.0.0.0/29"), PortSpec.Common), prober)
    assertEquals(table(msgs).rows, Vector(HostInfo(quiet, None, None, Vector.empty)))

  test("a live host whose ports were all tried in the sweep is finished without another probe"):
    val web = ip("10.0.0.2")
    val prober = FakeProber(Map((web, 80) -> Open, (web, 443) -> Refused, (web, 22) -> Open))
    val msgs = scan(ScanConfig(subnet("10.0.0.0/30"), ports("80")), prober)
    assertEquals(table(msgs).rows, Vector(HostInfo(web, None, None, Vector(80))))
    assertEquals(prober.probes.filter(_._1 == web).map(_._2), Vector(80))

  test("an open sweep port outside the port list proves the host alive but is not listed"):
    val rdp = ip("10.0.0.3")
    val prober = FakeProber(Map((rdp, 3389) -> Open, (rdp, 8080) -> Open))
    val msgs = scan(ScanConfig(subnet("10.0.0.0/29"), ports("8000-8100")), prober)
    assertEquals(table(msgs).rows, Vector(HostInfo(rdp, None, None, Vector(8080))))

  test("ARP neighbours inside the subnet are live from the start, need no sweep and carry their MAC"):
    val printer = ip("10.0.0.4")
    val arp = Vector(
      ArpEntry(printer, "aa:bb:cc:00:11:22", "eth0"),
      ArpEntry(ip("192.168.9.9"), "de:ad:be:ef:00:01", "eth0")
    )
    val prober = FakeProber(Map((printer, 9100) -> Open))
    val msgs = scan(ScanConfig(subnet("10.0.0.0/29"), ports("80,9100")), prober, arp = arp)
    assertEquals(
      msgs.take(2),
      List(ScanStarted(6), HostFound(HostInfo(printer, None, Some("aa:bb:cc:00:11:22"), Vector.empty)))
    )
    assertEquals(table(msgs).rows, Vector(HostInfo(printer, None, Some("aa:bb:cc:00:11:22"), Vector(9100))))
    assertEquals(prober.probes.filter(_._1 == printer).map(_._2).sorted, Vector(80, 9100))

  test("every live host, ARP neighbour or swept, ends up with exactly its open ports, also over several chunks"):
    val list = ports("21,22,25,80,443,3306,5432,8080,8443,9100,10000")
    assert(list.count > Scanner.ChunkSize)
    def h(last: Int) = ip(s"10.0.0.$last")
    val arp = Vector(
      ArpEntry(h(2), "aa:bb:cc:00:00:02", "eth0"),
      ArpEntry(h(5), "aa:bb:cc:00:00:05", "eth0"),
      ArpEntry(h(9), "aa:bb:cc:00:00:09", "eth0")
    )
    val open = Map(
      h(2) -> Vector(22, 8443, 9100), // ARP: a sweep port in the list, never swept
      h(5) -> Vector(3306), // ARP: only a port outside the sweep
      h(9) -> Vector.empty, // ARP: nothing open
      h(3) -> Vector(25, 80, 10000), // swept: the first sweep port answers
      h(7) -> Vector(21, 443), // swept: a later sweep port answers
      h(11) -> Vector(5432, 8080), // swept: alive by 3389, which is not in the list
      h(12) -> Vector(10000), // swept: alive by a refused 22
      h(13) -> Vector(21, 22, 25, 80, 443, 3306, 5432, 8080, 8443, 9100, 10000) // swept: every port
    )
    val results: Map[(Ipv4, Int), ProbeResult] =
      open.toSeq.flatMap((ip, ps) => ps.map(p => (ip, p) -> Open)).toMap ++
        Map((h(11), 3389) -> Open, (h(12), 22) -> Refused)
    val prober = FakeProber(results, delayMs = 1)
    val msgs = scan(ScanConfig(subnet("10.0.0.0/28"), list, concurrency = 6), prober, arp = arp)
    val macs = arp.map(e => e.ip -> e.mac).toMap
    val expected = open.toVector.sortBy(_._1).map((ip, ps) => HostInfo(ip, None, macs.get(ip), ps))
    assertEquals(table(msgs).rows, expected)
    // each host's last message is complete, so no later one takes ports away
    val last = msgs.collect { case HostFound(h) => h.ip -> h.openPorts }.toMap
    assertEquals(last, open)
    // every live host is probed on every port of the list, in the sweep or after it
    for ip <- open.keys do
      val probed = prober.probes.filter(_._1 == ip).map(_._2).toSet
      assert(list.ports.forall(probed), s"${ip.format}: ${list.ports.filterNot(probed)} not probed")

  test("the ARP cache is read again in the sweep: a firewalled neighbour is alive, and swept hosts get their MAC"):
    val firewalled = ip("10.0.0.2")
    val web = ip("10.0.0.3")
    val prober = FakeProber(Map((firewalled, 8080) -> Open, (web, 80) -> Open))
    // the cache is empty before the scan; the sweep's connects make the kernel resolve both neighbours
    val reads = java.util.concurrent.atomic.AtomicInteger(0)
    val later = Vector(ArpEntry(firewalled, "aa:bb:cc:00:00:02", "eth0"), ArpEntry(web, "aa:bb:cc:00:00:03", "eth0"))
    val arp = () => ArpCache(if reads.getAndIncrement() == 0 then Vector.empty else later)
    val msgs = SyncJobs.run(
      "scan",
      ctx => Scanner.run(ScanConfig(subnet("10.0.0.0/29"), ports("80,8080")), arp, prober, FakeResolver(), ctx)
    )
    assertEquals(
      table(msgs).rows,
      Vector(
        HostInfo(firewalled, None, Some("aa:bb:cc:00:00:02"), Vector(8080)),
        HostInfo(web, None, Some("aa:bb:cc:00:00:03"), Vector(80))
      )
    )
    // the read after its first sweep probe timed out finds the neighbour, so the other sweep ports are skipped
    assertEquals(prober.probes.filter(_._1 == firewalled).map(_._2), Vector(80, 8080))

  test("an address the ARP cache leaves unresolved after the first sweep probe is dead without the other sweep ports"):
    def h(last: Int) = ip(s"10.0.0.$last")
    val firewalled = h(3)
    val routed = h(6) // not on the link: the cache never knows it
    val reads = java.util.concurrent.atomic.AtomicInteger(0)
    val later = ArpCache(Vector(ArpEntry(firewalled, "aa:bb:cc:00:00:03", "eth0")), Set(h(1), h(2), h(4), h(5)))
    val arp = () => if reads.getAndIncrement() == 0 then ArpCache(Vector.empty) else later
    val prober = FakeProber(Map.empty)
    val cfg = ScanConfig(subnet("10.0.0.0/29"), ports("22"), concurrency = 2)
    val msgs = SyncJobs.run("scan", ctx => Scanner.run(cfg, arp, prober, FakeResolver(), ctx))
    assertEquals(table(msgs).rows, Vector(HostInfo(firewalled, None, Some("aa:bb:cc:00:00:03"), Vector.empty)))
    assertEquals(msgs.takeRight(2), List(ScanProgress(6, 6), ScanFinished(stopped = false)))
    val probed = prober.probes.groupMap(_._1)(_._2)
    for dead <- Vector(h(1), h(2), h(4), h(5)) do assertEquals(probed(dead), Vector(80), dead.format)
    assertEquals(probed(firewalled), Vector(80, 22))
    assertEquals(probed(routed), Scanner.SweepPorts)

  test("the workers share ARP reads instead of reading the cache for every silent address"):
    val reads = java.util.concurrent.atomic.AtomicInteger(0)
    val neighbour = ip("10.0.0.200")
    val arp = () =>
      val n = reads.incrementAndGet()
      // a read of the cache takes a while, as one of /proc/net/arp does
      if n > 1 then Thread.sleep(2)
      ArpCache(if n == 1 then Vector.empty else Vector(ArpEntry(neighbour, "aa:bb:cc:00:00:c8", "eth0")))
    // a read another worker began after an address's probe was sent serves that address: with many workers sweeping
    // at once, most silent addresses find one
    val prober = FakeProber(Map.empty, delayMs = 4)
    val cfg = ScanConfig(subnet("10.0.0.0/24"), ports("22"), concurrency = 32)
    val msgs = SyncJobs.run("scan", ctx => Scanner.run(cfg, arp, prober, FakeResolver(), ctx))
    assertEquals(table(msgs).rows, Vector(HostInfo(neighbour, None, Some("aa:bb:cc:00:00:c8"), Vector.empty)))
    assertEquals(msgs.takeRight(2), List(ScanProgress(254, 254), ScanFinished(stopped = false)))
    assert(reads.get < 254 / 2, s"${reads.get} ARP reads for 254 addresses")

  test("Scanner.job seeds the hosts from the NetSource's ARP table, and scans without one"):
    val cfg = ScanConfig(subnet("192.168.1.0/24"), ports("22"))
    val msgs = SyncJobs.run("scan", Scanner.job(cfg, FakeNetSource(), FakeProber(Map.empty), FakeResolver()))
    assertEquals(
      table(msgs).rows.map(h => (h.ip.format, h.mac)),
      Vector(
        ("192.168.1.1", Some("50:e6:36:28:49:a0")),
        ("192.168.1.23", Some("d0:cd:bf:24:92:2b")),
        ("192.168.1.200", Some("90:1b:0e:de:49:7f"))
      )
    )
    val without = FakeNetSource(arp = Left("cannot read /proc/net/arp"))
    val bare = SyncJobs.run("scan", Scanner.job(cfg, without, FakeProber(Map.empty), FakeResolver()))
    assert(table(bare).isEmpty)
    assertEquals(bare.last, ScanFinished(stopped = false))

  test("progress counts the scanned addresses up to the subnet size, and ScanFinished comes last"):
    val prober = FakeProber(Map((ip("10.0.0.3"), 22) -> Open, (ip("10.0.0.9"), 80) -> Refused), delayMs = 1)
    val msgs = scan(ScanConfig(subnet("10.0.0.0/28"), ports("22,80"), concurrency = 4), prober)
    assertEquals(msgs.head, ScanStarted(14))
    val progress = msgs.collect { case ScanProgress(done, total) => (done, total) }
    assert(progress.forall(_._2 == 14L), progress)
    assertEquals(progress.map(_._1), progress.map(_._1).sorted)
    assertEquals(msgs.takeRight(2), List(ScanProgress(14, 14), ScanFinished(stopped = false)))
    assertEquals(table(msgs).rows.map(_.ip.format), Vector("10.0.0.3", "10.0.0.9"))

  test("at most `concurrency` probes are in flight, and all messages come from the job's thread"):
    val prober = FakeProber(Map((ip("10.0.0.7"), 22) -> Open), delayMs = 2)
    val rec = Recorder()
    val cfg = ScanConfig(subnet("10.0.0.0/26"), ports("22,80,443"), concurrency = 5)
    Scanner.run(cfg, () => ArpCache(Vector.empty), prober, FakeResolver(), rec)
    assert(prober.maxInFlight <= 5, s"${prober.maxInFlight} probes in flight")
    assert(prober.maxInFlight >= 2, s"only ${prober.maxInFlight} probe in flight: no parallelism")
    assertEquals(rec.threads, Set(Thread.currentThread()))
    assertEquals(rec.msgs.last, ScanFinished(stopped = false))

  test("cancelling stops the scan early, shuts the pool down and ends with ScanFinished(stopped = true)"):
    val prober = FakeProber(Map.empty, delayMs = 2)
    val rec = Recorder(() => prober.started >= 20)
    val cfg = ScanConfig(subnet("10.0.0.0/24"), PortSpec.Common, concurrency = 4)
    Scanner.run(cfg, () => ArpCache(Vector.empty), prober, FakeResolver(), rec)
    // each worker may have begun one probe after the cancel
    assert(prober.started <= 20 + 4, s"${prober.started} probes")
    val msgs = rec.msgs
    assertEquals(msgs.last, ScanFinished(stopped = true))
    assert(!msgs.contains(ScanProgress(254, 254)), msgs)
    val after = prober.started
    Thread.sleep(50)
    assertEquals(prober.started, after)

  test("cancelling during a reverse lookup that hangs ends the scan at once and drops the lookup"):
    val entered = java.util.concurrent.CountDownLatch(1)
    val release = java.util.concurrent.CountDownLatch(1)
    val resolver = new Resolver:
      def reverse(ip: Ipv4): Option[String] =
        entered.countDown()
        release.await(10, java.util.concurrent.TimeUnit.SECONDS)
        Some("late.lan")
    val rec = Recorder(() => entered.getCount == 0)
    // a worker blocked in the lookup would hold the shutdown for `timeoutMs + 1000`
    val cfg = ScanConfig(ScanTarget.Hosts(Vector(Ipv4.Loopback)), ports("22"), timeoutMs = 5000)
    val start = System.nanoTime()
    try Scanner.run(cfg, () => ArpCache(Vector.empty), FakeProber(Map.empty, default = Open), resolver, rec)
    finally release.countDown()
    val millis = (System.nanoTime() - start) / 1000000L
    assert(millis < 2000, s"the scan took $millis ms to stop")
    val msgs = rec.msgs
    assertEquals(msgs.last, ScanFinished(stopped = true))
    assert(!msgs.exists { case HostFound(h) => h.hostname.isDefined; case _ => false }, msgs)

  test("a slow reverse lookup does not hold up the sweep, and the scan waits for it"):
    val first = ip("10.0.0.1")
    val last = ip("10.0.0.6")
    val swept = java.util.concurrent.CountDownLatch(1)
    val inner = FakeProber(Map((first, 80) -> Refused, (first, 22) -> Open))
    val prober = new PortProber:
      def probe(ip: Ipv4, port: Int, timeoutMs: Int): ProbeResult =
        if ip == last then swept.countDown()
        inner.probe(ip, port, timeoutMs)
    // the lookup ends only once the sweep has reached the last address, which a worker waiting for it never would
    val resolver = new Resolver:
      def reverse(ip: Ipv4): Option[String] =
        Option.when(swept.await(2, java.util.concurrent.TimeUnit.SECONDS))("nas.lan")
    val msgs = scan(ScanConfig(subnet("10.0.0.0/29"), ports("22"), concurrency = 1), prober, resolver)
    assertEquals(table(msgs).rows, Vector(HostInfo(first, Some("nas.lan"), None, Vector(22))))
    assertEquals(msgs.takeRight(2), List(ScanProgress(6, 6), ScanFinished(stopped = false)))

  test("a prober or resolver that throws does not break the scan"):
    val broken = ip("10.0.0.1")
    val prober = new PortProber:
      def probe(ip: Ipv4, port: Int, timeoutMs: Int): ProbeResult =
        if ip == broken then throw IllegalStateException("boom")
        else if port == 22 then Open
        else ProbeResult.Timeout
    val resolver = new Resolver:
      def reverse(ip: Ipv4): Option[String] = throw IllegalStateException("no DNS")
    val msgs = scan(ScanConfig(subnet("10.0.0.0/30"), ports("22")), prober, resolver)
    assertEquals(table(msgs).rows, Vector(HostInfo(ip("10.0.0.2"), None, None, Vector(22))))
    assertEquals(msgs.takeRight(2), List(ScanProgress(2, 2), ScanFinished(stopped = false)))

  test("fixed hosts are probed on exactly the selected ports, without an ARP read or a sweep"):
    val own = ip("192.168.1.10")
    val list = ports("22,80,443,631,3306,5432,8080,8443,9090,10000")
    assert(list.count > Scanner.ChunkSize)
    val prober = FakeProber(
      Map((own, 22) -> Open, (own, 8443) -> Open, (Ipv4.Loopback, 631) -> Open, (Ipv4.Loopback, 22) -> Open),
      default = Refused
    )
    val resolver = FakeResolver(Map(Ipv4.Loopback -> "localhost"))
    val reads = java.util.concurrent.atomic.AtomicInteger(0)
    val arp = () =>
      reads.incrementAndGet()
      ArpCache(Vector(ArpEntry(own, "aa:bb:cc:00:00:0a", "eth0")))
    val cfg = ScanConfig(ScanTarget.Hosts(Vector(own, Ipv4.Loopback, own)), list, concurrency = 4)
    val msgs = SyncJobs.run("scan", ctx => Scanner.run(cfg, arp, prober, resolver, ctx))
    assertEquals(
      msgs.take(3),
      List(
        ScanStarted(2),
        HostFound(HostInfo(own, None, None, Vector.empty)),
        HostFound(HostInfo(Ipv4.Loopback, None, None, Vector.empty))
      )
    )
    assertEquals(
      table(msgs).rows,
      Vector(
        HostInfo(Ipv4.Loopback, Some("localhost"), None, Vector(22, 631)),
        HostInfo(own, None, None, Vector(22, 8443))
      )
    )
    assertEquals(reads.get, 0)
    // each host once on each port of the list, so neither a sweep nor a probe of another address
    assertEquals(prober.probes.sorted, Vector(Ipv4.Loopback, own).flatMap(h => list.ports.map((h, _))).sorted)
    assertEquals(resolver.lookups.toSet, Set(own, Ipv4.Loopback))
    assertEquals(msgs.takeRight(2), List(ScanProgress(2, 2), ScanFinished(stopped = false)))

  test("the open ports of a host come merged at most every 150 ms, not in a message per chunk"):
    val list = ports("1-4000")
    val start = System.nanoTime()
    val msgs = scan(ScanConfig(ScanTarget.Hosts(Vector(Ipv4.Loopback)), list), FakeProber(Map.empty, default = Open))
    val millis = (System.nanoTime() - start) / 1000000L
    val found = msgs.collect { case HostFound(h) => h }
    // the one when the scan starts, one per 150 ms, and the last
    assert(found.size <= 3 + millis / 150, s"${found.size} messages in $millis ms")
    assertEquals(found.last.openPorts, list.ports.sorted)
    assertEquals(table(msgs).rows.map(_.openPorts), Vector(list.ports.sorted))

  test("a scan of no fixed hosts starts, probes nothing and finishes"):
    val prober = FakeProber(Map.empty)
    val msgs = scan(ScanConfig(ScanTarget.Hosts(Vector.empty), ports("22")), prober)
    assertEquals(msgs, List(ScanStarted(0), ScanFinished(stopped = false)))
    assertEquals(prober.probes, Vector.empty)

  test("cancelling a scan of fixed hosts stops it early with ScanFinished(stopped = true)"):
    val prober = FakeProber(Map.empty, delayMs = 2)
    val rec = Recorder(() => prober.started >= 20)
    val cfg = ScanConfig(ScanTarget.Hosts(Vector(ip("192.168.1.10"), Ipv4.Loopback)), PortSpec.All, concurrency = 4)
    Scanner.run(cfg, () => ArpCache(Vector.empty), prober, FakeResolver(), rec)
    assert(prober.started <= 20 + 4, s"${prober.started} probes")
    val msgs = rec.msgs
    assertEquals(msgs.last, ScanFinished(stopped = true))
    assert(!msgs.exists { case ScanProgress(_, _) => true; case _ => false }, msgs)
    val after = prober.started
    Thread.sleep(50)
    assertEquals(prober.started, after)
