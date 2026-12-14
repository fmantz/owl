// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.sys.{ProcNetFibTrie, ProcNetRoute}
import owl.testkit.{FakeNetSource, Fixtures}
import owl.testkit.TempDirs.withTempDir

class NetSourceSuite extends munit.FunSuite:
  test("ProcNetSource reads the tables from its directory"):
    withTempDir: dir =>
      os.write(dir / "arp", "IP address HW type Flags HW address Mask Device\n")
      os.write(dir / "route", "Iface\tDestination\n")
      os.write(dir / "fib_trie", "Main:\n")
      val src = ProcNetSource(dir)
      assertEquals(src.arpTable(), Right("IP address HW type Flags HW address Mask Device\n"))
      assertEquals(src.routeTable(), Right("Iface\tDestination\n"))
      assertEquals(src.fibTrie(_.toVector), Right(Vector("Main:")))

  test("a missing table is a Left with the path and the reason"):
    withTempDir: dir =>
      val src = ProcNetSource(dir)
      assertEquals(src.arpTable(), Left(s"cannot read ${dir / "arp"}: No such file or directory"))
      assertEquals(NetSource.detectSubnet(src), Left(s"cannot read ${dir / "route"}: No such file or directory"))

  test("the real /proc/net/route is read in full although /proc reports a size of 0"):
    val real = os.root / "proc" / "net" / "route"
    assume(os.exists(real), "no /proc/net/route")
    val text = ProcNetSource().routeTable().fold(fail(_), identity)
    assert(text.startsWith("Iface"), text)
    assertEquals(ProcNetRoute.parse(text).size, text.linesIterator.count(_.trim.nonEmpty) - 1)

  test("the real /proc/net/fib_trie is read in full"):
    val real = os.root / "proc" / "net" / "fib_trie"
    assume(os.exists(real), "no /proc/net/fib_trie")
    val lines = ProcNetSource().fibTrie(_.toVector).fold(fail(_), identity)
    assert(lines.head.endsWith(":"), lines.mkString("\n"))
    assert(ProcNetFibTrie.localAddresses(lines.iterator).contains(Ipv4.Loopback), lines.mkString("\n"))

  test("ownAddress is the local address inside the primary interface's subnet"):
    // the fixture lists 10.10.3.7 (wlan0), 127.0.0.1 and 172.17.0.1 (docker0) before it
    assertEquals(NetSource.ownAddress(FakeNetSource()), Right(Ipv4.of(192, 168, 1, 10)))

  test("ownAddress reads fib_trie only up to the address it finds"):
    withTempDir: dir =>
      os.write(dir / "route", Fixtures.read("proc/net_route"))
      os.write(dir / "fib_trie", "Main:\n  |-- 192.168.1.10\n     /32 host LOCAL\n" + "garbage\n" * 100000)
      var read = 0
      val src = new NetSource:
        private val real = ProcNetSource(dir)
        def arpTable() = real.arpTable()
        def routeTable() = real.routeTable()
        def fibTrie[A](f: Iterator[String] => A) = real.fibTrie(lines => f(lines.map { l => read += 1; l }))
      assertEquals(NetSource.ownAddress(src), Right(Ipv4.of(192, 168, 1, 10)))
      assertEquals(read, 3)

  test("ownAddress needs no scannable subnet: a /8 is fine"):
    val route =
      "Iface\tDestination\tGateway \tFlags\tRefCnt\tUse\tMetric\tMask\t\tMTU\tWindow\tIRTT\n" +
        "eth0\t00000000\t0100000A\t0003\t0\t0\t100\t00000000\t0\t0\t0\n" +
        "eth0\t0000000A\t00000000\t0001\t0\t0\t100\t000000FF\t0\t0\t0\n"
    val fib = "Local:\n  |-- 10.20.30.40\n     /32 host LOCAL\n"
    val src = FakeNetSource(route = Right(route), fib = Right(fib))
    assert(NetSource.detectSubnet(src).isLeft)
    assertEquals(NetSource.ownAddress(src), Right(Ipv4.of(10, 20, 30, 40)))

  test("ownAddress finds a /32 address beside an on-link gateway, as on a cloud VM, but not docker0's"):
    // default via 10.128.0.1 dev ens4, 10.128.0.1 dev ens4 scope link, 10.128.0.5/32 on ens4
    val route =
      "Iface\tDestination\tGateway \tFlags\tRefCnt\tUse\tMetric\tMask\t\tMTU\tWindow\tIRTT\n" +
        "ens4\t00000000\t0100800A\t0003\t0\t0\t100\t00000000\t0\t0\t0\n" +
        "ens4\t0100800A\t00000000\t0005\t0\t0\t100\tFFFFFFFF\t0\t0\t0\n" +
        "docker0\t000011AC\t00000000\t0001\t0\t0\t0\t0000FFFF\t0\t0\t0\n"
    val fib = "Local:\n  |-- 127.0.0.1\n     /32 host LOCAL\n  |-- 172.17.0.1\n     /32 host LOCAL\n" +
      "  |-- 10.128.0.5\n     /32 host LOCAL\n"
    val src = FakeNetSource(route = Right(route), fib = Right(fib))
    assertEquals(NetSource.detectSubnet(src).map(_._2.toString), Right("10.128.0.1/32"))
    assertEquals(NetSource.ownAddress(src), Right(Ipv4.of(10, 128, 0, 5)))

  test("ownAddress needs no connected subnet: a default route `onlink` alone is fine"):
    val route =
      "Iface\tDestination\tGateway \tFlags\tRefCnt\tUse\tMetric\tMask\t\tMTU\tWindow\tIRTT\n" +
        "eth0\t00000000\t01011FAC\t0003\t0\t0\t0\t00000000\t0\t0\t0\n"
    val fib = "Local:\n  |-- 127.0.0.1\n     /32 host LOCAL\n  |-- 203.0.113.9\n     /32 host LOCAL\n"
    val src = FakeNetSource(route = Right(route), fib = Right(fib))
    assertEquals(NetSource.detectSubnet(src), Left("no connected subnet on eth0"))
    assertEquals(NetSource.ownAddress(src), Right(Ipv4.of(203, 0, 113, 9)))
    assertEquals(
      NetSource.ownAddress(FakeNetSource(route = Right(route), fib = Right("Main:\n"))),
      Left("no local address on eth0")
    )

  test("ownAddress fails with a reason: no route, no default route, no fib_trie, no address in the subnet"):
    assertEquals(
      NetSource.ownAddress(FakeNetSource(route = Left("cannot read /proc/net/route: Permission denied"))),
      Left("cannot read /proc/net/route: Permission denied")
    )
    assertEquals(
      NetSource.ownAddress(FakeNetSource(route = Right("Iface\tDestination\n"))),
      Left("no default route, so no subnet to scan")
    )
    assertEquals(
      NetSource.ownAddress(FakeNetSource(fib = Left("cannot read /proc/net/fib_trie: No such file or directory"))),
      Left("cannot read /proc/net/fib_trie: No such file or directory")
    )
    // 172.17.0.2 lies in docker0's subnet, so it is not on eth0
    val elsewhere = Fixtures.read("proc/net_fib_trie").replace("192.168.1.10", "172.17.0.2")
    assertEquals(
      NetSource.ownAddress(FakeNetSource(fib = Right(elsewhere))),
      Left("no local address in 192.168.1.0/24 on eth0")
    )
    assertEquals(
      NetSource.ownAddress(FakeNetSource(fib = Right("Main:\n"))),
      Left("no local address in 192.168.1.0/24 on eth0")
    )
