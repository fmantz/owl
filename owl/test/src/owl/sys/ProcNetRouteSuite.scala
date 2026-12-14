// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import owl.net.{Cidr, Ipv4, NetSource}
import owl.testkit.{FakeNetSource, Fixtures}

class ProcNetRouteSuite extends munit.FunSuite:
  private val header = "Iface\tDestination\tGateway \tFlags\tRefCnt\tUse\tMetric\tMask\t\tMTU\tWindow\tIRTT\n"
  private def fixture: Vector[Route] = ProcNetRoute.parse(Fixtures.read("proc/net_route"))
  private def cidr(s: String): Cidr = Cidr.parse(s).fold(fail(_), identity)
  private def ip(a: Int, b: Int, c: Int, d: Int): Ipv4 = Ipv4.of(a, b, c, d)

  /** A table line for `iface` with the given hex fields. */
  private def line(iface: String, dest: String, gateway: String, flags: String, mask: String, metric: Int = 0) =
    s"$iface\t$dest\t$gateway\t$flags\t0\t0\t$metric\t$mask\t0\t0\t0\n"

  test("addresses are little-endian hex: the first octet is the last byte"):
    assertEquals(ProcNet.ipv4("0101A8C0"), Some(ip(192, 168, 1, 1)))
    assertEquals(ProcNet.ipv4("0100007F"), Some(ip(127, 0, 0, 1)))
    assertEquals(ProcNet.ipv4("00FFFFFF"), Some(ip(255, 255, 255, 0)))
    assertEquals(ProcNet.ipv4("ffffffff"), Some(ip(255, 255, 255, 255)))
    assertEquals(ProcNet.ipv4("0101A8C"), None)
    assertEquals(ProcNet.ipv4("0101A8CG"), None)
    assertEquals(ProcNet.hex32("0003"), Some(3))
    assertEquals(ProcNet.hex32("0x6"), Some(6))
    assertEquals(ProcNet.hex32(""), None)
    assertEquals(ProcNet.hex32("123456789"), None)
    assertEquals(ProcNet.hex32("FFFFFFFF"), Some(-1))
    assertEquals(ProcNet.hex32("0x"), None)
    assertEquals(ProcNet.hex32("12G4"), None)
    assertEquals(ProcNet.fields("  1: 0100007F:1F90\t0A  "), Vector("1:", "0100007F:1F90", "0A"))
    assertEquals(ProcNet.fields(" \t "), Vector.empty)

  test("parses every route of the fixture in table order"):
    val routes = fixture
    assertEquals(routes.map(_.iface), Vector("wlan0", "eth0", "docker0", "eth0", "eth0", "wlan0", "virbr0"))
    assertEquals(routes(1), Route("eth0", ip(0, 0, 0, 0), ip(192, 168, 1, 1), ip(0, 0, 0, 0), 0x3, 100))
    assertEquals(routes(2), Route("docker0", ip(172, 17, 0, 0), ip(0, 0, 0, 0), ip(255, 255, 0, 0), 0x1, 0))
    assertEquals(routes(3), Route("eth0", ip(192, 168, 1, 1), ip(0, 0, 0, 0), ip(255, 255, 255, 255), 0x5, 100))
    assertEquals(routes(4), Route("eth0", ip(192, 168, 1, 0), ip(0, 0, 0, 0), ip(255, 255, 255, 0), 0x1, 100))
    assertEquals(routes(0).gateway, ip(10, 10, 0, 1))
    assert(routes(1).isDefault && routes(1).isUp && !routes(1).isConnected)
    assert(routes(4).isConnected && !routes(4).isDefault)
    assert(!routes(6).isUp)

  test("the primary subnet is the connected route of the default route's interface"):
    assertEquals(ProcNetRoute.primarySubnet(fixture), Some(("eth0", cidr("192.168.1.0/24"))))

  test("the default route with the lowest metric wins"):
    assertEquals(ProcNetRoute.defaultRoute(fixture).map(_.iface), Some("eth0"))
    val wifiOnly = fixture.filterNot(_.iface == "eth0")
    assertEquals(ProcNetRoute.primarySubnet(wifiOnly), Some(("wlan0", cidr("10.10.0.0/16"))))

  test("a down route is ignored"):
    val text = header + line("eth0", "00000000", "0101A8C0", "0002", "00000000") +
      line("eth0", "0001A8C0", "00000000", "0001", "00FFFFFF")
    assertEquals(ProcNetRoute.primarySubnet(ProcNetRoute.parse(text)), None)
    val downSubnet = header + line("eth0", "00000000", "0101A8C0", "0003", "00000000") +
      line("eth0", "0001A8C0", "00000000", "0000", "00FFFFFF")
    assertEquals(ProcNetRoute.primarySubnet(ProcNetRoute.parse(downSubnet)), None)

  test("of several connected subnets, the largest one holding the gateway wins, else the first"):
    val routes = ProcNetRoute.parse(
      header + line("eth0", "000010AC", "00000000", "0001", "0000F0FF") +
        line("eth0", "0002A8C0", "00000000", "0001", "00FFFFFF") +
        line("eth0", "0102A8C0", "00000000", "0005", "FFFFFFFF")
    )
    assertEquals(ProcNetRoute.connectedSubnet(routes, "eth0", ip(192, 168, 2, 1)), Some(cidr("192.168.2.0/24")))
    assertEquals(ProcNetRoute.connectedSubnet(routes, "eth0").map(_.toString), Some("172.16.0.0/12"))
    assertEquals(ProcNetRoute.connectedSubnet(routes, "eth1"), None)

  test("only a host route to the gateway gives that /32"):
    val routes = ProcNetRoute.parse(
      header + line("ens4", "00000000", "0100800A", "0003", "00000000") +
        line("ens4", "0100800A", "00000000", "0005", "FFFFFFFF")
    )
    assertEquals(ProcNetRoute.primarySubnet(routes), Some(("ens4", cidr("10.128.0.1/32"))))

  test("no default route gives no primary subnet"):
    val routes = fixture.filterNot(_.isDefault)
    assertEquals(ProcNetRoute.defaultRoute(routes), None)
    assertEquals(ProcNetRoute.primarySubnet(routes), None)

  test("the header alone and malformed lines give no routes"):
    assertEquals(ProcNetRoute.parse(header), Vector.empty)
    assertEquals(ProcNetRoute.parse(""), Vector.empty)
    val bad = header + "eth0\t0000000G\t00000000\t0001\t0\t0\t0\t00FFFFFF\t0\t0\t0\n" +
      "eth0\t00000000\t00000000\t0001\t0\t0\tx\t00FFFFFF\t0\t0\t0\n" + "eth0\t00000000\n"
    assertEquals(ProcNetRoute.parse(bad), Vector.empty)

  test("detectSubnet finds the primary subnet through a NetSource"):
    val src = FakeNetSource(route = Right(Fixtures.read("proc/net_route")))
    assertEquals(NetSource.detectSubnet(src), Right(("eth0", cidr("192.168.1.0/24"))))

  test("detectSubnet explains why no subnet was found"):
    def detect(text: String) = NetSource.detectSubnet(FakeNetSource(route = Right(text)))
    assertEquals(
      detect(header + line("eth0", "0001A8C0", "00000000", "0001", "00FFFFFF")),
      Left(
        "no default route, so no subnet to scan"
      )
    )
    assertEquals(
      detect(header + line("tun0", "00000000", "00000000", "0001", "00000000")),
      Left(
        "no connected subnet on tun0"
      )
    )
    val eight = header + line("eth0", "00000000", "0100000A", "0003", "00000000") +
      line("eth0", "0000000A", "00000000", "0001", "000000FF")
    assertEquals(detect(eight), Left("eth0: subnet too large (max /16): 10.0.0.0/8"))
    val unreadable = FakeNetSource(route = Left("cannot read /proc/net/route: Permission denied"))
    assertEquals(NetSource.detectSubnet(unreadable), Left("cannot read /proc/net/route: Permission denied"))
