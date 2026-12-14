// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import owl.testkit.Fixtures

class ProcNetSuite extends munit.FunSuite:
  private def table(p: Proto): Vector[Conn] = ProcNet.parseSockets(Fixtures.read(s"proc/net_${p.table}"), p)
  private def addr(ip: String, port: Int) = SockAddr(ip, port)
  private val tcpHeader = "  sl  local_address rem_address   st tx_queue rx_queue tr tm->when retrnsmt   uid\n"

  /** A socket table line with the given address fields and state. */
  private def line(local: String, remote: String, st: String) =
    s"   0: $local $remote $st 00000000:00000000 00:00000000 00000000  1000        0 4711 1 0000000041ab8858\n"

  /** The kernel's hex of the IPv6 address with eight 16-bit `groups`: four words, each in little-endian byte order. */
  private def hex6(groups: Int*): String =
    groups
      .grouped(2)
      .map { g =>
        val h = Integer.toHexString(Integer.reverseBytes(g(0) << 16 | g(1))).toUpperCase
        "0" * (8 - h.length) + h
      }
      .mkString

  test("parseDev reads every interface of the fixture in table order"):
    assertEquals(
      ProcNet.parseDev(Fixtures.read("proc/net_dev")),
      Vector(
        IfCounters("lo", 279015873L, 279015873L),
        IfCounters("eth0", 1306163376L, 68892852L),
        IfCounters("wlan0", 0L, 0L),
        IfCounters("docker0", 52428800L, 10485760L)
      )
    )

  test("parseDev reads 64-bit counters and a counter right after the colon, and skips malformed lines"):
    val zeros = " 0" * 14
    val text = Seq(
      "Inter-|   Receive |  Transmit",
      s"  eth1:5000000000000 7$zeros", // no space after the colon, as older kernels write it
      "  eth2: 12 1 0 0 0 0 0 0 34 1 0 0", // too few fields
      s"  eth3: x 1 0 0 0 0 0 0 34$zeros",
      s"    : 1 1 0 0 0 0 0 0 2$zeros",
      s"  eth4: -1 1 0 0 0 0 0 0 2$zeros",
      "",
      s"  eth5: 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16"
    ).mkString("\n")
    assertEquals(ProcNet.parseDev(text), Vector(IfCounters("eth1", 5000000000000L, 0L), IfCounters("eth5", 1L, 9L)))

  test("IPv4 sockets: the hex addresses and ports are little-endian"):
    val tcp = table(Proto.Tcp)
    assertEquals(tcp.size, 9)
    assertEquals(tcp(1), Conn(Proto.Tcp, addr("127.0.0.1", 8080), addr("0.0.0.0", 0), "LISTEN"))
    assertEquals(tcp(4), Conn(Proto.Tcp, addr("192.168.1.10", 53778), addr("203.0.113.7", 443), "ESTABLISHED"))
    assertEquals(tcp(7).remote, addr("192.0.2.15", 51000))
    assertEquals(
      table(Proto.Udp).map(_.local),
      Vector(addr("127.0.0.53", 53), addr("192.168.1.10", 68), addr("0.0.0.0", 5353), addr("192.168.1.10", 41969))
        :+ addr("192.168.1.10", 57760)
    )

  test("IPv6 sockets: four little-endian words, formatted compressed"):
    val tcp6 = table(Proto.Tcp6)
    assertEquals(
      tcp6.map(_.local.ip),
      Vector("::", "::1", "::ffff:127.0.0.1", "2001:db8:0:1::10", "2001:db8:0:1::10", "::1")
    )
    assertEquals(tcp6(4).remote, addr("2001:db8:85a3::8a2e:370:7334", 443))
    assertEquals(tcp6(5), Conn(Proto.Tcp6, addr("::1", 3000), addr("::1", 52000), "ESTABLISHED"))
    assertEquals(table(Proto.Udp6).map(_.local), Vector(addr("fe80::1", 546), addr("::", 5353)))

  test("IPv6 text: the longest run of two or more zero groups becomes ::, the first of equals"):
    def text(groups: Int*) = ProcNet.ipv6(hex6(groups*))
    assertEquals(text(0, 0, 0, 0, 0, 0, 0, 0), Some("::"))
    assertEquals(text(0, 0, 0, 0, 0, 0, 0, 1), Some("::1"))
    assertEquals(text(1, 0, 0, 0, 0, 0, 0, 0), Some("1::"))
    assertEquals(text(0xfe80, 0, 0, 0, 0x2aa, 0xff, 0xfe28, 0x9c5a), Some("fe80::2aa:ff:fe28:9c5a"))
    assertEquals(text(0x2001, 0xdb8, 0, 1, 0, 0, 0, 0x10), Some("2001:db8:0:1::10"))
    assertEquals(text(0x2001, 0xdb8, 0, 0, 1, 0, 0, 1), Some("2001:db8::1:0:0:1"))
    assertEquals(text(1, 2, 3, 4, 5, 6, 7, 8), Some("1:2:3:4:5:6:7:8"))
    assertEquals(text(0xabcd, 0xef01, 0, 0xffff, 0, 0, 0, 0), Some("abcd:ef01:0:ffff::"))

  test("IPv6 text: an IPv4-mapped address ends in the dotted quad"):
    assertEquals(ProcNet.ipv6(hex6(0, 0, 0, 0, 0, 0xffff, 0xc0a8, 0x010a)), Some("::ffff:192.168.1.10"))
    assertEquals(ProcNet.ipv6("0000000000000000FFFF00000100007F"), Some("::ffff:127.0.0.1"))
    assertEquals(ProcNet.ipv6(hex6(1, 0, 0, 0, 0, 0xffff, 0xa00, 1)), Some("1::ffff:a00:1"))

  test("IPv6 hex must be 32 hex digits"):
    assertEquals(ProcNet.ipv6("0" * 31), None)
    assertEquals(ProcNet.ipv6("0" * 33), None)
    assertEquals(ProcNet.ipv6("G" + "0" * 31), None)
    assertEquals(ProcNet.ipv6("0x" + "0" * 30), None)

  test("IPv6 text: two equal zero runs keep the first, one zero group stays, a later longer run wins"):
    def text(groups: Int*) = ProcNet.ipv6(hex6(groups*))
    assertEquals(text(0, 0, 1, 0, 0, 2, 3, 4), Some("::1:0:0:2:3:4"))
    assertEquals(text(1, 0, 2, 0, 3, 0, 4, 0), Some("1:0:2:0:3:0:4:0"))
    assertEquals(text(0, 0, 1, 0, 0, 0, 2, 3), Some("0:0:1::2:3"))
    assertEquals(text(0, 1, 0, 0, 0, 0, 0, 2), Some("0:1::2"))
    assertEquals(text(0, 0, 0, 0, 0, 0, 0xffff, 1), Some("::ffff:1"))

  test("the sockets of a table share one text per address"):
    val v4 = ProcNet.parseSockets(
      tcpHeader + line("0100007F:1F90", "0101A8C0:0050", "01") + line("0100007F:1F91", "0101A8C0:0051", "01"),
      Proto.Tcp
    )
    assertEquals(v4.map(_.local.ip), Vector("127.0.0.1", "127.0.0.1"))
    assert(v4(0).local.ip eq v4(1).local.ip)
    assert(v4(0).remote.ip eq v4(1).remote.ip)
    val hex = hex6(0x2001, 0xdb8, 0, 0, 0, 0, 0, 1)
    val v6 = ProcNet.parseSockets(
      tcpHeader + line(s"$hex:1F90", s"$hex:0050", "01") + line(s"$hex:1F91", s"$hex:0051", "01"),
      Proto.Tcp6
    )
    assertEquals(v6.map(_.local.ip), Vector("2001:db8::1", "2001:db8::1"))
    assert(v6(0).local.ip eq v6(1).remote.ip)

  test("TCP state codes have their kernel names; an unknown code keeps its hex"):
    val codes = (1 to 12).map(n => f"$n%02X")
    val text = tcpHeader + codes.map(line("0100007F:1F90", "00000000:0000", _)).mkString
    assertEquals(
      ProcNet.parseSockets(text, Proto.Tcp).map(_.state),
      Vector(
        "ESTABLISHED",
        "SYN_SENT",
        "SYN_RECV",
        "FIN_WAIT1",
        "FIN_WAIT2",
        "TIME_WAIT",
        "CLOSE",
        "CLOSE_WAIT",
        "LAST_ACK",
        "LISTEN",
        "CLOSING",
        "0C"
      )
    )
    assertEquals(
      table(Proto.Tcp).map(_.state).distinct,
      Vector("LISTEN", "ESTABLISHED", "TIME_WAIT", "CLOSE_WAIT", "SYN_SENT")
    )

  test("UDP 07 is UNCONN and 01 is ESTAB"):
    assertEquals(table(Proto.Udp).map(_.state), Vector("UNCONN", "UNCONN", "UNCONN", "ESTAB", "ESTAB"))
    assertEquals(table(Proto.Udp6).map(_.state), Vector("UNCONN", "UNCONN"))
    val text = tcpHeader + line("0100007F:1F90", "00000000:0000", "0a")
    assertEquals(ProcNet.parseSockets(text, Proto.Udp).map(_.state), Vector("0A"))

  test("malformed socket lines are skipped"):
    val ok = line("0100007F:1F90", "00000000:0000", "0A")
    val text = tcpHeader + Seq(
      ok,
      line("00000000000000000000000001000000:1F90", "00000000:0000", "0A"), // an IPv6 address in an IPv4 table
      line("0100007F", "00000000:0000", "0A"),
      line("0100007F:1F90:01", "00000000:0000", "0A"),
      line("0100007F:1F9", "00000000:0000", "0A"),
      line("0100007F:1F9G", "00000000:0000", "0A"),
      line("0100007F:1F90", "00000000:0000", "ZZ"),
      line("0100007F:1F90", "00000000:0000", "00A"),
      "   1: 0100007F:1F90 00000000:0000\n",
      "\n"
    ).mkString
    assertEquals(ProcNet.parseSockets(text, Proto.Tcp).size, 1)
    assertEquals(ProcNet.parseSockets(text, Proto.Tcp6), Vector.empty)
    assertEquals(ProcNet.parseSockets("", Proto.Udp), Vector.empty)

  test("listening TCP ports: LISTEN on a wildcard or loopback address, deduplicated and sorted"):
    val tcp = Fixtures.read("proc/net_tcp")
    val tcp6 = Fixtures.read("proc/net_tcp6")
    // 3306 and 9090 listen on a LAN address only; 8080 and 22 are in both tables
    assertEquals(ProcNet.listeningTcpPorts(tcp, tcp6), Vector(22, 53, 3000, 8080))
    assertEquals(ProcNet.listeningTcpPorts(tcp, ""), Vector(22, 53, 8080))
    assertEquals(ProcNet.listeningTcpPorts("", ""), Vector.empty)

  test("the service comes from the remote port if it is known, else from the local port"):
    val tcp = table(Proto.Tcp)
    assertEquals(
      tcp.map(_.service),
      Vector("ssh", "http-alt", "domain", "mysql", "https", "ssh", "http-alt", "ssh", "http").map(Some(_))
    )
    assertEquals(table(Proto.Udp).map(_.service), Vector("domain", "bootpc", "mdns", "domain", "quic").map(Some(_)))
    assertEquals(table(Proto.Udp6).map(_.service), Vector(None, Some("mdns")))
    val proxied = Conn(Proto.Tcp6, addr("::1", 8080), addr("::1", 443), "ESTABLISHED")
    assertEquals(proxied.service, Some("https"))
    assertEquals(Conn(Proto.Tcp, addr("10.0.0.1", 40000), addr("10.0.0.2", 0), "CLOSE").service, None)

  test("socket addresses format as ip:port, IPv6 in brackets and port 0 as *"):
    assertEquals(addr("127.0.0.1", 8080).format, "127.0.0.1:8080")
    assertEquals(addr("0.0.0.0", 0).format, "0.0.0.0:*")
    assertEquals(addr("::1", 3000).toString, "[::1]:3000")
    assertEquals(addr("::", 0).format, "[::]:*")
    assert(addr("::", 0).isWildcard && addr("0.0.0.0", 22).isWildcard && !addr("::1", 22).isWildcard)
    assert(addr("127.0.0.53", 53).isLoopback && addr("::1", 1).isLoopback && addr("::ffff:127.0.0.1", 1).isLoopback)
    assert(!addr("192.168.1.10", 22).isLoopback && !addr("::ffff:10.0.0.1", 1).isLoopback)

  test("protocols name their table and their label"):
    assertEquals(Proto.values.toVector.map(_.table), Vector("tcp", "tcp6", "udp", "udp6"))
    assertEquals(Proto.values.toVector.map(_.label), Vector("TCP", "TCP6", "UDP", "UDP6"))
    assertEquals(Proto.values.toVector.filter(_.isUdp), Vector(Proto.Udp, Proto.Udp6))
    assertEquals(Proto.values.toVector.filter(_.isV6), Vector(Proto.Tcp6, Proto.Udp6))
