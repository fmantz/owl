// Created by Claude Code
// Checked by Florian Mantz
package owl.net

class ServicesSuite extends munit.FunSuite:
  test("label is port/name for a known service and the bare port otherwise"):
    assertEquals(Services.label(22), "22/ssh")
    assertEquals(Services.label(443), "443/https")
    assertEquals(Services.label(4444), "4444")
    assertEquals(Services.name(4444), None)

  test("the common list holds about 100 ports, ascending, each with a name"):
    val common = Services.common
    assert(common.size >= 90 && common.size <= 120, common.size.toString)
    assertEquals(common, common.distinct.sorted)
    assert(common.forall(p => p >= 1 && p <= 65535))
    val unnamed = common.filter(p => Services.name(p).forall(_.isEmpty))
    assertEquals(unnamed, Vector.empty)

  test("the common list includes the ports the spec names"):
    val required = List(21, 22, 23, 25, 53, 80, 110, 111, 135, 139, 143, 443, 445, 993, 995, 1433, 1521, 2049, 3000,
      3306, 3389, 5000, 5432, 5672, 5900, 6379, 8000, 8080, 8443, 9090, 9200, 11211, 27017)
    assertEquals(required.filterNot(Services.common.contains), Nil)

  test("well-known TCP names"):
    val expected = Map(
      21 -> "ftp",
      23 -> "telnet",
      25 -> "smtp",
      53 -> "domain",
      80 -> "http",
      110 -> "pop3",
      111 -> "rpcbind",
      135 -> "msrpc",
      139 -> "netbios-ssn",
      143 -> "imap",
      445 -> "microsoft-ds",
      993 -> "imaps",
      995 -> "pop3s",
      1433 -> "mssql",
      1521 -> "oracle",
      2049 -> "nfs",
      3306 -> "mysql",
      3389 -> "ms-wbt-server",
      5432 -> "postgresql",
      5672 -> "amqp",
      5900 -> "vnc",
      6379 -> "redis",
      8080 -> "http-alt",
      8443 -> "https-alt",
      9200 -> "elasticsearch",
      11211 -> "memcached",
      27017 -> "mongodb"
    )
    for (port, name) <- expected do assertEquals(Services.name(port), Some(name), s"port $port")

  test("UDP names come first for UDP, falling back to the TCP name"):
    for p <- List(53, 67, 68, 123, 137, 161, 500, 514, 1900, 5353) do
      assert(Services.udp.contains(p), s"udp $p")
      assert(Services.name(p, udp = true).isDefined, s"udp $p")
    assertEquals(Services.label(514, udp = true), "514/syslog")
    assertEquals(Services.label(514), "514/shell")
    assertEquals(Services.label(5353, udp = true), "5353/mdns")
    assertEquals(Services.label(123), "123")
    assertEquals(Services.label(22, udp = true), "22/ssh")
