// Created by Claude Code
// Checked by Florian Mantz
package owl.net

class Ipv4Suite extends munit.FunSuite:
  private def ip(s: String): Ipv4 = Ipv4.parse(s).fold(fail(_), identity)

  test("parse and format round-trip, with the first octet as the most significant byte"):
    assertEquals(ip("192.168.1.10"), Ipv4.of(192, 168, 1, 10))
    assertEquals(ip("192.168.1.10").format, "192.168.1.10")
    assertEquals(ip(" 10.0.0.1 ").toString, "10.0.0.1")
    assertEquals(ip("0.0.0.0").bits, 0)
    assertEquals(ip("0.0.0.1").bits, 1)
    assertEquals(ip("255.255.255.255").bits, -1)
    assertEquals(ip("1.2.3.4").octets, Vector(1, 2, 3, 4))
    assertEquals(ip("192.168.1.200").bytes.toVector, Vector[Byte](-64, -88, 1, -56))

  test("toLong is unsigned, so it sorts high addresses after low ones"):
    assertEquals(ip("255.255.255.255").toLong, 4294967295L)
    assertEquals(ip("128.0.0.0").toLong, 2147483648L)
    assertEquals(Ipv4.fromLong(3232235777L), ip("192.168.1.1"))

  test("the given Ordering sorts numerically, not by text"):
    val sorted = Vector("192.168.1.10", "10.0.0.2", "192.168.1.9", "200.1.1.1", "9.255.255.255").map(ip).sorted
    assertEquals(sorted.map(_.format), Vector("9.255.255.255", "10.0.0.2", "192.168.1.9", "192.168.1.10", "200.1.1.1"))

  test("rejects malformed addresses with a message naming the input"):
    def err(s: String): String = Ipv4.parse(s).swap.getOrElse(fail(s"accepted $s"))
    assertEquals(err("1.2.3"), "invalid IPv4 address \"1.2.3\": expected four numbers like 192.168.1.10")
    assertEquals(err("1.2.3.4.5"), "invalid IPv4 address \"1.2.3.4.5\": expected four numbers like 192.168.1.10")
    assertEquals(err("1.2.3.4."), "invalid IPv4 address \"1.2.3.4.\": expected four numbers like 192.168.1.10")
    assertEquals(err("1..3.4"), "invalid IPv4 address \"1..3.4\": empty number")
    assertEquals(err("1.2.x.4"), "invalid IPv4 address \"1.2.x.4\": \"x\" is not a number 0–255")
    assertEquals(err("1.2.-3.4"), "invalid IPv4 address \"1.2.-3.4\": \"-3\" is not a number 0–255")
    assertEquals(err("1.2.3.1000"), "invalid IPv4 address \"1.2.3.1000\": \"1000\" is not a number 0–255")
    assertEquals(err("256.1.1.1"), "invalid IPv4 address \"256.1.1.1\": 256 is above 255")
    assertEquals(err("10.01.0.1"), "invalid IPv4 address \"10.01.0.1\": \"01\" has a leading zero")
    assertEquals(err(""), "invalid IPv4 address \"\": expected four numbers like 192.168.1.10")

  test("Loopback is 127.0.0.1, and isLoopback holds for all of 127.0.0.0/8"):
    assertEquals(Ipv4.Loopback, ip("127.0.0.1"))
    assert(ip("127.0.0.1").isLoopback)
    assert(ip("127.255.255.254").isLoopback)
    assert(!ip("126.255.255.255").isLoopback)
    assert(!ip("128.0.0.1").isLoopback)
    assert(!ip("192.168.1.10").isLoopback)
