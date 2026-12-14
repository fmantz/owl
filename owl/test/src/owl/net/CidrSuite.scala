// Created by Claude Code
// Checked by Florian Mantz
package owl.net

class CidrSuite extends munit.FunSuite:
  private def cidr(s: String): Cidr = Cidr.parse(s).fold(fail(_), identity)
  private def ip(s: String): Ipv4 = Ipv4.parse(s).fold(fail(_), identity)
  private def err(s: String): String = Cidr.parse(s).swap.getOrElse(fail(s"accepted $s"))

  test("a /24 has 254 hosts, without the network and broadcast address"):
    val c = cidr("192.168.1.0/24")
    assertEquals(c.network, ip("192.168.1.0"))
    assertEquals(c.prefix, 24)
    assertEquals(c.mask, 0xffffff00)
    assertEquals(c.broadcast, ip("192.168.1.255"))
    assertEquals(c.size, 254L)
    val hosts = c.hosts.toVector
    assertEquals(hosts.size, 254)
    assertEquals(hosts.head, ip("192.168.1.1"))
    assertEquals(hosts.last, ip("192.168.1.254"))
    assertEquals(c.toString, "192.168.1.0/24")

  test("parse clears the host bits"):
    assertEquals(cidr("192.168.1.77/24"), cidr("192.168.1.0/24"))
    assertEquals(cidr("10.20.30.40/16").toString, "10.20.0.0/16")
    assertEquals(cidr(" 172.16.5.9/30 ").toString, "172.16.5.8/30")

  test("a /32 is the one address, a /31 both addresses (RFC 3021)"):
    val single = cidr("10.0.0.5/32")
    assertEquals(single.size, 1L)
    assertEquals(single.hosts.toVector, Vector(ip("10.0.0.5")))
    val pair = cidr("10.0.0.5/31")
    assertEquals(pair.network, ip("10.0.0.4"))
    assertEquals(pair.size, 2L)
    assertEquals(pair.hosts.toVector, Vector(ip("10.0.0.4"), ip("10.0.0.5")))

  test("a /30 has two hosts and a /16 has 65 534, in ascending order"):
    assertEquals(cidr("10.0.0.0/30").hosts.toVector, Vector(ip("10.0.0.1"), ip("10.0.0.2")))
    val big = cidr("10.1.0.0/16")
    assertEquals(big.size, 65534L)
    val hosts = big.hosts.toVector
    assertEquals(hosts.size, 65534)
    assertEquals(hosts.head, ip("10.1.0.1"))
    assertEquals(hosts.last, ip("10.1.255.254"))
    assertEquals(hosts, hosts.sorted)

  test("host enumeration crosses octet boundaries and handles the top of the address space"):
    val c = cidr("192.168.0.0/23")
    assertEquals(c.size, 510L)
    assert(c.hosts.contains(ip("192.168.0.255")))
    assert(c.hosts.contains(ip("192.168.1.0")))
    val top = cidr("255.255.255.0/24")
    assertEquals(top.hosts.toVector.last, ip("255.255.255.254"))
    assertEquals(top.hosts.size, 254)

  test("contains tests membership by the mask"):
    val c = cidr("192.168.1.0/24")
    assert(c.contains(ip("192.168.1.0")))
    assert(c.contains(ip("192.168.1.255")))
    assert(!c.contains(ip("192.168.2.1")))

  test("prefixes below /16 are rejected as too large to scan"):
    assertEquals(err("10.0.0.0/8"), "subnet too large (max /16): 10.0.0.0/8")
    assertEquals(err("172.16.0.0/15"), "subnet too large (max /16): 172.16.0.0/15")
    assertEquals(err("0.0.0.0/0"), "subnet too large (max /16): 0.0.0.0/0")

  test("rejects bad addresses, missing and bad prefixes"):
    assertEquals(err("192.168.1.0"), "invalid subnet \"192.168.1.0\": missing the prefix length, e.g. 192.168.1.0/24")
    assertEquals(err("192.168.1.0/33"), "invalid subnet \"192.168.1.0/33\": prefix /33 is above /32")
    assertEquals(err("192.168.1.0/"), "invalid subnet \"192.168.1.0/\": prefix \"\" is not a number 0–32")
    assertEquals(err("192.168.1.0/x"), "invalid subnet \"192.168.1.0/x\": prefix \"x\" is not a number 0–32")
    assertEquals(err("192.168.1.0/-1"), "invalid subnet \"192.168.1.0/-1\": prefix \"-1\" is not a number 0–32")
    assertEquals(err("192.168.1.0/24/1"), "invalid subnet \"192.168.1.0/24/1\": prefix \"24/1\" is not a number 0–32")
    assertEquals(err("192.168.300.0/24"), "invalid IPv4 address \"192.168.300.0\": 300 is above 255")
    assertEquals(err("192.168.1/24"), "invalid IPv4 address \"192.168.1\": expected four numbers like 192.168.1.10")

  test("of and withMask build subnets of any size; scannable applies the /16 limit"):
    val eight = Cidr.of(ip("10.1.2.3"), 8).fold(fail(_), identity)
    assertEquals(eight.toString, "10.0.0.0/8")
    assertEquals(eight.size, 16777214L)
    assertEquals(Cidr.of(ip("10.1.2.3"), 33), Left("prefix /33 is out of range (0–32)"))
    assertEquals(Cidr.withMask(ip("192.168.1.9"), ip("255.255.255.0")), Right(cidr("192.168.1.0/24")))
    assertEquals(Cidr.withMask(ip("0.0.0.0"), ip("0.0.0.0")).map(_.prefix), Right(0))
    assertEquals(Cidr.withMask(ip("10.0.0.0"), ip("255.0.255.0")), Left("netmask 255.0.255.0 is not contiguous"))
    assertEquals(Cidr.scannable(eight), Left("subnet too large (max /16): 10.0.0.0/8"))
    assertEquals(Cidr.scannable(cidr("10.1.0.0/16")), Right(cidr("10.1.0.0/16")))
