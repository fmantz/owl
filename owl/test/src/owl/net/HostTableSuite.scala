// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.sys.ArpEntry

class HostTableSuite extends munit.FunSuite:
  private def ip(s: String): Ipv4 = Ipv4.parse(s).fold(fail(_), identity)
  private def host(s: String, ports: Int*): HostInfo = HostInfo(ip(s), None, None, ports.toVector)

  test("rows are sorted by numeric IP, so 10.0.0.9 comes before 10.0.0.10"):
    val t = HostTable.of(Seq(host("10.0.0.10"), host("10.0.0.9"), host("10.0.0.100"), host("9.255.255.255")))
    assertEquals(t.rows.map(_.ip.format), Vector("9.255.255.255", "10.0.0.9", "10.0.0.10", "10.0.0.100"))

  test("updates for one IP are merged: ports joined and sorted, a name or MAC kept until a new one comes"):
    val nas = ip("10.0.0.2")
    val t = HostTable.empty
      .merge(HostInfo(nas, None, Some("aa:bb:cc:00:00:02"), Vector(443)))
      .merge(HostInfo(nas, None, None, Vector(8080, 22)))
      .merge(HostInfo(nas, Some("nas.lan"), None, Vector(22, 443)))
    assertEquals(t.rows, Vector(HostInfo(nas, Some("nas.lan"), Some("aa:bb:cc:00:00:02"), Vector(22, 443, 8080))))
    assertEquals(t.size, 1)
    assertEquals(
      HostTable.empty.merge(host("10.0.0.3", 80, 22, 80)).get(ip("10.0.0.3")).map(_.openPorts),
      Some(Vector(22, 80))
    )

  test("ports coming in out of order, 8 at a time, join all 65535 known ones sorted and without repeats, quickly"):
    val all = (1 to 65535).toVector
    // chunks of 8 ports, each pair of neighbouring chunks swapped, as concurrent probes report them
    val chunks = all.grouped(8).toVector.grouped(2).flatMap(_.reverse).toVector
    val start = System.nanoTime()
    val t = (chunks :+ Vector(1, 2, 65535)).foldLeft(HostTable.empty)((t, c) => t.merge(host("10.0.0.4", c*)))
    assertEquals(t.get(ip("10.0.0.4")).map(_.openPorts), Some(all))
    assert(System.nanoTime() - start < 10_000_000_000L, "a merge re-sorts all known ports")

  test("a merge without new ports, like a host's last message, keeps its ports vector itself"):
    val t = HostTable.empty.merge(host("10.0.0.4", 22, 80, 443))
    val ports = t.get(ip("10.0.0.4")).get.openPorts
    assert(t.merge(host("10.0.0.4", 443, 22, 80)).get(ip("10.0.0.4")).get.openPorts eq ports)
    assertEquals(
      t.merge(host("10.0.0.4", 80, 8080)).get(ip("10.0.0.4")).map(_.openPorts),
      Some(Vector(22, 80, 443, 8080))
    )

  test("withArp sets the MACs on the hosts and keeps them for hosts merged later, but adds no host"):
    val arp = Vector(
      ArpEntry(ip("10.0.0.2"), "aa:bb:cc:00:00:02", "eth0"),
      ArpEntry(ip("10.0.0.3"), "aa:bb:cc:00:00:03", "eth0")
    )
    val t = HostTable.of(Seq(host("10.0.0.2", 22))).withArp(arp)
    assertEquals(t.rows, Vector(HostInfo(ip("10.0.0.2"), None, Some("aa:bb:cc:00:00:02"), Vector(22))))
    val later = t.merge(host("10.0.0.3"))
    assertEquals(later.size, 2)
    assertEquals(later.get(ip("10.0.0.3")).flatMap(_.mac), Some("aa:bb:cc:00:00:03"))

  test("hosts are found by index and IP without building the rows, and the column widths follow the merges"):
    val t = HostTable.of(Seq(host("10.0.0.10"), host("10.0.0.9"), host("10.0.0.100")))
    assertEquals(
      (0 to 3).map(t.at(_).map(_.ip.format)),
      Vector(Some("10.0.0.9"), Some("10.0.0.10"), Some("10.0.0.100"), None)
    )
    assertEquals(t.at(-1), None)
    assertEquals(
      Vector("10.0.0.9", "10.0.0.100", "10.0.0.7").map(s => t.indexOf(ip(s))),
      Vector(Some(0), Some(2), None)
    )
    assertEquals(t.from(1).map(_.ip.format).toVector, Vector("10.0.0.10", "10.0.0.100"))
    assertEquals((t.ipWidth, t.hasMac, t.nameWidth), (10, false, 0))
    val named = t
      .merge(HostInfo(ip("10.0.0.9"), Some("printer.lan"), None, Vector.empty))
      .merge(HostInfo(ip("10.0.0.10"), Some("nas"), None, Vector.empty))
    assertEquals(named.nameWidth, 11)
    val renamed = named.merge(HostInfo(ip("10.0.0.9"), Some("pr"), None, Vector.empty))
    assertEquals(renamed.nameWidth, 3, "the longest name was replaced by a shorter one")
    val arp = Vector(ArpEntry(ip("10.0.0.50"), "aa:bb:cc:00:00:50", "eth0"))
    assertEquals(renamed.withArp(arp).hasMac, false, "an ARP entry without a host shows no MAC")
    assertEquals(renamed.withArp(arp).merge(host("10.0.0.50")).hasMac, true)
