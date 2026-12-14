// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import owl.net.Ipv4
import owl.testkit.Fixtures

class ProcNetArpSuite extends munit.FunSuite:
  test("parses the complete entries in table order, with lower-case MACs"):
    assertEquals(
      ProcNetArp.parse(Fixtures.read("proc/net_arp")),
      Vector(
        ArpEntry(Ipv4.of(192, 168, 1, 1), "50:e6:36:28:49:a0", "eth0"),
        ArpEntry(Ipv4.of(192, 168, 1, 23), "d0:cd:bf:24:92:2b", "eth0"),
        ArpEntry(Ipv4.of(172, 17, 0, 2), "02:42:ac:11:00:02", "docker0"),
        ArpEntry(Ipv4.of(192, 168, 1, 200), "90:1b:0e:de:49:7f", "eth0")
      )
    )

  test("skips incomplete entries: flags 0x0 or an all-zero MAC"):
    val ips = ProcNetArp.parse(Fixtures.read("proc/net_arp")).map(_.ip.format)
    for skipped <- List("192.168.1.99", "192.168.1.150", "192.168.1.7") do assert(!ips.contains(skipped), skipped)

  test("parseCache gives the complete entries and the IPs of the entries with flags 0x0 as unresolved"):
    val cache = ProcNetArp.parseCache(Fixtures.read("proc/net_arp"))
    assertEquals(cache.entries, ProcNetArp.parse(Fixtures.read("proc/net_arp")))
    assertEquals(cache.unresolved, Set(Ipv4.of(192, 168, 1, 99), Ipv4.of(192, 168, 1, 150)))

  test("the header alone, blank and malformed lines give no entries"):
    val header = "IP address       HW type     Flags       HW address            Mask     Device\n"
    assertEquals(ProcNetArp.parse(header), Vector.empty)
    assertEquals(ProcNetArp.parse(""), Vector.empty)
    val text = header + "\n" + "not an entry\n" + "10.0.0.300 0x1 0x2 aa:bb:cc:dd:ee:ff * eth0\n" +
      "10.0.0.5 0x1 0xZZ aa:bb:cc:dd:ee:ff * eth0\n" + "10.0.0.6 0x1 0x2 aa:bb:cc:dd:ee:ff *\n" +
      "10.0.0.7 0x1 0x2 AA:BB:CC:DD:EE:FF * wlan0\n"
    assertEquals(ProcNetArp.parse(text), Vector(ArpEntry(Ipv4.of(10, 0, 0, 7), "aa:bb:cc:dd:ee:ff", "wlan0")))
