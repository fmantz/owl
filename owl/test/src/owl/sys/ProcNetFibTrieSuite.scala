// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import owl.net.Ipv4
import owl.testkit.Fixtures

class ProcNetFibTrieSuite extends munit.FunSuite:
  private def ip(a: Int, b: Int, c: Int, d: Int): Ipv4 = Ipv4.of(a, b, c, d)

  private def localAddresses(text: String): Vector[Ipv4] = ProcNetFibTrie.localAddresses(text.linesIterator).toVector

  test("the local addresses are the leaves with a /32 host LOCAL entry, in table order"):
    assertEquals(
      localAddresses(Fixtures.read("proc/net_fib_trie")),
      Vector(ip(10, 10, 3, 7), ip(127, 0, 0, 1), ip(172, 17, 0, 1), ip(192, 168, 1, 10))
    )

  test("an address of both the Main and the Local table is listed once"):
    val table = "  |-- 10.0.0.5\n     /32 host LOCAL\n"
    assertEquals(localAddresses(s"Main:\n$table" + s"Local:\n$table"), Vector(ip(10, 0, 0, 5)))

  test("a leaf's later entries count too; networks, broadcasts and other hosts' routes are no local addresses"):
    val text =
      """Local:
        |  +-- 10.0.0.0/8 2 0 2
        |     |-- 10.0.0.0
        |        /8 host LOCAL
        |     |-- 10.0.0.1
        |        /24 link UNICAST
        |        /32 host LOCAL
        |     |-- 10.0.0.2
        |        /32 link UNICAST
        |     |-- 10.255.255.255
        |        /32 link BROADCAST
        |""".stripMargin
    assertEquals(localAddresses(text), Vector(ip(10, 0, 0, 1)))

  test("malformed lines are skipped, and an entry after one belongs to no leaf"):
    val text =
      """Local:
        |     |-- 10.0.0.300
        |        /32 host LOCAL
        |     |-- 10.0.0.7 extra
        |        /32 host LOCAL
        |     |-- 10.0.0.8
        |     garbage
        |        /32 host LOCAL
        |     |--
        |        /32 host LOCAL
        |     |-- 10.0.0.9
        |        /32 host LOCAL extra
        |        /32  host  LOCAL
        |""".stripMargin
    assertEquals(localAddresses(text), Vector(ip(10, 0, 0, 9)))
    assertEquals(localAddresses(""), Vector.empty)
    assertEquals(localAddresses("no trie here\n/32 host LOCAL\n"), Vector.empty)

  test("the lines are read only as far as the addresses are taken"):
    val all = Fixtures.read("proc/net_fib_trie").linesIterator.toVector
    var read = 0
    val lines = all.iterator.map { line => read += 1; line }
    assertEquals(ProcNetFibTrie.localAddresses(lines).find(_ == ip(172, 17, 0, 1)), Some(ip(172, 17, 0, 1)))
    assert(read < all.indexWhere(_.contains("192.168.1.10")), read)
