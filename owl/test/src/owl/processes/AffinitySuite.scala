// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

class AffinitySuite extends munit.FunSuite:
  test("parseList reads cores and inclusive ranges"):
    assertEquals(Affinity.parseList("0-3,8"), Right(Set(0, 1, 2, 3, 8)))
    assertEquals(Affinity.parseList("5"), Right(Set(5)))
    assertEquals(Affinity.parseList(" 0-1 , 4-4 \n"), Right(Set(0, 1, 4)))
    assertEquals(Affinity.parseList(""), Right(Set.empty[Int]))

  test("parseList rejects what isn't a core list"):
    for bad <- List("x", "3-1", "1-", "-1", "1,,2", "0-2-4", "+3", "1-99999") do
      assertEquals(Affinity.parseList(bad), Left(s"bad core list: $bad"), bad)

  test("format compresses runs into ranges"):
    assertEquals(Affinity.format((0 to 7).toSet), "0-7")
    assertEquals(Affinity.format(Set(0, 2, 4, 5, 6)), "0,2,4-6")
    assertEquals(Affinity.format(Set(6, 0, 1)), "0-1,6")
    assertEquals(Affinity.format(Set(3)), "3")
    assertEquals(Affinity.format(Set.empty), "")

  test("format and parseList round-trip"):
    for list <- List("0-7", "0,2,4-6", "0-1,6", "3", "0-3,8,10-63", "") do
      assertEquals(Affinity.parseList(list).map(Affinity.format), Right(list), list)
    for cores <- List(Set(0), Set(1, 3, 5, 7), (0 to 127).toSet, Set(0, 1, 2, 64, 65, 200)) do
      assertEquals(Affinity.parseList(Affinity.format(cores)), Right(cores))

  test("fromMask reads bit i of byte j as core 8j + i"):
    assertEquals(Affinity.fromMask(Array[Byte](0x0f)), Set(0, 1, 2, 3))
    assertEquals(Affinity.fromMask(Array[Byte](0x05, 0x00, 0x80.toByte)), Set(0, 2, 23))
    assertEquals(Affinity.fromMask(Array.fill[Byte](2)(-1)), (0 to 15).toSet)
    assertEquals(Affinity.fromMask(Array.fill[Byte](128)(0)), Set.empty[Int])
    assertEquals(Affinity.format(Affinity.fromMask(Array[Byte](0x2f))), "0-3,5")

  test("cachedFromMask gives the same set for equal masks and tells other masks apart"):
    val cores = Affinity.cachedFromMask(Array[Byte](0x35, 0x01))
    assertEquals(cores, Set(0, 2, 4, 5, 8))
    assert(Affinity.cachedFromMask(Array[Byte](0x35, 0x01)) eq cores, "equal bytes in another array are known")
    assertEquals(Affinity.cachedFromMask(Array[Byte](0x35, 0x02)), Set(0, 2, 4, 5, 9))
    for i <- 0 until 200 do
      val mask = Array[Byte](i.toByte, 0x40, 0x00)
      assertEquals(Affinity.cachedFromMask(mask), Affinity.fromMask(mask))
