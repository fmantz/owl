// Created by Claude Code
// Checked by Florian Mantz
package owl.util

class UnitsSuite extends munit.FunSuite:
  private val KiB = 1024L
  private val MiB = KiB * 1024
  private val GiB = MiB * 1024
  private val TiB = GiB * 1024

  test("bytes below 1 KiB have no decimal"):
    assertEquals(Units.bytes(0), "0 B")
    assertEquals(Units.bytes(1), "1 B")
    assertEquals(Units.bytes(512), "512 B")
    assertEquals(Units.bytes(1023), "1023 B")

  test("each binary unit starts at 1024 of the one before"):
    assertEquals(Units.bytes(KiB), "1.0 KiB")
    assertEquals(Units.bytes(MiB), "1.0 MiB")
    assertEquals(Units.bytes(GiB), "1.0 GiB")
    assertEquals(Units.bytes(TiB), "1.0 TiB")

  test("one decimal, rounded half up"):
    assertEquals(Units.bytes(1536), "1.5 KiB")
    assertEquals(Units.bytes(1075), "1.0 KiB") // 1.0498
    assertEquals(Units.bytes(1076), "1.1 KiB") // 1.0508
    assertEquals(Units.bytes(432328704), "412.3 MiB")
    assertEquals(Units.bytes(10 * GiB + 512 * MiB), "10.5 GiB")

  test("a value that rounds to 1024 moves to the next unit"):
    assertEquals(Units.bytes(MiB - 1), "1.0 MiB")
    assertEquals(Units.bytes(GiB - 1), "1.0 GiB")
    assertEquals(Units.bytes(1023 * KiB + 900), "1023.9 KiB")
    assertEquals(Units.bytes(1023 * KiB + 1000), "1.0 MiB")

  test("TiB is the largest unit"):
    assertEquals(Units.bytes(2048 * TiB), "2048.0 TiB")
    assertEquals(Units.bytes(Long.MaxValue), "8388608.0 TiB")

  test("negative sizes keep their sign"):
    assertEquals(Units.bytes(-512), "-512 B")
    assertEquals(Units.bytes(-1536), "-1.5 KiB")
    assert(Units.bytes(Long.MinValue).startsWith("-"))

  test("rates are sizes per second"):
    assertEquals(Units.rate(0), "0 B/s")
    assertEquals(Units.rate(512.4), "512 B/s")
    assertEquals(Units.rate(1023.6), "1.0 KiB/s")
    assertEquals(Units.rate(1.2 * MiB), "1.2 MiB/s")
    assertEquals(Units.rate(-5), "0 B/s")
    assertEquals(Units.rate(Double.NaN), "0 B/s")
    assertEquals(Units.rate(Double.PositiveInfinity), "0 B/s")

  test("grouping uses a space every three digits"):
    assertEquals(Units.grouped(0), "0")
    assertEquals(Units.grouped(999), "999")
    assertEquals(Units.grouped(1000), "1 000")
    assertEquals(Units.grouped(1284), "1 284")
    assertEquals(Units.grouped(65535), "65 535")
    assertEquals(Units.grouped(1234567), "1 234 567")
    assertEquals(Units.grouped(-12000), "-12 000")
    assertEquals(Units.grouped(-999), "-999")
    assertEquals(Units.grouped(Long.MinValue), "-9 223 372 036 854 775 808")

  test("percentages round half up"):
    assertEquals(Units.percent(0), "0%")
    assertEquals(Units.percent(42), "42%")
    assertEquals(Units.percent(41.5), "42%")
    assertEquals(Units.percent(41.49), "41%")
    assertEquals(Units.percent(100), "100%")
    assertEquals(Units.percent(12.5, 1), "12.5%")
    assertEquals(Units.percent(3, 1), "3.0%")
    assertEquals(Units.percent(Double.NaN), "0%")

  test("decimal places are padded and the sign kept"):
    assertEquals(Units.decimal(2.25, 1), "2.3")
    assertEquals(Units.decimal(0.05, 2), "0.05")
    assertEquals(Units.decimal(0.004, 2), "0.00")
    assertEquals(Units.decimal(-1.25, 1), "-1.3")
    assertEquals(Units.decimal(-0.01, 1), "0.0")
    assertEquals(Units.decimal(7.6, 0), "8")
    assertEquals(Units.decimal(7.6, -1), "8")
