// Created by Claude Code
// Checked by Florian Mantz
package owl.util

class DateTimeSuite extends munit.FunSuite:
  test("the formatters pad every field with zeros"):
    val dt = DateTime(987, 1, 9, 0, 5, 7)
    assertEquals(dt.date, "0987-01-09")
    assertEquals(dt.time, "00:05:07")
    assertEquals(dt.stamp, "0987-01-09 00:05:07")
    assertEquals(dt.fileStamp, "0987-01-09_00-05-07")

  test("two-digit fields stay as they are"):
    val dt = DateTime(2026, 11, 22, 23, 59, 58)
    assertEquals(dt.stamp, "2026-11-22 23:59:58")
    assertEquals(dt.fileStamp, "2026-11-22_23-59-58")
