// Created by Claude Code
// Checked by Florian Mantz
package owl.util

/** A calendar date and time of day to the second, e.g. in the local time zone. `month` and `day` start at 1. */
final case class DateTime(year: Int, month: Int, day: Int, hour: Int, minute: Int, second: Int):
  import DateTime.pad

  /** The date, e.g. `2026-11-02`. */
  def date: String = s"${pad(year, 4)}-${pad(month)}-${pad(day)}"

  /** The time of day, e.g. `10:15:30`. */
  def time: String = s"${pad(hour)}:${pad(minute)}:${pad(second)}"

  /** The date and time, e.g. `2026-11-02 10:15:30`. */
  def stamp: String = s"$date $time"

  /** The date and time for a file name, without colons: `2026-11-02_10-15-30`. */
  def fileStamp: String = s"${date}_${pad(hour)}-${pad(minute)}-${pad(second)}"

object DateTime:
  /** `n` with leading zeros to `digits` digits; it does not use the default Locale. */
  private def pad(n: Int, digits: Int = 2): String = n.toString.reverse.padTo(digits, '0').reverse
