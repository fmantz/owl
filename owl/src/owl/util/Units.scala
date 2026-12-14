// Created by Claude Code
// Checked by Florian Mantz
package owl.util

/** Number formatting for the UI. It never uses the default Locale, so output is the same everywhere. Non-finite inputs
  * (NaN, infinities) format as 0.
  */
object Units:
  private val Suffixes = Vector("B", "KiB", "MiB", "GiB", "TiB")

  /** A size in binary units with one decimal, e.g. `512 B`, `1.0 KiB` or `412.3 MiB`. Bytes have no decimal, and sizes
    * beyond the TiB range stay in TiB. A value that would round up to 1024 of a unit moves to the next unit.
    */
  def bytes(n: Long): String = if n < 0 then "-" + scaled(-n.toDouble) else scaled(n.toDouble)

  /** A transfer rate in binary units per second, e.g. `1.2 MiB/s`; negative rates (counter resets) show as `0 B/s`. */
  def rate(bytesPerSec: Double): String = scaled(finite(bytesPerSec).max(0)) + "/s"

  /** `n` with a space between groups of three digits, e.g. `1 284` or `-12 000`. */
  def grouped(n: Long): String =
    val digits = n.toString.stripPrefix("-")
    val sb = java.lang.StringBuilder(digits.length + digits.length / 3 + 1)
    if n < 0 then sb.append('-')
    for i <- 0 until digits.length do
      if i > 0 && (digits.length - i) % 3 == 0 then sb.append(' ')
      sb.append(digits.charAt(i))
    sb.toString

  /** A percentage on the 0–100 scale, rounded half up to `decimals` places: `42%`, `12.5%`. */
  def percent(p: Double, decimals: Int = 0): String = decimal(p, decimals) + "%"

  /** `d` rounded half up (away from zero) to `decimals` places, with a `.` as decimal point: `decimal(2.25, 1)` is
    * `2.3`.
    */
  def decimal(d: Double, decimals: Int): String =
    val v = finite(d)
    val places = decimals.max(0)
    val n = Math.round(math.abs(v) * math.pow(10, places))
    val sign = if v < 0 && n != 0 then "-" else ""
    if places == 0 then s"$sign$n"
    else
      val digits = n.toString.reverse.padTo(places + 1, '0').reverse
      s"$sign${digits.dropRight(places)}.${digits.takeRight(places)}"

  private def finite(d: Double): Double = if d.isNaN || d.isInfinite then 0.0 else d

  /** Formats a non-negative byte count. */
  private def scaled(v: Double): String =
    if Math.round(v) < 1024 then s"${Math.round(v)} B"
    else
      var unit = 1
      var x = v / 1024
      while unit < Suffixes.size - 1 && Math.round(x * 10) >= 10240 do
        x /= 1024
        unit += 1
      s"${decimal(x, 1)} ${Suffixes(unit)}"
