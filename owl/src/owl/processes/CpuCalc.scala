// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

/** How busy core `core` was over the last interval, in percent. */
final case class CoreUsage(core: Int, percent: Double)

/** How busy all cores together (`total`) and each core were over the last interval, in percent. */
final case class CpuUsage(total: Double, cores: Vector[CoreUsage])

/** The CPU meters, from two samples of `/proc/stat`. */
object CpuCalc:
  /** The share of the jiffies between `prev` and `cur` that went to work (see [[CpuTimes.busy]]), 0 to 100. With no
    * jiffies in between, e.g. for the same sample twice, it is 0.
    */
  def busyPercent(prev: CpuTimes, cur: CpuTimes): Double =
    val total = cur.total - prev.total
    if total <= 0 then 0.0 else ((cur.busy - prev.busy) * 100.0 / total).max(0.0).min(100.0)

  /** The usage of all cores together and of each core of `cur`, in its order. A core missing from `prev`, because it
    * just came online, shows 0.
    */
  def coreUsage(prev: CpuStat, cur: CpuStat): CpuUsage =
    val before = prev.cores.map(c => c.core -> c.times).toMap
    val cores = cur.cores.map(c => CoreUsage(c.core, before.get(c.core).fold(0.0)(busyPercent(_, c.times))))
    CpuUsage(busyPercent(prev.all, cur.all), cores)
