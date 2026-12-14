// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import java.util.concurrent.atomic.AtomicInteger

import owl.processes.{
  CpuStat,
  MemInfo,
  PidStat,
  PidStatus,
  ProcInfo,
  ProcParse,
  ProcSource,
  Snapshot,
  ThreadInfo,
  ThreadPage
}

/** A [[ProcSource]] that returns `snapshots` one after the other and then the last one again; with none, every snapshot
  * fails. `threadsOf` holds the threads by pid; a pid missing from it has ended. The start times are those of the
  * latest snapshot taken, or of the first before any.
  */
final class FakeProcSource(snapshots: Vector[Snapshot], threadsOf: Map[Int, Vector[ThreadInfo]] = Map.empty)
    extends ProcSource:
  private val taken = AtomicInteger(0)

  /** The number of snapshots taken so far. */
  def calls: Int = taken.get

  def snapshot(): Either[String, Snapshot] =
    val i = taken.getAndIncrement()
    if snapshots.isEmpty then Left("cannot read /proc/stat: No such file or directory")
    else Right(snapshots(i.min(snapshots.size - 1)))

  def threads(pid: Int, first: Int, count: Int): Either[String, ThreadPage] =
    threadsOf
      .get(pid)
      .map { all =>
        val from = first.min(all.size - count).max(0)
        ThreadPage(all.size, from, all.slice(from, from + count))
      }
      .toRight(s"no process $pid")

  def startTime(pid: Int): Option[Long] =
    snapshots
      .lift((taken.get - 1).max(0).min(snapshots.size - 1))
      .flatMap(_.procs.find(_.pid == pid))
      .map(_.stat.startTime)

object FakeProcSource:
  /** `proc/stat_1` and `proc/stat_2`: four cores, 800 jiffies apart. */
  def cpu1: CpuStat = parsed(ProcParse.parseStat(Fixtures.read("proc/stat_1")))

  def cpu2: CpuStat = parsed(ProcParse.parseStat(Fixtures.read("proc/stat_2")))

  /** `proc/meminfo`: 8 192 000 kB of memory, 2 GiB of swap. */
  def mem: MemInfo = parsed(ProcParse.parseMeminfo(Fixtures.read("proc/meminfo")))

  /** A process with the given figures; the cmdline defaults to the name, the affinity to cores 0-3. */
  def proc(
      pid: Int,
      name: String,
      uid: Int = 1000,
      ticks: Long = 0L,
      rssPages: Long = 0L,
      threads: Int = 1,
      core: Int = 0,
      cmdline: Option[String] = None,
      startTime: Long = 100L
  ): ProcInfo =
    ProcInfo(
      PidStat(pid, name, 'S', ticks, 0L, threads, rssPages, core, startTime),
      PidStatus(uid, Set(0, 1, 2, 3)),
      cmdline.getOrElse(name)
    )

  private def parsed[A](result: Either[String, A]): A = result.fold(err => throw IllegalStateException(err), identity)
