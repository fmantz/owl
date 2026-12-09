// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import scala.collection.mutable

/** One row of the process list. `cpu` is in percent of one core, so a process busy on two cores shows 200;
  * `allowedCores` is the affinity list, e.g. `0-7`. `startTime` is when the process started, in jiffies after boot, so
  * a signal is not sent to a newer process that got the pid.
  */
final case class ProcRow(
    pid: Int,
    uid: Int,
    user: String,
    name: String,
    cmdline: String,
    state: Char,
    cpu: Double,
    rssBytes: Long,
    memPercent: Double,
    threads: Int,
    lastCore: Int,
    allowedCores: String,
    startTime: Long
):
  /** The command line, or `[name]` for a kernel thread. */
  def command: String = ProcParse.command(cmdline, name)

  /** The name and the command line in lower case, split by a NUL no search term contains; made once per row, on the
    * first search, so a keystroke in the search field does not lowercase every command line again.
    */
  lazy val searchText: String = (name + "\u0000" + cmdline).toLowerCase

/** The orders of the process list; both put the heaviest process first. */
enum SortKey:
  case Cpu, Mem

  /** The name shown in the status area, e.g. `CPU`. */
  def label: String = this match
    case Cpu => "CPU"
    case Mem => "MEM"

/** What a snapshot job works out from the sample `snapshot`, so the UI thread only filters the list: `rows` sorted by
  * `sort`, with the CPU figures and `usage` against the sample `before`.
  */
final case class ProcListing(
    snapshot: Snapshot,
    before: Option[Snapshot],
    sort: SortKey,
    rows: Vector[ProcRow],
    usage: CpuUsage
)

/** The process list, computed from two snapshots. */
object ProcCalc:
  /** The listing of `cur` against `before`, sorted by `key`; `pageSize` is the size of a memory page in bytes. With
    * `withSearchText`, for a search in progress, the search text of each row is made here too, as the rows are new on
    * each refresh.
    */
  def listing(
      before: Option[Snapshot],
      cur: Snapshot,
      pageSize: Long,
      key: SortKey,
      withSearchText: Boolean
  ): ProcListing =
    val usage =
      before.fold(CpuUsage(0.0, cur.cpu.cores.map(c => CoreUsage(c.core, 0.0))))(p => CpuCalc.coreUsage(p.cpu, cur.cpu))
    val rows = processes(before, cur, pageSize, cur.mem.memTotal, cur.cpu.cores.size)
    if withSearchText then rows.foreach(_.searchText)
    ProcListing(cur, before, key, sort(rows, key), usage)

  /** A row for every process of `cur`, in its order.
    *   - CPU% is htop's: the CPU time a process used since `prev` over the jiffies of one core in that time, which are
    *     the jiffies of all `ncpu` cores over `ncpu`. With no `prev`, it is 0 for every process. A process that isn't
    *     in `prev`, or whose pid now belongs to a newer process, started since then, so all its CPU time counts.
    *   - RSS is `rssPages * pageSize`; MEM% is its share of `totalMem`.
    *   - A user without a name in [[Snapshot.users]] shows as the uid.
    */
  def processes(prev: Option[Snapshot], cur: Snapshot, pageSize: Long, totalMem: Long, ncpu: Int): Vector[ProcRow] =
    val jiffies = prev.map(p => cur.cpu.all.total - p.cpu.all.total).filter(_ > 0)
    val before = prev.fold(Map.empty[Int, PidStat])(_.procs.map(p => p.pid -> p.stat).toMap)
    val cores = ncpu.max(1)
    val affinities = mutable.HashMap.empty[Set[Int], String] // most processes share one affinity
    cur.procs.map { p =>
      val st = p.stat
      val cpu = jiffies.fold(0.0) { total =>
        val used = before.get(st.pid).filter(_.startTime == st.startTime).fold(st.cpuTicks)(st.cpuTicks - _.cpuTicks)
        (used * 100.0 * cores / total).max(0.0).min(100.0 * cores)
      }
      val rss = st.rssPages * pageSize
      ProcRow(
        pid = st.pid,
        uid = p.status.uid,
        user = cur.users.getOrElse(p.status.uid, p.status.uid.toString),
        name = st.comm,
        cmdline = p.cmdline,
        state = st.state,
        cpu = cpu,
        rssBytes = rss,
        memPercent = if totalMem > 0 then rss * 100.0 / totalMem else 0.0,
        threads = st.numThreads,
        lastCore = st.processor,
        allowedCores = affinities.getOrElseUpdate(p.status.cpusAllowed, Affinity.format(p.status.cpusAllowed)),
        startTime = st.startTime
      )
    }

  /** `rows` with the heaviest first by `key`, CPU% or RSS; equal ones by pid. */
  def sort(rows: Vector[ProcRow], key: SortKey): Vector[ProcRow] = key match
    case SortKey.Cpu => rows.sortWith((a, b) => if a.cpu != b.cpu then a.cpu > b.cpu else a.pid < b.pid)
    case SortKey.Mem =>
      rows.sortWith((a, b) => if a.rssBytes != b.rssBytes then a.rssBytes > b.rssBytes else a.pid < b.pid)

  /** The rows of the processes of user `uid`. */
  def ownedBy(rows: Vector[ProcRow], uid: Int): Vector[ProcRow] = rows.filter(_.uid == uid)

  /** The rows whose name or command line contains `term`, ignoring case; all rows for an empty term. */
  def matching(rows: Vector[ProcRow], term: String): Vector[ProcRow] =
    val t = term.toLowerCase
    if t.isEmpty then rows else rows.filter(_.searchText.contains(t))

  /** The list as shown: only the processes of `owner` if given, matching `search`, in the order of `rows`. */
  def view(rows: Vector[ProcRow], owner: Option[Int], search: String): Vector[ProcRow] =
    matching(owner.fold(rows)(ownedBy(rows, _)), search)
