// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import java.nio.charset.StandardCharsets

/** The jiffies one core, or all of them together, spent in each state since boot, from a `cpu` line of `/proc/stat`. */
final case class CpuTimes(
    user: Long,
    nice: Long,
    system: Long,
    idle: Long,
    iowait: Long,
    irq: Long,
    softirq: Long,
    steal: Long
):
  /** All jiffies. Guest time is part of user and nice already, so it isn't added again. */
  def total: Long = user + nice + system + idle + iowait + irq + softirq + steal

  /** The jiffies of real work: everything but idle and iowait. */
  def busy: Long = total - idle - iowait

/** The times of core `core`, from its `cpuN` line. */
final case class CoreTimes(core: Int, times: CpuTimes)

/** `/proc/stat`: the times of all cores together (the `cpu` line) and of each online core, in the kernel's order. */
final case class CpuStat(all: CpuTimes, cores: Vector[CoreTimes])

/** The memory figures of `/proc/meminfo`, in bytes. */
final case class MemInfo(memTotal: Long, memAvailable: Long, swapTotal: Long, swapFree: Long):
  /** The memory in use: what isn't available to new programs. */
  def memUsed: Long = (memTotal - memAvailable).max(0L)

  def swapUsed: Long = (swapTotal - swapFree).max(0L)

/** The fields of `/proc/<pid>/stat` owl needs. The times are in jiffies; `processor` is the core the process last ran
  * on; `startTime` is when it started, in jiffies after boot, so a reused pid can be told apart.
  */
final case class PidStat(
    pid: Int,
    comm: String,
    state: Char,
    utime: Long,
    stime: Long,
    numThreads: Int,
    rssPages: Long,
    processor: Int,
    startTime: Long = 0L
):
  /** The CPU time used so far, user and system. */
  def cpuTicks: Long = utime + stime

/** The fields of `/proc/<pid>/status` owl needs: the real uid and the cores the process may run on. */
final case class PidStatus(uid: Int, cpusAllowed: Set[Int])

/** Parsers of the `/proc` files of the Processes feature. They never throw. */
object ProcParse:
  /** The `cpu` and `cpuN` lines of `/proc/stat`. Columns that an old kernel lacks count as 0. */
  def parseStat(text: String): Either[String, CpuStat] =
    val parsed = text.linesIterator.map(_.trim).filter(_.startsWith("cpu")).map(cpuLine).toVector
    parsed.collectFirst { case Left(err) => err } match
      case Some(err) => Left(err)
      case None      =>
        val lines = parsed.collect { case Right(line) => line }
        val cores = lines.collect { case (Some(core), times) => CoreTimes(core, times) }
        lines.collectFirst { case (None, all) => CpuStat(all, cores) }.toRight("no cpu line in /proc/stat")

  /** A `cpu` line (None) or the line of core N (`cpuN`, Some(N)). */
  private def cpuLine(line: String): Either[String, (Option[Int], CpuTimes)] =
    val fields = line.split("\\s+").toVector
    val core = fields.head.drop(3) match
      case ""     => Some(None)
      case number => number.toIntOption.filter(_ >= 0).map(Some(_))
    val times =
      val numbers = fields.tail.take(8).map(_.toLongOption.filter(_ >= 0))
      if numbers.size < 4 || numbers.contains(None) then None
      else
        val n = numbers.flatten.padTo(8, 0L)
        Some(CpuTimes(n(0), n(1), n(2), n(3), n(4), n(5), n(6), n(7)))
    core.zip(times).toRight(s"bad cpu line: $line")

  /** The memory and swap figures of `/proc/meminfo`. A kernel older than 3.14 has no `MemAvailable`; then it is
    * estimated as `MemFree + Buffers + Cached`.
    */
  def parseMeminfo(text: String): Either[String, MemInfo] =
    val kb = text.linesIterator.flatMap { line =>
      line.split(":", 2) match
        case Array(key, value) => value.trim.split("\\s+").headOption.flatMap(_.toLongOption).map(key.trim -> _)
        case _                 => None
    }.toMap
    def bytes(key: String) = kb.get(key).map(_ * 1024L)
    val available = bytes("MemAvailable").orElse(
      for
        free <- bytes("MemFree")
        buffers = bytes("Buffers").getOrElse(0L)
        cached = bytes("Cached").getOrElse(0L)
      yield free + buffers + cached
    )
    for
      total <- bytes("MemTotal").toRight("no MemTotal in /proc/meminfo")
      avail <- available.toRight("no MemAvailable or MemFree in /proc/meminfo")
    yield MemInfo(total, avail, bytes("SwapTotal").getOrElse(0L), bytes("SwapFree").getOrElse(0L))

  /** A `/proc/<pid>/stat` (or `task/<tid>/stat`) line. The name in parentheses may hold spaces and parentheses itself,
    * e.g. `(tmux: server)` or `(a) b)`, so the fields after it are split after the LAST `)`.
    */
  def parsePidStat(text: String): Either[String, PidStat] =
    val line = text.trim
    val open = line.indexOf('(')
    val close = line.lastIndexOf(')')
    if open < 0 || close < open then Left(s"no (name) in stat line: ${line.take(60)}")
    else
      val rest = statFields(line, close + 1)
      def long(i: Int) = Option(rest(i)).flatMap(_.toLongOption)
      def int(i: Int) = Option(rest(i)).flatMap(_.toIntOption)
      val stat =
        for
          pid <- line.substring(0, open).trim.toIntOption
          state <- Option(rest(StatState)).filter(_.length == 1).map(_.head)
          utime <- long(StatUtime)
          stime <- long(StatStime)
          threads <- int(StatThreads)
          start <- long(StatStart)
          rss <- long(StatRss)
          processor <- int(StatProcessor)
        yield PidStat(pid, line.substring(open + 1, close), state, utime, stime, threads, rss, processor, start)
      stat.toRight(s"bad stat line: ${line.take(60)}")

  // field n of proc(5) is number n - 3 after the name, as the pid and the name are fields 1 and 2
  private val StatState = 0
  private val StatUtime = 11
  private val StatStime = 12
  private val StatThreads = 17
  private val StatStart = 19
  private val StatRss = 21
  private val StatProcessor = 36

  /** The fields of a stat line that [[parsePidStat]] needs, by their number after the name at `from`; null where the
    * line ends early. Scanned by hand and without cutting out the others, as this runs for every process and thread.
    */
  private def statFields(line: String, from: Int): Array[String] =
    val fields = new Array[String](StatProcessor + 1)
    var i = from
    var n = 0
    while i < line.length && n < fields.length do
      while i < line.length && line.charAt(i) <= ' ' do i += 1
      val start = i
      while i < line.length && line.charAt(i) > ' ' do i += 1
      if i > start then
        n match
          case StatState | StatUtime | StatStime | StatThreads | StatStart | StatRss | StatProcessor =>
            fields(n) = line.substring(start, i)
          case _ => ()
        n += 1
    fields

  /** The real uid (the first number of `Uid:`) and the `Cpus_allowed_list` of `/proc/<pid>/status`. */
  def parseStatus(text: String): Either[String, PidStatus] = parseUid(text).map(PidStatus(_, parseCpusAllowed(text)))

  /** The real uid of `/proc/<pid>/status`: the first number of `Uid:`. */
  def parseUid(text: String): Either[String, Int] =
    statusValue(text, "Uid")
      .flatMap { value =>
        val end = value.indexWhere(_ <= ' ')
        (if end < 0 then value else value.substring(0, end)).toIntOption
      }
      .toRight("no Uid in status")

  /** The `Cpus_allowed_list` of `/proc/<pid>/status`. A missing or malformed list gives no cores, as the uid alone is
    * still worth showing.
    */
  def parseCpusAllowed(text: String): Set[Int] =
    statusValue(text, "Cpus_allowed_list").flatMap(Affinity.parseList(_).toOption).getOrElse(Set.empty)

  /** The value of the line `key:` of a status file, found without splitting the others, as this runs for every process.
    * The kernel escapes newlines in the name, so a process can't fake a line.
    */
  private def statusValue(text: String, key: String): Option[String] =
    val field = key + ":"
    val at = if text.startsWith(field) then 0 else text.indexOf("\n" + field)
    Option.when(at >= 0) {
      val start = text.indexOf(':', at) + 1
      val end = text.indexOf('\n', start)
      (if end < 0 then text.substring(start) else text.substring(start, end)).trim
    }

  /** The arguments of `/proc/<pid>/cmdline`, which are separated by NUL, joined with spaces. Empty for a kernel thread
    * or a zombie; see [[command]].
    */
  def parseCmdline(text: String): String =
    text.substring(0, text.lastIndexWhere(_ != '\u0000') + 1).replace('\u0000', ' ')

  /** [[parseCmdline]] of the raw bytes, read as UTF-8. */
  def parseCmdline(bytes: Array[Byte]): String = parseCmdline(String(bytes, StandardCharsets.UTF_8))

  /** The command line to show: `cmdline`, or `[comm]` if it is empty, as for a kernel thread. */
  def command(cmdline: String, comm: String): String = if cmdline.isEmpty then s"[$comm]" else cmdline

  /** The user names of `/etc/passwd` by uid. Comments and malformed lines are skipped; for a uid listed twice the first
    * name wins, as with `getpwuid(3)`.
    */
  def parsePasswd(text: String): Map[Int, String] =
    text.linesIterator
      .filterNot(_.startsWith("#"))
      .flatMap { line =>
        line.split(":", -1) match
          case fields if fields.length >= 3 && fields(0).nonEmpty => fields(2).toIntOption.map(_ -> fields(0))
          case _                                                  => None
      }
      .toVector
      .reverse
      .toMap
