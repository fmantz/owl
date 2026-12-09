// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import java.nio.file.{AccessDeniedException, FileSystemException, NoSuchFileException}
import java.util.concurrent.{
  Callable,
  ExecutorService,
  LinkedBlockingQueue,
  ThreadFactory,
  ThreadPoolExecutor,
  TimeUnit,
  TimeoutException
}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}

import scala.collection.mutable
import scala.util.control.NonFatal

import owl.sys.Posix

/** One process as read from `/proc/<pid>`: its stat, its status and its command line, empty for a kernel thread. */
final case class ProcInfo(stat: PidStat, status: PidStatus, cmdline: String):
  def pid: Int = stat.pid

/** One sample of the system: the CPU times, the memory figures, every process that could be read, and the user names by
  * uid.
  */
final case class Snapshot(cpu: CpuStat, mem: MemInfo, procs: Vector[ProcInfo], users: Map[Int, String] = Map.empty)

/** A thread of a process and the core it runs on, or last ran on. */
final case class ThreadInfo(tid: Int, name: String, core: Int)

/** The rows `first` until `first + rows.size` of the `total` threads of a process, which are ordered by tid. */
final case class ThreadPage(total: Int, first: Int, rows: Vector[ThreadInfo])

/** The process tables as the Processes feature reads them. Nothing here throws. */
trait ProcSource:
  /** A sample of the CPU times, memory and processes. A process that ends while it is read is left out; only an
    * unreadable `/proc/stat` or `/proc/meminfo` gives a Left.
    */
  def snapshot(): Either[String, Snapshot]

  /** Up to `count` threads of process `pid` from the `first` by tid, or from as far before it as still fills `count` if
    * there are fewer now, or a Left if the process is gone. Only these are looked at, and a process can have thousands.
    */
  def threads(pid: Int, first: Int, count: Int): Either[String, ThreadPage]

  /** When process `pid` started, in jiffies after boot, or None if there is no such process. */
  def startTime(pid: Int): Option[Long]

/** The real tables under `root`, normally `/proc`, with the user names of `passwd`. The cores a process may run on come
  * from `affinity`, `sched_getaffinity(2)` by default, and from `Cpus_allowed_list` where that gives None. With a
  * `root` other than `/proc`, pass an `affinity` that knows its pids, e.g. `_ => None`. A command line that takes
  * longer than `cmdlineTimeout` ms to read is given up on for now.
  */
final class ProcFsSource(
    root: os.Path = os.root / "proc",
    passwd: os.Path = os.root / "etc" / "passwd",
    affinity: Int => Option[Set[Int]] = pid => Posix.affinityMask(pid).map(Affinity.cachedFromMask),
    cmdlineTimeout: Long = 500L
) extends ProcSource:
  import ProcFsSource.{NoMtime, bytes, guard, listInts, newReader, text}

  /** The latest names read from `passwd` and its mtime then, or [[NoMtime]] if it couldn't be read. */
  @volatile private var knownUsers = (NoMtime, Map.empty[Int, String])

  /** The processes of the latest snapshot, for the command line of one that doesn't answer. */
  @volatile private var known = Vector.empty[ProcInfo]

  /** The thread the command lines are read on; replaced when a read is given up on. */
  @volatile private var reader = newReader()

  /** The pids whose command line is still being read by a read that was given up on; guarded by itself. */
  private val stuck = mutable.HashSet.empty[Int]

  def snapshot(): Either[String, Snapshot] =
    for
      cpu <- text(root / "stat").flatMap(ProcParse.parseStat)
      mem <- text(root / "meminfo").flatMap(ProcParse.parseMeminfo)
      pids <- listInts(root)
    yield
      val procs = pids.flatMap(process)
      known = procs
      Snapshot(cpu, mem, procs, users())

  def threads(pid: Int, first: Int, count: Int): Either[String, ThreadPage] =
    val dir = root / pid.toString / "task"
    listInts(dir).left
      .map(_ => s"no process $pid")
      .map { tids =>
        val from = first.min(tids.size - count).max(0)
        // a thread that ended while it was read is left out, and the next one takes its row
        val rows = tids.iterator
          .drop(from)
          .flatMap { tid =>
            text(dir / tid.toString / "stat")
              .flatMap(ProcParse.parsePidStat)
              .toOption
              .map(s => ThreadInfo(s.pid, s.comm, s.processor))
          }
          .take(count)
          .toVector
        ThreadPage(if rows.size < count then from + rows.size else tids.size, from, rows)
      }

  def startTime(pid: Int): Option[Long] =
    text(root / pid.toString / "stat").flatMap(ProcParse.parsePidStat).toOption.map(_.startTime)

  /** Process `pid`, or None if it ended while it was read. */
  private def process(pid: Int): Option[ProcInfo] =
    val dir = root / pid.toString
    val info =
      for
        stat <- text(dir / "stat").flatMap(ProcParse.parsePidStat)
        status <- text(dir / "status")
        uid <- ProcParse.parseUid(status)
        cmdline <- cmdline(pid, dir / "cmdline")
      yield
        val allowed = affinity(pid).filter(_.nonEmpty).getOrElse(ProcParse.parseCpusAllowed(status))
        ProcInfo(stat, PidStatus(uid, allowed), cmdline)
    info.toOption

  /** The command line of process `pid` at `path`. Reading it waits for the process's memory map lock, which a process
    * stuck in the kernel, e.g. on a dead NFS mount, can hold for good; so it is read on the `reader` thread, and if
    * that takes longer than `cmdlineTimeout` ms the process keeps its command line of the last snapshot, the reader is
    * left to the read and replaced, and the process isn't read again until that read returns.
    */
  private def cmdline(pid: Int, path: os.Path): Either[String, String] =
    def previous: Either[String, String] = Right(known.find(_.pid == pid).fold("")(_.cmdline))
    if stuck.synchronized(stuck.contains(pid)) then previous
    else
      // whoever sets `claimed` first decides: the read, that it returned in time, or the timeout, that it didn't
      val claimed = AtomicBoolean(false)
      val read: Callable[Either[String, String]] = () =>
        try bytes(path).map(ProcParse.parseCmdline)
        finally if !claimed.compareAndSet(false, true) then stuck.synchronized(stuck -= pid)
      val pending = reader.submit(read)
      try pending.get(cmdlineTimeout, TimeUnit.MILLISECONDS)
      catch
        case _: TimeoutException =>
          stuck.synchronized(stuck += pid)
          if !claimed.compareAndSet(false, true) then
            stuck.synchronized(stuck -= pid)
            pending.get()
          else
            reader.shutdown()
            reader = newReader()
            previous

  /** The user names of `passwd`, parsed again only after its mtime changed. */
  private def users(): Map[Int, String] =
    val mtime = guard(passwd)(os.mtime(passwd)).getOrElse(NoMtime)
    val (seen, names) = knownUsers
    if mtime == seen then names
    else
      val read = text(passwd).map(ProcParse.parsePasswd)
      val fresh = read.getOrElse(Map.empty[Int, String])
      knownUsers = (if read.isRight then mtime else NoMtime, fresh)
      fresh

object ProcFsSource:
  /** Stands for the mtime of a `passwd` that couldn't be read. */
  private val NoMtime = Long.MinValue

  /** The text of the file at `path`, or a Left such as `cannot read /proc/stat: Permission denied`. */
  private def text(path: os.Path): Either[String, String] = guard(path)(os.read(path))

  /** A thread to read command lines on, started on the first read and ended after some idle time. */
  private def newReader(): ExecutorService =
    val pool = ThreadPoolExecutor(1, 1, 10L, TimeUnit.SECONDS, LinkedBlockingQueue[Runnable](), ReaderThreads)
    pool.allowCoreThreadTimeOut(true)
    pool

  private object ReaderThreads extends ThreadFactory:
    private val count = AtomicInteger(0)

    def newThread(r: Runnable): Thread =
      val t = Thread(r, s"owl-cmdline-${count.incrementAndGet()}")
      t.setDaemon(true)
      t

  private def bytes(path: os.Path): Either[String, Array[Byte]] = guard(path)(os.read.bytes(path))

  /** The numeric names in the directory `dir`, ascending: the pids of `/proc` or the tids of a `task` directory. */
  private def listInts(dir: os.Path): Either[String, Vector[Int]] =
    guard(dir)(
      os.list(dir, sort = false).map(_.last).filter(_.forall(_.isDigit)).flatMap(_.toIntOption).sorted.toVector
    )

  private def guard[A](path: os.Path)(read: => A): Either[String, A] =
    try Right(read)
    catch case NonFatal(e) => Left(s"cannot read $path: ${reason(e)}")

  private def reason(e: Throwable): String = e match
    case _: NoSuchFileException                             => "No such file or directory"
    case _: AccessDeniedException                           => "Permission denied"
    case e: FileSystemException if e.getReason != null      => e.getReason
    case e if e.getMessage != null && e.getMessage.nonEmpty => e.getMessage
    case e                                                  => e.toString
