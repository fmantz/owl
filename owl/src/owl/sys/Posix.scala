// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import scala.scalanative.libc
import scala.scalanative.posix.{dirent, errno, fcntl, netdb, poll, signal, time, unistd}
import scala.scalanative.posix.arpa.inet
import scala.scalanative.posix.netdbOps.addrinfoOps
import scala.scalanative.posix.netinet.in
import scala.scalanative.posix.netinet.inOps.sockaddr_inOps
import scala.scalanative.posix.pollOps.pollOps
import scala.scalanative.posix.sys.{socket, stat, statvfs}
import scala.scalanative.posix.sys.statOps.statOps
import scala.scalanative.posix.timeOps.tmOps
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import owl.app.WallClock
import owl.util.DateTime

/** Thin wrappers over the POSIX functions owl needs; Scala Native has no `java.time` and no signal API. */
object Posix:
  /** The window-change signal on Linux; posixlib has no constant for it. */
  val SIGWINCH = 28

  private lazy val zoneLoaded: Unit = time.tzset()

  /** The current time, with the hour and minute in the local time zone (UTC if that fails). */
  def localNow(): WallClock =
    val millis = System.currentTimeMillis()
    val now = localDateTime(millis)
    WallClock(millis, now.hour, now.minute)

  /** The calendar date and time of `millis` (since the epoch) in the local time zone, or in UTC if that fails. */
  def localDateTime(millis: Long): DateTime =
    zoneLoaded
    val seconds = stackalloc[time.time_t]()
    !seconds = Math.floorDiv(millis, 1000L).toSize
    val tm = stackalloc[time.tm]()
    if time.localtime_r(seconds, tm) == null then time.gmtime_r(seconds, tm)
    DateTime(tm.tm_year + 1900, tm.tm_mon + 1, tm.tm_mday, tm.tm_hour, tm.tm_min, tm.tm_sec)

  /** True if the file descriptor `fd` is a terminal. */
  def isTerminal(fd: Int): Boolean = unistd.isatty(fd) == 1

  /** True if the process runs with effective uid 0, so file permissions don't restrict it. */
  def isRoot: Boolean = unistd.geteuid().toInt == 0

  /** The real user id of this process. */
  def getuid(): Int = unistd.getuid().toInt

  /** The process id of owl itself. */
  def getpid(): Int = unistd.getpid().toInt

  /** The polite termination signal, 15 on Linux. */
  def SIGTERM: Int = libc.signal.SIGTERM

  /** The signal for a write to a closed pipe or socket, 13 on Linux. */
  def SIGPIPE: Int = signal.SIGPIPE

  /** The signal that can't be caught, 9 on Linux. */
  def SIGKILL: Int = signal.SIGKILL

  // the same on every Linux architecture; posixlib has no constants for them
  private val SYS_pidfd_send_signal: CLong = 424.toSize
  private val SYS_pidfd_open: CLong = 434.toSize

  /** Sends the signal `sig` to the process `pid` if `same()`, the check that `pid` is still the intended process,
    * holds; else fails with `the process has ended`. The process is pinned with a pidfd before `same()` runs, so a pid
    * reused after the check can't get the signal; before Linux 5.3, or if the pidfd can't be opened, the signal goes to
    * the pid number right after the check. Fails with `permission denied` for another user's process, `no such process`
    * if it is gone, else with the system's error text. A `pid` below 1 is refused, as `kill(2)` would signal a whole
    * process group, or every process, with it.
    */
  def kill(pid: Int, sig: Int, same: () => Boolean = () => true): Either[String, Unit] =
    def failed(): Either[String, Unit] =
      val err = libc.errno.errno
      if err == errno.EPERM then Left("permission denied")
      else if err == errno.ESRCH then Left("no such process")
      else
        val text = errorText(err)
        Left(text.take(1).toLowerCase + text.drop(1))
    if pid < 1 then Left(s"invalid process id $pid")
    else
      val fd = LinuxC.syscall(SYS_pidfd_open, pid.toLong, 0L).toInt
      if fd < 0 then
        if !same() then Left("the process has ended")
        else if signal.kill(pid, sig) == 0 then Right(())
        else failed()
      else
        try
          if !same() then Left("the process has ended")
          else if LinuxC.syscall(SYS_pidfd_send_signal, fd.toLong, sig.toLong, 0L, 0L) == 0 then Right(())
          else failed()
        finally unistd.close(fd)

  /** The size of a memory page in bytes, 4096 if `sysconf` can't tell. */
  def pageSize(): Long =
    val size = unistd.sysconf(unistd._SC_PAGESIZE).toLong
    if size > 0 then size else 4096L

  /** The CPU affinity mask of the process (or thread) `pid` as `sched_getaffinity(2)` gives it: bit `i` of byte `j` is
    * set if the process may run on CPU `8 * j + i`. None if it fails, e.g. because the process is gone.
    */
  def affinityMask(pid: Int): Option[Array[Byte]] =
    // glibc's cpu_set_t holds 1024 CPUs; with more of them the kernel fails with EINVAL until the mask is big enough
    def attempt(sizes: List[Int]): Option[Array[Byte]] = sizes match
      case Nil          => None
      case size :: more =>
        Zone.acquire { z =>
          val mask = alloc[Byte](size)(using z)
          if LinuxC.sched_getaffinity(pid, size.toCSize, mask) == 0 then Some(Array.tabulate(size)(mask(_)))
          else if libc.errno.errno == errno.EINVAL then attempt(more)
          else None
        }
    if pid < 0 then None else attempt(List(128, 1024, 8192))

  /** The bytes available to unprivileged users on the file system of `path` (`f_bavail * f_frsize`), or None if
    * `statvfs` fails, e.g. because `path` does not exist.
    */
  def freeSpace(path: String): Option[Long] =
    Zone.acquire { z =>
      val buf = stackalloc[statvfs.statvfs]()
      if BlockingC.scalanative_statvfs(toCString(path)(using z), buf) != 0 then None
      else Some(buf._5.toLong * buf._2.toLong)
    }

  /** What `lstat` tells about a file: the device it is on, its inode number, whether it is a directory, a regular file
    * or a symlink (or none of them), its size, its owner, its mode and its number of hard links.
    */
  final case class FileStat(
      dev: Long,
      ino: Long,
      isDir: Boolean,
      size: Long,
      isFile: Boolean,
      isSymlink: Boolean,
      uid: Int,
      mode: Int,
      nlink: Long
  )

  /** The directory descriptor that makes the `…At` functions resolve `name` like a plain path. */
  def AtCwd: Int = fcntl.AT_FDCWD

  // the same on every Linux architecture; posixlib has no constants for them
  private val AT_SYMLINK_NOFOLLOW = 0x100
  private val AT_REMOVEDIR = 0x200

  /** The lstat of `name` in the open directory `dir`; a symlink is described itself, never its target. */
  def statAt(dir: Int, name: String): Either[String, FileStat] =
    withCString(name) { cName =>
      val buf = stackalloc[stat.stat]()
      if BlockingC.scalanative_fstatat(dir, cName, buf, AT_SYMLINK_NOFOLLOW) != 0 then Left(errorText(libc.errno.errno))
      else Right(fileStat(buf))
    }

  /** True if nothing is at `path`, not even a dangling symlink. An lstat that fails for another reason tells nothing,
    * so that is false.
    */
  def isMissing(path: String): Boolean =
    withCString(path) { cPath =>
      val buf = stackalloc[stat.stat]()
      val failed = BlockingC.scalanative_fstatat(fcntl.AT_FDCWD, cPath, buf, AT_SYMLINK_NOFOLLOW) != 0
      failed && libc.errno.errno == errno.ENOENT
    }

  // statx(2): the mount id is in the 256-byte struct statx at 0x90, valid if the mask at 0 has STATX_MNT_ID
  private val AT_NO_AUTOMOUNT = 0x800
  private val AT_STATX_DONT_SYNC = 0x4000
  private val STATX_MNT_ID = 0x1000
  private val StatxSize = 0x100
  private val StatxMntId = 0x90

  /** The id of the mount `name` in the open directory `dir` is on; a symlink is described itself, never its target.
    * Unlike the device, it tells a bind mount apart from the file system it shows. None if it can't be read, e.g.
    * before Linux 5.8.
    */
  def mountIdAt(dir: Int, name: String): Option[Long] =
    withCString(name) { cName =>
      val buf = stackalloc[Byte](StatxSize)
      val flags = AT_SYMLINK_NOFOLLOW | AT_NO_AUTOMOUNT | AT_STATX_DONT_SYNC
      if BlockingC.statx(dir, cName, flags, STATX_MNT_ID.toUInt, buf) != 0 then None
      else if ((!buf.asInstanceOf[Ptr[CUnsignedInt]]).toInt & STATX_MNT_ID) == 0 then None
      else Some((!(buf + StatxMntId).asInstanceOf[Ptr[CUnsignedLongLong]]).toLong)
    }

  /** Opens the directory `name` in `dir`, which `statAt` described as `expected`, for [[listDir]] and the `…At`
    * functions. The open fails unless it reaches that very directory, e.g. because `name` was replaced by a symlink in
    * between, so a walk with the descriptor never leaves the tree it started in. Close it with [[close]].
    */
  def openDirAt(dir: Int, name: String, expected: FileStat): Either[String, Int] =
    withCString(name) { cName =>
      // O_NONBLOCK: if `name` was swapped for a FIFO, the open must not wait for a writer
      val fd = BlockingC.openat(dir, cName, fcntl.O_RDONLY | fcntl.O_NONBLOCK | fcntl.O_CLOEXEC)
      if fd < 0 then Left(errorText(libc.errno.errno))
      else
        val buf = stackalloc[stat.stat]()
        val same = BlockingC.scalanative_fstat(fd, buf) == 0 && {
          val st = fileStat(buf)
          st.isDir && st.dev == expected.dev && st.ino == expected.ino
        }
        if same then Right(fd)
        else
          BlockingC.close(fd)
          Left("Changed during the delete")
    }

  /** Opens the directory `path`, following a symlink like a plain path does, for [[listDir]] and the `…At` functions.
    * Fails with the system's error text, e.g. `Not a directory`. Close it with [[close]].
    */
  def openDir(path: String): Either[String, Int] =
    withCString(path) { cPath =>
      val fd = BlockingC.openat(fcntl.AT_FDCWD, cPath, fcntl.O_RDONLY | fcntl.O_NONBLOCK | fcntl.O_CLOEXEC)
      if fd < 0 then Left(errorText(libc.errno.errno))
      else
        val buf = stackalloc[stat.stat]()
        val err =
          if BlockingC.scalanative_fstat(fd, buf) != 0 then libc.errno.errno
          else if !fileStat(buf).isDir then errno.ENOTDIR
          else 0
        if err == 0 then Right(fd)
        else
          BlockingC.close(fd)
          Left(errorText(err))
    }

  /** The fstat of the open descriptor `fd`. */
  def statFd(fd: Int): Either[String, FileStat] =
    val buf = stackalloc[stat.stat]()
    if BlockingC.scalanative_fstat(fd, buf) != 0 then Left(errorText(libc.errno.errno)) else Right(fileStat(buf))

  /** True if this process may read `name` in the open directory `dir`, and, if `search`, also search it (for a
    * directory: enter it). Like `access(2)`, it checks with the real user id.
    */
  def canReadAt(dir: Int, name: String, search: Boolean): Boolean =
    withCString(name) { cName =>
      val mode = if search then unistd.R_OK | unistd.X_OK else unistd.R_OK
      BlockingC.faccessat(dir, cName, mode, 0) == 0
    }

  /** The target of the symlink `name` in the open directory `dir`, whose lstat gave its length as `size`. */
  def readLinkAt(dir: Int, name: String, size: Long): Option[String] =
    withCString(name) { cName =>
      // the lstat size may be 0 (e.g. in /proc) or outdated: a target that fills the buffer may be cut, so it grows
      def attempt(capacity: Int): Option[String] =
        val buf = stackalloc[Byte](capacity)
        val n = BlockingC.readlinkat(dir, cName, buf, capacity.toUSize).toInt
        if n < 0 then None
        else if n == capacity && capacity < MaxLinkLength then attempt(capacity * 2)
        else Some(new String(Array.tabulate(n)(buf(_)), java.nio.charset.StandardCharsets.UTF_8))
      attempt(math.min(math.max(size, 63L) + 1, MaxLinkLength.toLong).toInt)
    }

  /** The longest symlink target [[readLinkAt]] reads, PATH_MAX on Linux. */
  private val MaxLinkLength = 4096

  /** `path` with every symlink in it resolved, as `/proc/self/mountinfo` spells it; Left with the system's error text
    * if it can't be resolved.
    */
  def realPath(path: String): Either[String, String] =
    withCString(path): cPath =>
      val buf = stackalloc[Byte](MaxLinkLength + 1)
      if BlockingC.realpath(cPath, buf) == null then Left(errorText(libc.errno.errno)) else Right(fromCString(buf))

  /** The names in the directory open as `fd`, without `.` and `..`, in no particular order. Once `cancelled` returns
    * true it stops, with the names read so far, so a huge directory needn't be read to the end.
    */
  def listDir(fd: Int, cancelled: () => Boolean = () => false): Either[String, Vector[String]] =
    val names = Vector.newBuilder[String]
    eachName(fd) { name =>
      names += name
      !cancelled()
    }.map(_ => names.result())

  /** Gives `each` the names in the directory open as `fd`, without `.` and `..`, in no particular order, as they are
    * read, until it returns false; Left with the system's error text if the directory can't be read.
    */
  def eachName(fd: Int)(each: String => Boolean): Either[String, Unit] =
    // closedir closes the descriptor fdopendir got, so it gets a copy
    val copy = unistd.dup(fd)
    if copy < 0 then Left(errorText(libc.errno.errno))
    else
      val dir = BlockingC.fdopendir(copy)
      if dir == null then
        val err = libc.errno.errno
        BlockingC.close(copy)
        Left(errorText(err))
      else
        val entry = stackalloc[dirent.dirent]()
        var more = true
        var read = BlockingC.scalanative_readdirImpl(dir, entry)
        while more && read == 0 do
          val name = fromCString(entry.at2.asInstanceOf[CString])
          if name != "." && name != ".." then more = each(name)
          if more then read = BlockingC.scalanative_readdirImpl(dir, entry)
        BlockingC.closedir(dir)
        if read == 0 || read == EndOfDir then Right(()) else Left(errorText(read))

  /** What `scalanative_readdirImpl` gives at the end of a directory; 0 for an entry, else the error number. */
  private val EndOfDir = -1

  /** Closes the descriptor `fd`. */
  def close(fd: Int): Unit =
    val _ = BlockingC.close(fd)

  /** Removes `name` in the open directory `dir`: the empty directory if `isDir`, else the file or symlink (never its
    * target). Neither follows a symlink. A `name` that is already gone counts as removed; any other failure gives the
    * system's error text, e.g. `Permission denied`.
    */
  def removeAt(dir: Int, name: String, isDir: Boolean): Either[String, Unit] =
    withCString(name) { cName =>
      if BlockingC.unlinkat(dir, cName, if isDir then AT_REMOVEDIR else 0) == 0 then Right(())
      else
        val err = libc.errno.errno
        if err == errno.ENOENT then Right(()) else Left(errorText(err))
    }

  /** The error number of a name that is already taken, EEXIST. */
  def AlreadyExists: Int = errno.EEXIST

  // renameat2(2): fail with EEXIST rather than replace the target
  private val RENAME_NOREPLACE = 1.toUInt

  /** Renames `from` to `to` unless something, even a dangling symlink, is at `to`: then it fails with
    * [[AlreadyExists]], in one step, so nothing created at `to` in the meantime is ever replaced. Where the file system
    * can't rename like that (e.g. NFS), `from` is hard-linked to `to` and then removed, which fails the same way. Left
    * with the error number on failure; `from` is then still there.
    */
  def renameNoReplace(from: String, to: String): Either[Int, Unit] =
    Zone.acquire { z =>
      val cFrom = toCString(from)(using z)
      val cTo = toCString(to)(using z)
      if BlockingC.renameat2(fcntl.AT_FDCWD, cFrom, fcntl.AT_FDCWD, cTo, RENAME_NOREPLACE) == 0 then Right(())
      else
        val err = libc.errno.errno
        if err != errno.EINVAL && err != errno.ENOSYS then Left(err)
        else if BlockingC.link(cFrom, cTo) != 0 then Left(libc.errno.errno)
        else
          val _ = BlockingC.unlink(cFrom)
          Right(())
    }

  /** Why [[createFile]] did not create the file. */
  enum CreateError:
    /** Something, even a dangling symlink, is at the path. */
    case Exists

    /** The file system doesn't keep the new file private to this user (e.g. a CIFS mount that shows 0777). */
    case NotKept

    /** The system's error text for a failed open or write. */
    case Failed(reason: String)

    /** Creating failed, and the file can't be removed again, for the system's error text `reason`. */
    case LeftBehind(reason: String)

  /** Creates the file `path`, private to this user, and writes `bytes` to it. It gets the permission bits `mode`, which
    * must not let group or others write, narrowed by the umask, so nothing is more open than the user asked for; only
    * the bits of the owner are set whatever the umask says. Fails if anything is at `path`, even a dangling symlink, so
    * a planted link can't redirect the write, and if [[appendFile]] would refuse the new file. On failure the file it
    * created is removed again, so no part of `bytes` is left behind.
    */
  def createFile(path: String, mode: Int, bytes: Array[Byte]): Either[CreateError, Unit] =
    createFile(path, mode, bytes, writeAll)

  /** [[createFile]], writing with `write` and checking the new file with `kept`; tests make them fail. */
  private[sys] def createFile(
      path: String,
      mode: Int,
      bytes: Array[Byte],
      write: (Int, Array[Byte]) => Either[String, Unit],
      kept: (FileStat, Int) => Boolean = keepsOwnerAndMode
  ): Either[CreateError, Unit] =
    withCString(path): cPath =>
      val flags = fcntl.O_WRONLY | fcntl.O_CREAT | fcntl.O_EXCL | fcntl.O_CLOEXEC
      val fd = BlockingC.scalanative_open_m(cPath, flags, mode.toUInt)
      if fd < 0 then
        val err = libc.errno.errno
        Left(if err == errno.EEXIST then CreateError.Exists else CreateError.Failed(errorText(err)))
      else
        val written = setOwnerBits(fd, mode, kept).flatMap: _ =>
          writeOrCutBack(fd, bytes, 0L, write).left.map(f => CreateError.Failed(f.reason))
        closeChecked(fd, written)(CreateError.Failed(_)).left.map: error =>
          if BlockingC.unlink(cPath) == 0 then error else CreateError.LeftBehind(errorText(libc.errno.errno))

  /** Adds the owner's bits of `mode` to the new file `fd`, which the umask may have taken, and fails unless `kept`
    * finds that the file system kept what it should.
    */
  private def setOwnerBits(fd: Int, mode: Int, kept: (FileStat, Int) => Boolean): Either[CreateError, Unit] =
    val buf = stackalloc[stat.stat]()
    def failed: Either[CreateError, Unit] = Left(CreateError.Failed(errorText(libc.errno.errno)))
    if BlockingC.scalanative_fstat(fd, buf) != 0 then failed
    else
      val bits = (fileStat(buf).mode & PermissionBits) | (mode & OwnerBits)
      if BlockingC.fchmod(fd, bits.toUInt) != 0 || BlockingC.scalanative_fstat(fd, buf) != 0 then failed
      else if kept(fileStat(buf), mode) then Right(())
      else Left(CreateError.NotKept)

  /** True if the new file `st` is one [[appendFile]] accepts, and has the owner's bits of `mode`. */
  private[sys] def keepsOwnerAndMode(st: FileStat, mode: Int): Boolean =
    isPrivate(st) && (st.mode & OwnerBits) == (mode & OwnerBits)

  /** Why [[appendFile]] did not append. */
  enum AppendError:
    /** Nothing is at the path. */
    case Missing

    /** A symlink or anything else but a regular file is at the path. */
    case NotRegular

    /** The file at the path is not private to this user (see [[appendFile]]). */
    case NotPrivate

    /** The system's error text for a failed open or write; the file is as it was. */
    case Failed(reason: String)

    /** The write failed, for the system's error text `reason`, and what it wrote could not be cut off again. */
    case Damaged(reason: String)

  /** Appends `bytes` to the regular file `path`, which must be there, on a line of their own: if the user's edit left
    * the file without a final newline, one is written first. A symlink at `path`, or a file swapped in while it is
    * opened, is refused, never written through. So is a file that is not private to this user: owned by another one,
    * writable by group or others, or with another hard link. A planted file is refused this way, while the user may
    * edit their own file, even with a tool that replaces it (`sed -i`). A write that fails partway is cut off again, so
    * the file keeps its earlier bytes and nothing more.
    */
  def appendFile(path: String, bytes: Array[Byte]): Either[AppendError, Unit] = appendFile(path, bytes, writeAll)

  /** [[appendFile]], writing with `write` and calling `afterOpen` once the file is open; tests make them fail. */
  private[sys] def appendFile(
      path: String,
      bytes: Array[Byte],
      write: (Int, Array[Byte]) => Either[String, Unit],
      afterOpen: () => Unit = () => ()
  ): Either[AppendError, Unit] =
    withCString(path): cPath =>
      // O_NONBLOCK: if `path` was swapped for a FIFO, the open must not wait for a reader
      val fd =
        BlockingC.openat(fcntl.AT_FDCWD, cPath, fcntl.O_RDWR | fcntl.O_APPEND | fcntl.O_NONBLOCK | fcntl.O_CLOEXEC)
      if fd < 0 then Left(openOrStatError(libc.errno.errno))
      else
        afterOpen()
        val written =
          for
            st <- appendable(fd, cPath)
            text <- onNewLine(fd, st.size, bytes)
            _ <- writeOrCutBack(fd, text, st.size, write).left.map:
              case WriteFailed.CutBack(reason)    => AppendError.Failed(reason)
              case WriteFailed.LeftInFile(reason) => AppendError.Damaged(reason)
          yield ()
        closeChecked(fd, written)(AppendError.Failed(_))

  private def openOrStatError(err: Int): AppendError =
    if err == errno.ENOENT then AppendError.Missing else AppendError.Failed(errorText(err))

  /** The stat of `fd`, opened from `path`, if it may be appended to: the regular file at `path`, private to this user.
    */
  private def appendable(fd: Int, path: CString): Either[AppendError, FileStat] =
    val opened = stackalloc[stat.stat]()
    val atPath = stackalloc[stat.stat]()
    if BlockingC.scalanative_fstat(fd, opened) != 0 then Left(AppendError.Failed(errorText(libc.errno.errno)))
    else if BlockingC.scalanative_fstatat(fcntl.AT_FDCWD, path, atPath, AT_SYMLINK_NOFOLLOW) != 0 then
      Left(openOrStatError(libc.errno.errno))
    else
      val (o, l) = (fileStat(opened), fileStat(atPath))
      // posixlib has no O_NOFOLLOW; the open file must be the regular file lstat sees at `path`
      if !o.isFile || l.isSymlink || l.dev != o.dev || l.ino != o.ino then Left(AppendError.NotRegular)
      else if !isPrivate(o) then Left(AppendError.NotPrivate)
      else Right(o)

  /** True if `st` is a file of this user alone: nobody else can have put its content there. */
  private def isPrivate(st: FileStat): Boolean =
    st.uid == unistd.geteuid().toInt && st.nlink == 1L && (st.mode & WritableByOthers) == 0

  /** `bytes` to go at the end of `fd`, of `size` bytes: after a newline if its last line has none, as a comment joined
    * to an `rm` line would be taken for more words of the command.
    */
  private def onNewLine(fd: Int, size: Long, bytes: Array[Byte]): Either[AppendError, Array[Byte]] =
    if size == 0 then Right(bytes)
    else
      val last = stackalloc[Byte]()
      if unistd.pread(fd, last, 1.toUSize, (size - 1).toSize).toInt != 1 then
        Left(AppendError.Failed(errorText(libc.errno.errno)))
      else Right(if !last == '\n'.toByte then bytes else '\n'.toByte +: bytes)

  // the group and others write bits of a mode, the owner's bits, and all the permission bits
  private val WritableByOthers = Integer.parseInt("022", 8)
  private val OwnerBits = Integer.parseInt("700", 8)
  private val PermissionBits = Integer.parseInt("7777", 8)

  /** A write that failed, for the system's error text `reason`. */
  private enum WriteFailed:
    /** What it wrote was cut off again. */
    case CutBack(reason: String)

    /** What it wrote could not be cut off again. */
    case LeftInFile(reason: String)

    def reason: String

  /** Writes `bytes` to `fd` with `write`; if that fails partway, the file is cut back to its first `keep` bytes, as a
    * cut-off `rm` line could name another file, or join the quotes of the next one.
    */
  private def writeOrCutBack(
      fd: Int,
      bytes: Array[Byte],
      keep: Long,
      write: (Int, Array[Byte]) => Either[String, Unit]
  ): Either[WriteFailed, Unit] =
    write(fd, bytes).left.map: reason =>
      if unistd.ftruncate(fd, keep.toSize) == 0 then WriteFailed.CutBack(reason) else WriteFailed.LeftInFile(reason)

  /** Writes all of `bytes` to the open file `fd`, going on after a short write or an interrupt. */
  private[sys] def writeAll(fd: Int, bytes: Array[Byte]): Either[String, Unit] =
    var done = 0
    var err = 0
    while err == 0 && done < bytes.length do
      val n = unistd.write(fd, bytes.at(done), (bytes.length - done).toUSize)
      if n >= 0 then done += n
      else if libc.errno.errno != errno.EINTR then err = libc.errno.errno
    if err == 0 then Right(()) else Left(errorText(err))

  /** Closes `fd` after `result`; a failing close (e.g. a full disk on NFS) fails a successful result with `failed`. */
  private def closeChecked[E](fd: Int, result: Either[E, Unit])(failed: String => E): Either[E, Unit] =
    if BlockingC.close(fd) == 0 || result.isLeft then result else Left(failed(errorText(libc.errno.errno)))

  /** Calls `f` with `s` as a UTF-8 C string on the stack: the `…At` functions run once per file of a walk or delete,
    * where a `Zone` for each call would cost more than the system call.
    */
  private def withCString[A](s: String)(f: CString => A): A =
    val bytes = s.getBytes(java.nio.charset.StandardCharsets.UTF_8)
    val cs = stackalloc[Byte](bytes.length + 1)
    var i = 0
    while i < bytes.length do
      cs(i) = bytes(i)
      i += 1
    cs(bytes.length) = 0.toByte
    f(cs)

  private def fileStat(buf: Ptr[stat.stat]): FileStat =
    FileStat(
      buf.st_dev.toLong,
      buf.st_ino.toLong,
      stat.S_ISDIR(buf.st_mode) != 0,
      buf.st_size.toLong,
      stat.S_ISREG(buf.st_mode) != 0,
      stat.S_ISLNK(buf.st_mode) != 0,
      buf.st_uid.toInt,
      buf.st_mode.toInt,
      buf.st_nlink.toLong
    )

  /** The system's text for the error number `code`, e.g. `No route to host`. */
  def errorText(code: Int): String = fromCString(libc.string.strerror(code))

  /** The error number of a refused connection, ECONNREFUSED. */
  def ConnectionRefused: Int = errno.ECONNREFUSED

  /** The error number of a connection that timed out, ETIMEDOUT. */
  def TimedOut: Int = errno.ETIMEDOUT

  /** Connects a TCP socket to the IPv4 address `addr` (its 32 bits, first octet most significant) on `port`, waiting at
    * most `timeoutMs` milliseconds, and closes it again. Right if the connection was made, else Left with the error
    * number: [[TimedOut]] if no answer came in time, [[ConnectionRefused]] if the host reset it, e.g. EHOSTUNREACH if
    * no host has the address.
    *
    * `java.net.Socket.connect` with a timeout can't tell these apart on Scala Native 0.5: after the non-blocking
    * connect it reports a socket that `poll` finds readable or hung up as `Connection refused`, without asking for the
    * error. So a port whose server speaks first (SSH, SMTP, FTP) or closes at once, which is readable once connected,
    * reads as refused, and so does every failed connect, e.g. an unreachable host.
    */
  def tcpConnect(addr: Int, port: Int, timeoutMs: Int): Either[Int, Unit] =
    val fd = socket.socket(socket.AF_INET, socket.SOCK_STREAM, 0)
    if fd < 0 then Left(libc.errno.errno)
    else
      try
        if fcntl.fcntl(fd, fcntl.F_SETFL, fcntl.O_NONBLOCK) != 0 then Left(libc.errno.errno)
        else
          val sa = stackalloc[in.sockaddr_in]()
          sa.sin_family = socket.AF_INET.toUShort
          sa.sin_port = inet.htons(port.toUShort)
          !sa.at3.at1 = inet.htonl(addr.toUInt)
          if socket.connect(fd, sa.asInstanceOf[Ptr[socket.sockaddr]], sizeof[in.sockaddr_in].toUInt) == 0 then
            Right(())
          else if libc.errno.errno != errno.EINPROGRESS then Left(libc.errno.errno)
          else awaitConnect(fd, timeoutMs)
      finally unistd.close(fd)

  /** Waits until the non-blocking connect of `fd` is over, at most `timeoutMs` milliseconds; its outcome as for
    * [[tcpConnect]].
    */
  private def awaitConnect(fd: Int, timeoutMs: Int): Either[Int, Unit] =
    val deadline = System.nanoTime() + timeoutMs * 1000000L
    val pfd = stackalloc[poll.struct_pollfd]()
    pfd.fd = fd
    pfd.events = poll.POLLOUT.toShort
    val err = stackalloc[CInt]()
    val len = stackalloc[socket.socklen_t]()
    var result = -1
    while result < 0 do
      val left = ((deadline - System.nanoTime()) / 1000000L).max(0L).toInt
      val ready = poll.poll(pfd, 1.toUInt, left)
      if ready > 0 then
        // writable or failed: the connect is over, and SO_ERROR tells how
        !len = sizeof[CInt].toUInt
        result =
          if socket.getsockopt(fd, socket.SOL_SOCKET, socket.SO_ERROR, err.asInstanceOf[CVoidPtr], len) == 0 then !err
          else libc.errno.errno
      else if ready == 0 then result = errno.ETIMEDOUT
      // a signal cut the wait short: wait the rest
      else if libc.errno.errno != errno.EINTR then result = libc.errno.errno
    if result == 0 then Right(()) else Left(result)

  /** The name of the IPv4 address `addr` (its 32 bits, first octet most significant) by reverse DNS or `/etc/hosts`, or
    * None if it has none. Unlike `InetAddress`, this does not hold up the garbage collector while the name server is
    * silent: see [[BlockingC]].
    */
  def hostName(addr: Int): Option[String] =
    val sa = stackalloc[in.sockaddr_in]()
    sa.sin_family = socket.AF_INET.toUShort
    !sa.at3.at1 = inet.htonl(addr.toUInt)
    val name = stackalloc[Byte](MaxHostName)
    val len = sizeof[in.sockaddr_in].toUInt
    val status = BlockingC.getnameinfo(
      sa.asInstanceOf[Ptr[socket.sockaddr]],
      len,
      name,
      MaxHostName.toUInt,
      null,
      0.toUInt,
      netdb.NI_NAMEREQD
    )
    if status == 0 then Some(fromCString(name)) else None

  /** NI_MAXHOST, the space `getnameinfo` needs for any name. */
  private val MaxHostName = 1025

  /** The first IPv4 address of `host` (its 32 bits, first octet most significant) by the system resolver; None if it
    * only has others, e.g. IPv6 addresses. Left with the resolver's error text if it can't be resolved. Unlike
    * `InetAddress`, this does not hold up the garbage collector while the name server is silent: see [[BlockingC]].
    */
  def hostAddress(host: String): Either[String, Option[Int]] =
    withCString(host): cHost =>
      val hints = stackalloc[netdb.addrinfo]()
      hints.ai_family = socket.AF_UNSPEC
      hints.ai_socktype = socket.SOCK_STREAM
      val found = stackalloc[Ptr[netdb.addrinfo]]()
      val status = BlockingC.getaddrinfo(cHost, null, hints, found)
      if status != 0 then Left(fromCString(netdb.gai_strerror(status)))
      else
        try
          var ai = !found
          while ai != null && ai.ai_family != socket.AF_INET do ai = ai.ai_next
          Right(
            Option(ai).map: first =>
              val sa = first.ai_addr.asInstanceOf[Ptr[in.sockaddr_in]]
              inet.ntohl(!sa.at3.at1).toInt
          )
        finally netdb.freeaddrinfo(!found)

  /** Installs the SIGWINCH handler behind [[takeResize]]. Call it once, before the terminal session starts. */
  def installResizeHandler(): Unit = SignalC.owl_resize_install()

  /** True once for each window change since the last call, if [[installResizeHandler]] ran. */
  def takeResize(): Boolean = SignalC.owl_take_resize() != 0

  /** Installs the handlers behind [[terminationSignal]] for the signals that ask to end the process, e.g. SIGTERM,
    * SIGINT, SIGHUP and SIGQUIT, and saves the terminal settings of standard input. Call it once, before the terminal
    * session starts. The first of these signals only asks the event loop to quit, so the terminal is restored on the
    * normal path. A second one, e.g. because the loop hangs, restores the saved settings, shows the cursor and leaves
    * the alternate screen right in the handler, then ends the process with the signal's default action. SIGPIPE is
    * ignored, as its default action would end the process with the terminal still raw: a write to a closed socket or
    * pipe then fails with EPIPE instead. The crash signals and a call of `exit` restore the terminal too while
    * [[armCrashRestore]] is in effect; only SIGKILL can't.
    */
  def installTerminationHandlers(): Unit =
    SignalC.owl_restore_install()
    val signals = stackalloc[CInt](TerminationSignals.length)
    for (sig, i) <- TerminationSignals.zipWithIndex do signals(i) = sig
    SignalC.owl_termination_install(signals, TerminationSignals.length.toCSize)
    val _ = libc.signal.signal(SIGPIPE, libc.signal.SIG_IGN)

  /** Makes a crash or a call of `exit` restore the terminal as a second termination signal does, once. Call it before
    * the terminal session changes the terminal, after [[installTerminationHandlers]].
    */
  def armCrashRestore(): Unit = SignalC.owl_restore_arm(1)

  /** Ends [[armCrashRestore]]. Call it once the terminal session has restored the terminal itself. */
  def disarmCrashRestore(): Unit = SignalC.owl_restore_arm(0)

  /** The first of the signals that ask to end the process since [[installTerminationHandlers]] ran, or 0 if none. */
  def terminationSignal(): Int = SignalC.owl_termination_signal()

  /** The signals that ask to end the process. Ctrl+C is a key in raw mode, so a SIGINT comes from another process, e.g.
    * `kill -INT` or `timeout -s INT`.
    */
  private val TerminationSignals: List[Int] =
    List(libc.signal.SIGTERM, libc.signal.SIGINT, signal.SIGHUP, signal.SIGQUIT) ++
      // the rest whose default action ends the process and that report no fault in owl itself, so they quit as cleanly:
      // these, then SIGSTKFLT, SIGIO, SIGPWR and the real-time signals, which posixlib has no constants for
      List(signal.SIGUSR1, signal.SIGUSR2, signal.SIGALRM, signal.SIGVTALRM, signal.SIGPROF) ++
      List(signal.SIGXCPU, signal.SIGXFSZ, 16, 29, 30) ++ (34 to 64)

  /** Installs the SIGTSTP and SIGCONT handlers behind [[takeResume]]. Call it once, after
    * [[installTerminationHandlers]] and before the terminal session starts. In raw mode Ctrl+Z is a key, so a SIGTSTP
    * comes from another process, e.g. `kill -TSTP`: the handler restores the saved terminal settings, shows the cursor
    * and leaves the alternate screen, then stops the process. On SIGCONT the terminal goes back into the modes it was
    * in, and [[takeResume]] tells the event loop to draw the whole screen again.
    */
  def installStopHandlers(): Unit = SignalC.owl_stop_install()

  /** True once for each SIGCONT since the last call, if [[installStopHandlers]] ran. */
  def takeResume(): Boolean = SignalC.owl_take_resume() != 0

/** C functions that can wait for long: on a name server, or on a file system that hangs, e.g. a stale NFS mount. The
  * garbage collector stops all threads, and it waits for every thread inside a foreign call that is not `@blocking`; so
  * one such call would freeze the UI with it, for as long as the call takes. posixlib binds these without `@blocking`,
  * or not at all. Each is bound as posixlib does, or by the name of posixlib's C helper where its struct differs from
  * the C library's; a binding here must not call back into Scala.
  */
@extern
@blocking
@define("__SCALANATIVE_POSIX_DIRENT")
@define("__SCALANATIVE_POSIX_FCNTL")
@define("__SCALANATIVE_POSIX_STATVFS")
@define("__SCALANATIVE_POSIX_SYS_STAT")
private object BlockingC:
  def getnameinfo(
      addr: Ptr[socket.sockaddr],
      addrlen: socket.socklen_t,
      host: CString,
      hostlen: socket.socklen_t,
      service: CString,
      servlen: socket.socklen_t,
      flags: CInt
  ): CInt = extern

  def getaddrinfo(name: CString, service: CString, hints: Ptr[netdb.addrinfo], res: Ptr[Ptr[netdb.addrinfo]]): CInt =
    extern

  def scalanative_open_m(path: CString, flags: CInt, mode: CUnsignedInt): CInt = extern

  /** Opens `path` relative to the directory `dirfd`; posixlib only has `open`. */
  def openat(dirfd: CInt, path: CString, flags: CInt): CInt = extern

  def close(fd: CInt): CInt = extern

  /** A directory stream that reads the directory open as `fd`, and owns `fd` from then on. */
  def fdopendir(fd: CInt): Ptr[dirent.DIR] = extern

  def scalanative_readdirImpl(dir: Ptr[dirent.DIR], entry: Ptr[dirent.dirent]): CInt = extern

  def closedir(dir: Ptr[dirent.DIR]): CInt = extern

  def scalanative_fstat(fd: CInt, buf: Ptr[stat.stat]): CInt = extern

  def scalanative_fstatat(dirfd: CInt, path: CString, buf: Ptr[stat.stat], flags: CInt): CInt = extern

  /** Writes what `mask` asks for of `path` relative to `dirfd` into the struct statx at `buf`; 0 on success. */
  def statx(dirfd: CInt, path: CString, flags: CInt, mask: CUnsignedInt, buf: Ptr[Byte]): CInt = extern

  def scalanative_statvfs(path: CString, buf: Ptr[statvfs.statvfs]): CInt = extern

  def faccessat(dirfd: CInt, path: CString, mode: CInt, flags: CInt): CInt = extern

  def fchmod(fd: CInt, mode: CUnsignedInt): CInt = extern

  def readlinkat(dirfd: CInt, path: CString, buf: Ptr[CChar], size: CSize): CSSize = extern

  def realpath(path: CString, resolved: CString): CString = extern

  def link(from: CString, to: CString): CInt = extern

  def unlink(path: CString): CInt = extern

  def unlinkat(dirfd: CInt, path: CString, flags: CInt): CInt = extern

  /** Renames `oldpath` relative to `olddirfd` to `newpath` relative to `newdirfd` as `flags` say; glibc 2.28 on. */
  def renameat2(olddirfd: CInt, oldpath: CString, newdirfd: CInt, newpath: CString, flags: CUnsignedInt): CInt = extern

/** `owl_terminal_restore.c`, the signal handlers: see [[Posix.armCrashRestore]], [[Posix.installResizeHandler]],
  * [[Posix.installTerminationHandlers]] and [[Posix.installStopHandlers]]. They are C, as Scala code in a signal
  * handler can stop at the garbage collector's safepoint while its own thread collects, and hang owl with the terminal
  * raw.
  */
@extern
private object SignalC:
  def owl_restore_install(): Unit = extern

  def owl_restore_arm(on: CInt): Unit = extern

  def owl_resize_install(): Unit = extern

  def owl_take_resize(): CInt = extern

  def owl_termination_install(signals: Ptr[CInt], count: CSize): Unit = extern

  def owl_termination_signal(): CInt = extern

  def owl_stop_install(): Unit = extern

  def owl_take_resume(): CInt = extern

/** C library functions posixlib has no binding for. */
@extern
private object LinuxC:
  /** Writes the affinity mask of `pid` (0 for the caller) into the `size` bytes at `mask`; 0 on success, else -1 with
    * errno set, EINVAL if `size` is too small for the CPUs of the machine.
    */
  def sched_getaffinity(pid: CInt, size: CSize, mask: Ptr[Byte]): CInt = extern

  /** Calls the system call `number` with `args`, each a `Long`; -1 with errno set on failure. Used for the pidfd calls,
    * which glibc only wraps from 2.36 on.
    */
  def syscall(number: CLong, args: Any*): CLong = extern
