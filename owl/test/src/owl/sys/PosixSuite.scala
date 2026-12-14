// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import scala.scalanative.libc
import scala.scalanative.posix.{fcntl, signal, unistd}
import scala.scalanative.posix.sys.{resource, stat, wait as syswait}
import scala.scalanative.posix.sys.resourceOps.rlimitOps
import scala.scalanative.runtime.Intrinsics.castLongToRawPtr
import scala.scalanative.runtime.fromRawPtr
import scala.scalanative.unsafe.*
import scala.scalanative.unsigned.*

import owl.processes.{Affinity, ProcParse}
import owl.testkit.TempDirs.withTempDir

class PosixSuite extends munit.FunSuite:
  test("localNow gives the current time and a valid local hour and minute"):
    val before = System.currentTimeMillis()
    val now = Posix.localNow()
    val after = System.currentTimeMillis()
    assert(now.epochMillis >= before && now.epochMillis <= after)
    assert(now.hour >= 0 && now.hour < 24, now.toString)
    assert(now.minute >= 0 && now.minute < 60, now.toString)
    // time zones are whole quarter hours away from UTC
    val utcMinute = (now.epochMillis / 60000 % 60).toInt
    assertEquals((now.minute - utcMinute + 60) % 15, 0)

  test("localDateTime agrees with localNow and has fields in range"):
    val now = Posix.localNow()
    val dt = Posix.localDateTime(now.epochMillis)
    assertEquals((dt.hour, dt.minute), (now.hour, now.minute))
    assertEquals(dt.second.toLong, now.epochMillis / 1000 % 60, "time zones are whole minutes away from UTC")
    assert(dt.year >= 2024 && dt.year < 3000, dt.toString)
    assert(dt.month >= 1 && dt.month <= 12, dt.toString)
    assert(dt.day >= 1 && dt.day <= 31, dt.toString)

  test("localDateTime gives the calendar date of a fixed instant in any time zone"):
    // 2026-06-15 12:00:00 UTC; zones are -12 to +14 hours away, so the local date is the 14th, 15th or 16th
    val dt = Posix.localDateTime(1781524800000L)
    assertEquals((dt.year, dt.month), (2026, 6), dt.toString)
    assert(dt.day >= 14 && dt.day <= 16, dt.toString)
    assertEquals(dt.second, 0)

  test("an invalid file descriptor is no terminal"):
    assert(!Posix.isTerminal(-1))

  test("freeSpace is known for an existing path, not for a missing one"):
    assert(Posix.freeSpace("/").exists(_ >= 0L))
    assertEquals(Posix.freeSpace("/no/such/path/for/owl"), None)

  test("hostAddress gives the first IPv4 address, None if there is none, and a Left if it can't resolve"):
    assertEquals(Posix.hostAddress("127.0.0.1"), Right(Some(0x7f000001)))
    assertEquals(Posix.hostAddress("192.168.1.10"), Right(Some(0xc0a8010a)))
    assertEquals(Posix.hostAddress("::1"), Right(None))
    assert(Posix.hostAddress("x" * 2000).isLeft, "longer than any DNS name, so it needs no name server")

  test("hostName finds the name of an address in /etc/hosts"):
    val name = os.read
      .lines(os.root / "etc" / "hosts")
      .map(_.trim.split("\\s+").toList)
      .collectFirst { case "127.0.0.1" :: first :: _ => first }
    assume(name.isDefined, "/etc/hosts has no line for 127.0.0.1")
    assertEquals(Posix.hostName(0x7f000001), name)

  test("a thread stuck in a file call does not hold up the garbage collector"):
    withTempDir: dir =>
      val fifo = (dir / "fifo").toString
      assertEquals(Zone.acquire(z => stat.mkfifo(toCString(fifo)(using z), Integer.parseInt("600", 8).toUInt)), 0)
      // the open waits for a writer, who has to be another process: a thread of this one stops for the collection too
      val writer = os.proc("sh", "-c", s"sleep 2; exec 3> '$fifo'").spawn()
      var fd = -1
      val reader = Thread: () =>
        fd = Zone.acquire(z => BlockingC.openat(Posix.AtCwd, toCString(fifo)(using z), fcntl.O_RDONLY))
      reader.start()
      Thread.sleep(300) // now it is inside openat
      val started = System.nanoTime()
      System.gc()
      val millis = (System.nanoTime() - started) / 1000000L
      reader.join()
      writer.join()
      assert(fd >= 0)
      Posix.close(fd)
      assert(millis < 1000, s"the collection took $millis ms")

  test("removeAt deletes files, symlinks and empty directories, and reports why it can't"):
    val dir = os.temp.dir(prefix = "owl-posix", deleteOnExit = false)
    try
      os.write(dir / "f", "x")
      os.makeDir(dir / "sub")
      os.write(dir / "full" / "g", "y", createFolders = true)
      os.symlink(dir / "link", dir / "full")
      assertEquals(Posix.removeAt(Posix.AtCwd, (dir / "f").toString, isDir = false), Right(()))
      assertEquals(Posix.removeAt(Posix.AtCwd, (dir / "sub").toString, isDir = true), Right(()))
      assertEquals(Posix.removeAt(Posix.AtCwd, (dir / "f").toString, isDir = false), Right(()), "already gone")
      assertEquals(Posix.removeAt(Posix.AtCwd, (dir / "full").toString, isDir = true), Left("Directory not empty"))
      // a symlink to a directory is no directory, and goes itself
      assertEquals(Posix.removeAt(Posix.AtCwd, (dir / "link").toString, isDir = true), Left("Not a directory"))
      assertEquals(Posix.removeAt(Posix.AtCwd, (dir / "link").toString, isDir = false), Right(()))
      assertEquals(os.list(dir).map(_.last), IndexedSeq("full"))
    finally os.remove.all(dir)

  test("statAt, openDirAt and listDir go by descriptor and never follow a symlink"):
    val dir = os.temp.dir(prefix = "owl-posix", deleteOnExit = false)
    try
      os.write(dir / "sub" / "a", "x", createFolders = true)
      os.write(dir / "sub" / "b", "y")
      os.makeDir(dir / "other")
      os.symlink(dir / "link", dir / "other")
      val top = Posix.statAt(Posix.AtCwd, dir.toString).fold(fail(_), identity)
      assert(top.isDir)
      assertEquals(Posix.statAt(Posix.AtCwd, (dir / "nope").toString), Left("No such file or directory"))
      val fd = Posix.openDirAt(Posix.AtCwd, dir.toString, top).fold(fail(_), identity)
      try
        assertEquals(Posix.listDir(fd).map(_.sorted), Right(Vector("link", "other", "sub")))
        val sub = Posix.statAt(fd, "sub").fold(fail(_), identity)
        val link = Posix.statAt(fd, "link").fold(fail(_), identity)
        assertEquals((sub.isDir, sub.dev), (true, top.dev))
        assertEquals((link.isDir, link.size), (false, (dir / "other").toString.length.toLong))
        // neither a symlink to another directory nor that directory itself is the one statAt described
        assertEquals(Posix.openDirAt(fd, "link", sub), Left("Changed during the delete"))
        assertEquals(Posix.openDirAt(fd, "other", sub), Left("Changed during the delete"))
        val subFd = Posix.openDirAt(fd, "sub", sub).fold(fail(_), identity)
        assertEquals(Posix.listDir(subFd).map(_.sorted), Right(Vector("a", "b")))
        assertEquals(Posix.removeAt(subFd, "a", isDir = false), Right(()))
        Posix.close(subFd)
      finally Posix.close(fd)
      assertEquals(os.list(dir / "sub").map(_.last), IndexedSeq("b"))
    finally os.remove.all(dir)

  test("openDir, statAt, canReadAt and readLinkAt describe the entries of a directory by name"):
    val dir = os.temp.dir(prefix = "owl-posix", deleteOnExit = false)
    try
      os.write(dir / "f", "xyz")
      os.makeDir(dir / "sub")
      os.symlink(dir / "link", os.sub / "f")
      val long = "t" * 300
      os.symlink(dir / "long", os.SubPath(long))
      os.symlink(dir / "via", dir)
      assertEquals(Posix.openDir((dir / "nope").toString), Left("No such file or directory"))
      assertEquals(Posix.openDir((dir / "f").toString), Left("Not a directory"))
      // the directory itself is reached like a plain path, through a symlink too
      Posix.close(Posix.openDir((dir / "via").toString).fold(fail(_), identity))
      val fd = Posix.openDir(dir.toString).fold(fail(_), identity)
      try
        def kind(name: String) =
          Posix.statAt(fd, name).map(st => (st.isDir, st.isFile, st.isSymlink)).fold(fail(_), identity)
        assertEquals(kind("f"), (false, true, false))
        assertEquals(kind("sub"), (true, false, false))
        assertEquals(kind("link"), (false, false, true))
        assert(Posix.canReadAt(fd, "f", search = false))
        assert(Posix.canReadAt(fd, "sub", search = true))
        assert(!Posix.canReadAt(fd, "nope", search = false))
        assertEquals(Posix.readLinkAt(fd, "link", 1L), Some("f"))
        // a size that is too small, as /proc gives it, still reads the whole target
        assertEquals(Posix.readLinkAt(fd, "long", 0L), Some(long))
        assertEquals(Posix.readLinkAt(fd, "f", 3L), None)
      finally Posix.close(fd)
    finally os.remove.all(dir)

  test("listDir is not misled by the errno of an earlier failure"):
    val dir = os.temp.dir(prefix = "owl-posix", deleteOnExit = false)
    try
      os.write(dir / "a", "x")
      val top = Posix.statAt(Posix.AtCwd, dir.toString).fold(fail(_), identity)
      val fd = Posix.openDirAt(Posix.AtCwd, dir.toString, top).fold(fail(_), identity)
      try
        // leaves errno at ENOENT, which readdir does not clear at the end of the directory
        assertEquals(Posix.statAt(fd, "nope"), Left("No such file or directory"))
        assertEquals(Posix.listDir(fd), Right(Vector("a")))
      finally Posix.close(fd)
    finally os.remove.all(dir)

  test("listDir and eachName stop reading the directory once told to"):
    val dir = os.temp.dir(prefix = "owl-posix", deleteOnExit = false)
    try
      for i <- 1 to 5 do os.write(dir / s"f$i", "x")
      def opened[A](read: Int => A): A =
        val fd = Posix.openDir(dir.toString).fold(fail(_), identity)
        try read(fd)
        finally Posix.close(fd)
      var asked = 0
      val partial = opened(Posix.listDir(_, () => { asked += 1; asked >= 2 }))
      assertEquals((partial.map(_.length), asked), (Right(2), 2))
      var seen = 0
      assertEquals(opened(Posix.eachName(_) { _ => seen += 1; seen < 3 }), Right(()))
      assertEquals(seen, 3)
      assertEquals(opened(Posix.listDir(_)).map(_.length), Right(5))
    finally os.remove.all(dir)

  test("getuid is the real uid of /proc/self/status"):
    val status = ProcParse.parseStatus(os.read(os.root / "proc" / "self" / "status"))
    assertEquals(status.map(_.uid), Right(Posix.getuid()))

  test("pageSize is a power of two of at least 4 KiB"):
    val size = Posix.pageSize()
    assert(size >= 4096 && (size & (size - 1)) == 0, size.toString)

  test("kill sends signals and explains why it can't"):
    assertEquals((Posix.SIGTERM, Posix.SIGKILL), (15, 9))
    // signal 0 checks that the process exists and may be signalled, without sending anything
    assertEquals(Posix.kill(unistd.getpid(), 0), Right(()))
    // far above any pid_max, so no such process can exist
    assertEquals(Posix.kill(1 << 30, 0), Left("no such process"))
    assertEquals(Posix.kill(0, Posix.SIGTERM), Left("invalid process id 0"))
    assertEquals(Posix.kill(-1, Posix.SIGKILL), Left("invalid process id -1"))

  test("kill sends nothing if the check fails once the process is pinned"):
    var checks = 0
    assertEquals(Posix.kill(unistd.getpid(), 0, () => { checks += 1; false }), Left("the process has ended"))
    assertEquals(Posix.kill(unistd.getpid(), 0, () => { checks += 1; true }), Right(()))
    assertEquals(Posix.kill(1 << 30, 0, () => { checks += 1; false }), Left("the process has ended"))
    assertEquals(checks, 3)

  test("kill holds a pidfd of the process while it runs the check"):
    def pidfds = os
      .list(os.root / "proc" / "self" / "fd")
      .count(fd =>
        scala.util.Try(java.nio.file.Files.readSymbolicLink(fd.toNIO).toString).toOption.contains("anon_inode:[pidfd]")
      )
    val before = pidfds
    var during = -1
    assertEquals(Posix.kill(unistd.getpid(), 0, () => { during = pidfds; true }), Right(()))
    assertEquals((during, pidfds), (before + 1, before))

  test("kill reports another user's process as permission denied"):
    val initUid = ProcParse.parseStatus(os.read(os.root / "proc" / "1" / "status")).map(_.uid)
    assume(!Posix.isRoot && initUid == Right(0), "needs a non-root user and init running as root")
    assertEquals(Posix.kill(1, 0), Left("permission denied"))

  test("affinityMask gives the cores of Cpus_allowed_list"):
    val mask = Posix.affinityMask(unistd.getpid()).getOrElse(fail("no affinity mask"))
    val status = ProcParse.parseStatus(os.read(os.root / "proc" / "self" / "status"))
    assertEquals(Right(Affinity.fromMask(mask)), status.map(_.cpusAllowed))
    assertEquals(Posix.affinityMask(1 << 30), None)

  test("SIGWINCH sets the resize flag once"):
    Posix.installResizeHandler()
    assert(!Posix.takeResize())
    assertEquals(libc.signal.raise(Posix.SIGWINCH), 0)
    assert(Posix.takeResize())
    assert(!Posix.takeResize())

  test("the SIGWINCH handler restarts interrupted reads, so a resize can't break the input thread"):
    Posix.installResizeHandler()
    // posixlib's sigaction struct is smaller than glibc's (152 bytes on Linux x86-64 and arm64), so read the flags
    // from a large enough buffer: sa_flags follows the 8-byte handler and the 128-byte signal mask
    val old = stackalloc[Byte](256)
    assertEquals(signal.sigaction(Posix.SIGWINCH, null, old.asInstanceOf[Ptr[signal.sigaction]]), 0)
    val flags = !(old + 136).asInstanceOf[Ptr[CInt]]
    assert((flags & signal.SA_RESTART) != 0, s"sa_flags = 0x${flags.toHexString}")

  test("the signals that ask to end owl only record the signal, so the loop can restore the terminal"):
    Posix.installTerminationHandlers()
    assertEquals(Posix.terminationSignal(), 0)
    val others = List(signal.SIGUSR1, signal.SIGUSR2, signal.SIGALRM, signal.SIGVTALRM, signal.SIGPROF)
    val limits = List(signal.SIGXCPU, signal.SIGXFSZ, 16, 29, 30, 34, 64)
    for sig <- List(libc.signal.SIGINT, signal.SIGHUP, signal.SIGQUIT) ++ others ++ limits do
      val old = stackalloc[Byte](256)
      assertEquals(signal.sigaction(sig, null, old.asInstanceOf[Ptr[signal.sigaction]]), 0)
      assert(!(old.asInstanceOf[Ptr[CVoidPtr]]) != null, s"no handler for signal $sig")
    // a second signal would end the test run, so raise only one
    assertEquals(libc.signal.raise(Posix.SIGTERM), 0)
    assertEquals(Posix.terminationSignal(), Posix.SIGTERM)

  test("SIGTSTP has a handler that restores the terminal, and SIGCONT sets the resume flag once"):
    Posix.installTerminationHandlers()
    Posix.installStopHandlers()
    for sig <- List(signal.SIGTSTP, signal.SIGCONT) do
      val old = stackalloc[Byte](256)
      assertEquals(signal.sigaction(sig, null, old.asInstanceOf[Ptr[signal.sigaction]]), 0)
      assert(!(old.asInstanceOf[Ptr[CVoidPtr]]) != null, s"no handler for signal $sig")
    assert(!Posix.takeResume())
    // a SIGTSTP would stop the test run, so raise only the SIGCONT
    assertEquals(libc.signal.raise(signal.SIGCONT), 0)
    assert(Posix.takeResume())
    assert(!Posix.takeResume())

  test("SIGPIPE is ignored, so a write to a closed pipe can't end owl with the terminal still raw"):
    Posix.installTerminationHandlers()
    val old = stackalloc[Byte](256)
    assertEquals(signal.sigaction(Posix.SIGPIPE, null, old.asInstanceOf[Ptr[signal.sigaction]]), 0)
    assertEquals(!(old.asInstanceOf[Ptr[CVoidPtr]]), CFuncPtr.toPtr(libc.signal.SIG_IGN))
    // with the default action this would end the test run
    assertEquals(libc.signal.raise(Posix.SIGPIPE), 0)

  private val TerminalRestore = "\u001b[0m\u001b[?25h\u001b[?2004l\u001b[?1049l"

  /** Runs `child` in a forked copy of this process, with standard output and standard error on a pipe, and gives its
    * wait status and output. The fork has only this thread, so a collection would wait forever for the others: `child`
    * must not allocate, and an alarm ends a child that hangs anyway. The fork makes no core dump.
    */
  private def forked(child: () => Unit): (Int, String) =
    val fds = stackalloc[CInt](2)
    assertEquals(unistd.pipe(fds), 0)
    val noCore = stackalloc[resource.rlimit]()
    noCore.rlim_cur = 0.toCSize
    noCore.rlim_max = 0.toCSize
    val pid = unistd.fork()
    if pid == 0 then
      resource.setrlimit(resource.RLIMIT_CORE, noCore)
      libc.signal.signal(signal.SIGALRM, libc.signal.SIG_DFL)
      unistd.alarm(30.toUInt)
      unistd.dup2(fds(1), 1)
      unistd.dup2(fds(1), 2)
      try child()
      finally unistd._exit(99)
    unistd.close(fds(1))
    val out = java.io.ByteArrayOutputStream()
    val buf = stackalloc[Byte](4096)
    var n = unistd.read(fds(0), buf, 4096.toCSize)
    while n > 0 do
      for i <- 0 until n do out.write(buf(i).toInt)
      n = unistd.read(fds(0), buf, 4096.toCSize)
    unistd.close(fds(0))
    val status = stackalloc[CInt]()
    assertEquals(syswait.waitpid(pid, status, 0), pid)
    (!status, out.toString("ISO-8859-1"))

  private def occurrences(text: String, part: String): Int = text.sliding(part.length).count(_ == part)

  test("a crash signal in a terminal session restores the terminal once and still ends owl with that signal"):
    Posix.installTerminationHandlers()
    for sig <- List(
        libc.signal.SIGABRT,
        signal.SIGBUS,
        libc.signal.SIGFPE,
        libc.signal.SIGILL,
        signal.SIGSYS,
        signal.SIGTRAP
      )
    do
      val (status, out) = forked: () =>
        Posix.armCrashRestore()
        libc.signal.raise(sig)
      assert(syswait.WIFSIGNALED(status), s"signal $sig: status $status")
      assertEquals(syswait.WTERMSIG(status), sig)
      assertEquals(out, TerminalRestore, s"signal $sig")

  test("a second signal that asks to end owl restores the terminal and ends owl with that signal"):
    Posix.installTerminationHandlers()
    val (status, out) = forked: () =>
      libc.signal.raise(Posix.SIGTERM)
      libc.signal.raise(Posix.SIGTERM)
    assert(syswait.WIFSIGNALED(status), s"status $status")
    assertEquals(syswait.WTERMSIG(status), Posix.SIGTERM)
    assertEquals(out, TerminalRestore)

  test("exit in a terminal session restores the terminal once, as the runtime exits when the heap is full"):
    Posix.installTerminationHandlers()
    val (status, out) = forked: () =>
      Posix.armCrashRestore()
      libc.stdlib.exit(3)
    assert(syswait.WIFEXITED(status), s"status $status")
    assertEquals(syswait.WEXITSTATUS(status), 3)
    assertEquals(occurrences(out, TerminalRestore), 1, out)

  test("a segmentation fault in a terminal session restores the terminal through the runtime's own handler"):
    Posix.installTerminationHandlers()
    val (_, out) = forked: () =>
      Posix.armCrashRestore()
      // not null, which Scala Native checks and throws for
      !fromRawPtr[CInt](castLongToRawPtr(4096L)) = 1
    assertEquals(occurrences(out, TerminalRestore), 1, out)

  test("after the terminal session neither a crash nor exit writes to the terminal again"):
    Posix.installTerminationHandlers()
    val (exited, exitOut) = forked: () =>
      Posix.armCrashRestore()
      Posix.disarmCrashRestore()
      libc.stdlib.exit(3)
    assertEquals(syswait.WEXITSTATUS(exited), 3)
    assertEquals(exitOut, "")
    val (crashed, crashOut) = forked: () =>
      libc.signal.raise(libc.signal.SIGABRT)
    assert(syswait.WIFSIGNALED(crashed), s"status $crashed")
    assertEquals(crashOut, "")

  /** A write that writes the first half of the bytes and then fails, like a disk that fills up. */
  private def failHalfway(fd: Int, bytes: Array[Byte]): Either[String, Unit] =
    Posix.writeAll(fd, bytes.take(bytes.length / 2)).flatMap(_ => Left("No space left on device"))

  private val script = Integer.parseInt("744", 8)

  /** Runs `body` with the umask `mask`. */
  private def withUmask[A](mask: String)(body: => A): A =
    val old = stat.umask(Integer.parseInt(mask, 8).toUInt)
    try body
    finally stat.umask(old)

  test("createFile keeps to the umask for group and others, but sets the owner's bits whatever it says"):
    withTempDir { tmp =>
      val modes = List("022" -> "rwxr--r--", "077" -> "rwx------", "777" -> "rwx------", "004" -> "rwxr-----")
      for ((mask, shown), i) <- modes.zipWithIndex do
        val f = tmp / s"f$i"
        withUmask(mask):
          assertEquals(Posix.createFile(f.toString, script, "x".getBytes), Right(()), mask)
        assertEquals(os.perms(f).toString, shown, mask)
        assertEquals(os.read(f), "x", mask)
    }

  test("createFile removes the file again when the write fails partway"):
    withTempDir { tmp =>
      val f = tmp / "f"
      val result = Posix.createFile(f.toString, Integer.parseInt("644", 8), "rm -f -- '/a'\n".getBytes, failHalfway)
      assertEquals(result, Left(Posix.CreateError.Failed("No space left on device")))
      assert(!os.exists(f, followLinks = false))
    }

  test("createFile says when it can't remove the file again"):
    assume(!Posix.isRoot, "root ignores file permissions")
    withTempDir { tmp =>
      val f = tmp / "f"
      def lockAndFail(fd: Int, bytes: Array[Byte]) =
        os.perms.set(tmp, "r-x------")
        failHalfway(fd, bytes)
      val result = Posix.createFile(f.toString, script, "rm -f -- '/a'\n".getBytes, lockAndFail)
      assertEquals(result, Left(Posix.CreateError.LeftBehind("Permission denied")))
    }

  test("createFile removes the file again and fails when the file system doesn't keep what it should"):
    withTempDir { tmp =>
      val f = tmp / "f"
      assertEquals(
        Posix.createFile(f.toString, script, "x".getBytes, Posix.writeAll, (_, _) => false),
        Left(Posix.CreateError.NotKept)
      )
      assert(!os.exists(f, followLinks = false))
    }

  test("keepsOwnerAndMode wants this user alone as the owner, nobody else writing, and the owner's bits"):
    def st(uid: Int = Posix.getuid(), mode: String = "744", nlink: Long = 1L) =
      Posix.FileStat(1L, 2L, false, 0L, true, false, uid, Integer.parseInt("100" + mode, 8), nlink)
    assert(Posix.keepsOwnerAndMode(st(), script))
    assert(Posix.keepsOwnerAndMode(st(mode = "700"), script), "the umask may take from group and others")
    assert(!Posix.keepsOwnerAndMode(st(uid = Posix.getuid() + 1), script), "another owner")
    assert(!Posix.keepsOwnerAndMode(st(nlink = 2L), script), "another hard link")
    assert(!Posix.keepsOwnerAndMode(st(mode = "777"), script), "a file system that shows 0777")
    assert(!Posix.keepsOwnerAndMode(st(mode = "764"), script), "writable by the group")
    assert(!Posix.keepsOwnerAndMode(st(mode = "746"), script), "writable by others")
    assert(!Posix.keepsOwnerAndMode(st(mode = "644"), script), "the owner can't run it")

  test("realPath resolves every symlink, and says why it can't for a path that is not there"):
    withTempDir { tmp =>
      val real = Posix.realPath(tmp.toString).fold(fail(_), identity)
      os.makeDir(tmp / "real")
      os.symlink(tmp / "link", tmp / "real")
      assertEquals(Posix.realPath((tmp / "link").toString), Right(s"$real/real"))
      assertEquals(Posix.realPath((tmp / "gone").toString), Left("No such file or directory"))
    }

  test("appendFile cuts a write that fails partway, so the file keeps exactly its earlier bytes"):
    withTempDir { tmp =>
      val f = tmp / "f"
      assertEquals(Posix.createFile(f.toString, script, "#!/usr/bin/env bash\n".getBytes), Right(()))
      val before = os.read.bytes(f).toSeq
      val result = Posix.appendFile(f.toString, "rm -f -- '/home/u/it'\\''s'\n".getBytes, failHalfway)
      assertEquals(result, Left(Posix.AppendError.Failed("No space left on device")))
      assertEquals(os.read.bytes(f).toSeq, before)
      assertEquals(Posix.appendFile(f.toString, "set -u\n".getBytes), Right(()))
      assertEquals(os.read(f), "#!/usr/bin/env bash\nset -u\n")
    }

  test("appendFile says the file is gone if it is removed right after the open"):
    withTempDir { tmp =>
      val f = tmp / "f"
      assertEquals(Posix.createFile(f.toString, script, "x\n".getBytes), Right(()))
      assertEquals(
        Posix.appendFile(f.toString, "y\n".getBytes, Posix.writeAll, () => os.remove(f)),
        Left(Posix.AppendError.Missing)
      )
    }

  test("appendFile refuses a file swapped in right after the open, and writes to neither file"):
    withTempDir { tmp =>
      val f = tmp / "f"
      assertEquals(Posix.createFile(f.toString, script, "old\n".getBytes), Right(()))
      def swap(): Unit =
        os.move(f, tmp / "old")
        assertEquals(Posix.createFile(f.toString, script, "new\n".getBytes), Right(()))
      assertEquals(
        Posix.appendFile(f.toString, "y\n".getBytes, Posix.writeAll, () => swap()),
        Left(Posix.AppendError.NotRegular)
      )
      assertEquals(os.read(f), "new\n")
      assertEquals(os.read(tmp / "old"), "old\n")
    }

  test("appendFile says when what it wrote can't be cut off again"):
    withTempDir { tmp =>
      val f = tmp / "f"
      assertEquals(Posix.createFile(f.toString, script, "#!/usr/bin/env bash\n".getBytes), Right(()))
      // the descriptor is closed under the cut-back, as a file system gone read-only would refuse it
      def failAndClose(fd: Int, bytes: Array[Byte]) =
        val written = failHalfway(fd, bytes)
        Posix.close(fd)
        written
      assert(
        Posix.appendFile(f.toString, "rm -f -- '/a'\n".getBytes, failAndClose) match
          case Left(Posix.AppendError.Damaged(_)) => true
          case _                                  => false
      )
    }

  test("appendFile starts on a new line if the file has no final newline, and cuts that back too"):
    withTempDir { tmp =>
      val f = tmp / "f"
      assertEquals(Posix.createFile(f.toString, script, "last".getBytes), Right(()))
      assert(Posix.appendFile(f.toString, "more\n".getBytes, failHalfway).isLeft)
      assertEquals(os.read(f), "last")
      assertEquals(Posix.appendFile(f.toString, "next\n".getBytes), Right(()))
      assertEquals(Posix.appendFile(f.toString, "then\n".getBytes), Right(()))
      assertEquals(os.read(f), "last\nnext\nthen\n")
    }
