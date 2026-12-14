// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import scala.scalanative.posix.unistd

import owl.sys.Posix
import owl.testkit.Fixtures
import owl.testkit.TempDirs.withTempDir

class ProcSourceSuite extends munit.FunSuite:
  /** A small `/proc` in `root`: tmux (2841) with two threads and `(a) b)` (4242) without a command line. */
  private def fakeProc(root: os.Path): Unit =
    os.write(root / "stat", Fixtures.read("proc/stat_1"))
    os.write(root / "meminfo", Fixtures.read("proc/meminfo"))
    os.write(root / "2841" / "stat", Fixtures.read("proc/pid_stat"), createFolders = true)
    os.write(root / "2841" / "status", Fixtures.read("proc/pid_status"))
    os.write(root / "2841" / "cmdline", Fixtures.read("proc/cmdline"))
    os.write(root / "2841" / "task" / "2841" / "stat", Fixtures.read("proc/pid_stat"), createFolders = true)
    val worker = Fixtures.read("proc/pid_stat").replace("2841 (tmux: server)", "2843 (tmux: worker)")
    os.write(root / "2841" / "task" / "2843" / "stat", worker.replace(" 17 1 0 ", " 17 3 0 "), createFolders = true)
    os.write(root / "4242" / "stat", Fixtures.read("proc/pid_stat_parens"), createFolders = true)
    os.write(root / "4242" / "status", "Name:\ta) b\nUid:\t0\t0\t0\t0\nCpus_allowed_list:\t1\n")
    os.write(root / "4242" / "cmdline", "")
    os.write(root / "passwd", Fixtures.read("proc/passwd"))
    os.makeDir.all(root / "sys" / "kernel")
    os.write(root / "uptime", "100.0 200.0\n")

  private def source(root: os.Path, affinity: Int => Option[Set[Int]] = _ => None) =
    ProcFsSource(root, root / "passwd", affinity)

  test("snapshot reads the cpu times, the memory and every process"):
    withTempDir { root =>
      fakeProc(root)
      val snap = source(root).snapshot().getOrElse(fail("no snapshot"))
      assertEquals(snap.cpu.cores.size, 4)
      assertEquals(snap.mem.memTotal, 8192000L * 1024)
      assertEquals(snap.procs.map(_.pid), Vector(2841, 4242))
      val tmux = snap.procs.head
      assertEquals((tmux.stat.comm, tmux.status.uid, tmux.cmdline), ("tmux: server", 1000, "tmux new -s my session"))
      assertEquals(tmux.status.cpusAllowed, Set(0, 1, 2, 3, 5))
      assertEquals(snap.procs(1).stat.comm, "a) b")
      assertEquals(snap.procs(1).cmdline, "")
      assertEquals(snap.users.get(1000), Some("alice"))
    }

  test("a process that ends while it is read is left out"):
    withTempDir { root =>
      fakeProc(root)
      // the kernel removes /proc/<pid> while owl walks it: here 77 lost its status, 78 is a bare directory
      os.write(root / "77" / "stat", Fixtures.read("proc/pid_stat").replace("2841", "77"), createFolders = true)
      os.makeDir(root / "78")
      os.write(root / "79" / "stat", "79 (half", createFolders = true)
      os.write(root / "79" / "status", "Uid:\t0\n")
      os.write(root / "79" / "cmdline", "")
      assertEquals(source(root).snapshot().map(_.procs.map(_.pid)), Right(Vector(2841, 4242)))
    }

  test("the affinity syscall wins over Cpus_allowed_list, which is the fallback"):
    withTempDir { root =>
      fakeProc(root)
      val snap = source(root, pid => Option.when(pid == 4242)(Set(6, 7))).snapshot().getOrElse(fail("no snapshot"))
      assertEquals(
        snap.procs.map(p => p.pid -> p.status.cpusAllowed),
        Vector(2841 -> Set(0, 1, 2, 3, 5), 4242 -> Set(6, 7))
      )
    }

  test("snapshot fails only without /proc/stat or /proc/meminfo; without passwd the users are unknown"):
    withTempDir { root =>
      fakeProc(root)
      os.remove(root / "passwd")
      assertEquals(source(root).snapshot().map(_.users), Right(Map.empty[Int, String]))
      os.write.over(root / "meminfo", "nothing\n")
      assertEquals(source(root).snapshot().map(_.procs), Left("no MemTotal in /proc/meminfo"))
      os.remove(root / "stat")
      assertEquals(
        source(root).snapshot().map(_.procs),
        Left(s"cannot read ${root / "stat"}: No such file or directory")
      )
    }

  test("threads lists a process's tids with the core each one last ran on"):
    withTempDir { root =>
      fakeProc(root)
      val threads = Vector(ThreadInfo(2841, "tmux: server", 1), ThreadInfo(2843, "tmux: worker", 3))
      assertEquals(source(root).threads(2841, 0, 10), Right(ThreadPage(2, 0, threads)))
      assertEquals(source(root).threads(9, 0, 10), Left("no process 9"))
    }

  test("threads reads only the rows asked for, and a thread that ended gives its row to the next one"):
    withTempDir { root =>
      fakeProc(root)
      val task = root / "2841" / "task"
      def stat(tid: Int) = Fixtures.read("proc/pid_stat").replace("2841 (tmux: server)", s"$tid (t$tid)")
      for tid <- 3000 to 3004 do os.write(task / tid.toString / "stat", stat(tid), createFolders = true)
      def tids(first: Int, count: Int) =
        source(root).threads(2841, first, count).map(p => (p.total, p.first, p.rows.map(_.tid)))
      // 2841, 2843 and 3000 to 3004
      os.remove.all(task / "3004" / "stat")
      assertEquals(tids(1, 2), Right((7, 1, Vector(2843, 3000))))
      assertEquals(tids(3, 2), Right((7, 3, Vector(3001, 3002))))
      os.remove.all(task / "3001")
      assertEquals(tids(2, 2), Right((6, 2, Vector(3000, 3002))), "3001 is not listed any more")
      os.remove.all(task / "3002" / "stat")
      assertEquals(tids(2, 2), Right((6, 2, Vector(3000, 3003))), "3002 ended between the listing and the read")
      assertEquals(tids(5, 2), Right((5, 4, Vector(3003))), "the list ends early as the unreadable ones ended")
      assertEquals(tids(50, 1), Right((5, 5, Vector.empty)), "only 3004 is left at the end, and it has ended")
    }

  test("the user names are parsed again only after the mtime of passwd changed"):
    withTempDir { root =>
      fakeProc(root)
      val src = source(root)
      def users = src.snapshot().map(_.users.get(1000))
      assertEquals(users, Right(Some("alice")))
      val mtime = os.mtime(root / "passwd")
      os.write.over(root / "passwd", "bob:x:1000:1000::/home/bob:/bin/sh\n")
      os.mtime.set(root / "passwd", mtime)
      assertEquals(users, Right(Some("alice")), "same mtime: known already")
      os.mtime.set(root / "passwd", mtime + 5000)
      assertEquals(users, Right(Some("bob")))
      os.remove(root / "passwd")
      assertEquals(users, Right(None))
      os.write(root / "passwd", "carol:x:1000:1000::/home/carol:/bin/sh\n")
      assertEquals(users, Right(Some("carol")))
    }

  test("a process whose command line doesn't answer keeps its last one, and isn't waited for again until it answers"):
    withTempDir { root =>
      fakeProc(root)
      val src = ProcFsSource(root, root / "passwd", _ => None, cmdlineTimeout = 1000L)
      def cmdlines = src.snapshot().map(_.procs.map(_.cmdline))
      def timed[A](read: => A): (A, Long) =
        val started = System.nanoTime()
        val a = read
        (a, (System.nanoTime() - started) / 1000000L)
      val last = Right(Vector("tmux new -s my session", ""))
      assertEquals(cmdlines, last)
      // like a process stuck in the kernel: the read of 2841's command line waits for the writer, for 4 s
      val fifo = root / "2841" / "cmdline"
      os.remove(fifo)
      os.proc("mkfifo", fifo.toString).call()
      val writer = os.proc("sh", "-c", s"exec 3> '$fifo'; sleep 4; printf 'tmux\\0late\\0' >&3").spawn()
      val (first, firstMillis) = timed(cmdlines)
      assertEquals(first, last, "the command line of the last snapshot")
      assert(firstMillis >= 900 && firstMillis < 3000, s"waited $firstMillis ms")
      val (again, againMillis) = timed(cmdlines)
      assertEquals(again, last)
      assert(againMillis < 500, s"waited $againMillis ms for a read that hangs still")
      writer.join()
      os.remove(fifo)
      os.write(fifo, "tmux\u0000attach\u0000")
      // once the hanging read returned, 2841 is read again
      val deadline = System.nanoTime() + 5000000000L
      while cmdlines == last && System.nanoTime() < deadline do Thread.sleep(20)
      assertEquals(cmdlines, Right(Vector("tmux attach", "")))
    }

  test("startTime reads when a process started from its stat, and None for a pid without one"):
    withTempDir { root =>
      fakeProc(root)
      assertEquals(List(2841, 4242, 9).map(source(root).startTime), List(Some(156855L), Some(200000L), None))
    }

  test("the real /proc holds this process, with its uid, affinity and threads"):
    val pid = unistd.getpid()
    val snap = ProcFsSource().snapshot().getOrElse(fail("no snapshot of /proc"))
    assert(snap.cpu.cores.nonEmpty)
    assert(snap.mem.memTotal > 0)
    val self = snap.procs.find(_.pid == pid).getOrElse(fail(s"pid $pid missing"))
    assertEquals(self.status.uid, Posix.getuid())
    assert(self.status.cpusAllowed.nonEmpty)
    assert(self.cmdline.nonEmpty)
    val status = ProcParse.parseStatus(os.read(os.root / "proc" / "self" / "status"))
    assertEquals(status.map(_.cpusAllowed), Right(self.status.cpusAllowed))
    val threads = ProcFsSource().threads(pid, 0, 10000).getOrElse(fail("no threads"))
    assert(threads.rows.exists(_.tid == pid), threads.toString)
    assertEquals(threads.total, threads.rows.size)
