// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import java.nio.charset.StandardCharsets

import owl.testkit.Fixtures

class ProcParseSuite extends munit.FunSuite:
  private def right[A](result: Either[String, A]): A = result.fold(err => fail(err), identity)

  test("parseStat reads the cpu line and every cpuN line"):
    val stat = right(ProcParse.parseStat(Fixtures.read("proc/stat_1")))
    assertEquals(stat.all, CpuTimes(4200, 42, 820, 31800, 220, 0, 110, 35))
    assertEquals(stat.cores.map(_.core), Vector(0, 1, 2, 3))
    assertEquals(stat.cores(3), CoreTimes(3, CpuTimes(1200, 12, 220, 7800, 70, 0, 35, 12)))
    assertEquals(stat.all.total, 37227L)
    assertEquals(stat.all.busy, 37227L - 31800 - 220)

  test("parseStat pads the columns an old kernel lacks and keeps the numbers of offline gaps"):
    val stat = right(ProcParse.parseStat("cpu  10 0 5 100\ncpu0 6 0 3 50\ncpu2 4 0 2 50\nintr 1 2\n"))
    assertEquals(stat.all, CpuTimes(10, 0, 5, 100, 0, 0, 0, 0))
    assertEquals(stat.cores.map(_.core), Vector(0, 2))

  test("parseStat explains what is wrong"):
    assertEquals(ProcParse.parseStat("intr 1 2\nctxt 5\n"), Left("no cpu line in /proc/stat"))
    assertEquals(ProcParse.parseStat("cpu 1 2 x 4\n"), Left("bad cpu line: cpu 1 2 x 4"))
    assertEquals(ProcParse.parseStat("cpu 1 2 3\n"), Left("bad cpu line: cpu 1 2 3"))
    assertEquals(ProcParse.parseStat("cpu 1 2 3 4\ncpuX 1 2 3 4\n"), Left("bad cpu line: cpuX 1 2 3 4"))
    assertEquals(ProcParse.parseStat(""), Left("no cpu line in /proc/stat"))

  test("parseMeminfo gives the figures in bytes"):
    val mem = right(ProcParse.parseMeminfo(Fixtures.read("proc/meminfo")))
    assertEquals(mem, MemInfo(8192000L * 1024, 6144000L * 1024, 2097152L * 1024, 1572864L * 1024))
    assertEquals(mem.memUsed, 2048000L * 1024)
    assertEquals(mem.swapUsed, 512L * 1024 * 1024)

  test("parseMeminfo estimates MemAvailable on old kernels and needs MemTotal"):
    val old = "MemTotal: 1000 kB\nMemFree: 100 kB\nBuffers: 20 kB\nCached: 300 kB\n"
    assertEquals(ProcParse.parseMeminfo(old), Right(MemInfo(1024000, 420 * 1024, 0, 0)))
    assertEquals(ProcParse.parseMeminfo("MemFree: 100 kB\n"), Left("no MemTotal in /proc/meminfo"))
    assertEquals(ProcParse.parseMeminfo("MemTotal: 1000 kB\n"), Left("no MemAvailable or MemFree in /proc/meminfo"))

  test("parsePidStat reads a name with a colon and a space"):
    val st = right(ProcParse.parsePidStat(Fixtures.read("proc/pid_stat")))
    assertEquals(st, PidStat(2841, "tmux: server", 'S', 257, 123, 1, 2083, 1, 156855))
    assertEquals(st.cpuTicks, 380L)

  test("parsePidStat splits after the last parenthesis, so a name may hold parentheses"):
    val st = right(ProcParse.parsePidStat(Fixtures.read("proc/pid_stat_parens")))
    assertEquals(st, PidStat(4242, "a) b", 'R', 1500, 250, 3, 5120, 3, 200000))

  test("parsePidStat rejects broken lines"):
    assert(ProcParse.parsePidStat("").isLeft)
    assert(ProcParse.parsePidStat("12 no parens S 1 2 3").isLeft)
    assert(ProcParse.parsePidStat("12 (short) S 1 2 3").isLeft)
    assert(ProcParse.parsePidStat("x (bad pid) " + "S" + " 1" * 40).isLeft)
    assertEquals(ProcParse.parsePidStat("12 (ok) S" + " 1" * 40).map(_.comm), Right("ok"))

  test("parsePidStat takes any run of whitespace between the fields, and only one letter as the state"):
    val fields = (3 to 39).map(_.toString).mkString(" \t ")
    val st = right(ProcParse.parsePidStat(s" 12 (a b)   S \t $fields\n"))
    assertEquals(st, PidStat(12, "a b", 'S', 13, 14, 19, 23, 38, 21))
    assert(ProcParse.parsePidStat(s"12 (a b) SS $fields").isLeft)
    assert(ProcParse.parsePidStat(s"12 (a b) S ${fields.replace("13", "x")}").isLeft, "utime is not a number")

  test("parseStatus takes a key only at the start of a line"):
    val faked = "Name:\tUid:\t0\nXUid:\t1\nUid:\t7\t8\t9\t10\nCpus_allowed_list:\t\t2-3\n"
    assertEquals(ProcParse.parseStatus(faked), Right(PidStatus(7, Set(2, 3))))
    assertEquals(ProcParse.parseUid("Uid:"), Left("no Uid in status"))
    assertEquals(ProcParse.parseUid("Uid:\tx\t1\n"), Left("no Uid in status"))
    assertEquals(ProcParse.parseUid("Uid:\t5"), Right(5))
    assertEquals(ProcParse.parseCpusAllowed("Name:\tCpus_allowed_list:\t1\n"), Set.empty[Int])

  test("parseStatus gives the real uid and the allowed cores"):
    assertEquals(ProcParse.parseStatus(Fixtures.read("proc/pid_status")), Right(PidStatus(1000, Set(0, 1, 2, 3, 5))))
    assertEquals(ProcParse.parseStatus("Name:\tx\nUid:\t33\t33\t33\t33\n"), Right(PidStatus(33, Set.empty)))
    assertEquals(ProcParse.parseStatus("Uid:\t7\nCpus_allowed_list:\tjunk\n"), Right(PidStatus(7, Set.empty)))
    assertEquals(ProcParse.parseStatus("Name:\tx\n"), Left("no Uid in status"))

  test("parseCmdline joins the NUL-separated arguments with spaces"):
    assertEquals(ProcParse.parseCmdline(Fixtures.read("proc/cmdline")), "tmux new -s my session")
    assertEquals(ProcParse.parseCmdline("sshd: alice [priv]\u0000\u0000\u0000"), "sshd: alice [priv]")
    assertEquals(ProcParse.parseCmdline("a\u0000\u0000b"), "a  b")
    assertEquals(ProcParse.parseCmdline("vim\u0000ö.txt\u0000".getBytes(StandardCharsets.UTF_8)), "vim ö.txt")

  test("an empty command line is a kernel thread, shown as [comm]"):
    assertEquals(ProcParse.parseCmdline(""), "")
    assertEquals(ProcParse.parseCmdline(Array.emptyByteArray), "")
    assertEquals(ProcParse.command("", "kthreadd"), "[kthreadd]")
    assertEquals(ProcParse.command("/sbin/init splash", "systemd"), "/sbin/init splash")

  test("parsePasswd maps uids to names, skipping comments and broken lines"):
    val users = ProcParse.parsePasswd(Fixtures.read("proc/passwd"))
    assertEquals(users, Map(0 -> "root", 1 -> "daemon", 33 -> "www-data", 1000 -> "alice", 65534 -> "nobody"))
    assertEquals(ProcParse.parsePasswd(""), Map.empty[Int, String])
