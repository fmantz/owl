// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import owl.testkit.FakeProcSource
import owl.testkit.FakeProcSource.{cpu1, cpu2, mem, proc}

class ProcCalcSuite extends munit.FunSuite:
  private val users = Map(0 -> "root", 33 -> "www-data", 1000 -> "alice")
  private val pageSize = 4096L
  // 2 048 000 pages of 4 KiB are all of the fixture's 8 192 000 kB, so 20 480 pages are 1%
  private val totalMem = mem.memTotal

  private val prev = Snapshot(
    cpu1,
    mem,
    Vector(
      proc(1, "systemd", uid = 0, ticks = 1000, rssPages = 3000, cmdline = Some("/sbin/init splash")),
      proc(100, "nginx", uid = 33, ticks = 500, rssPages = 20480),
      proc(200, "owl", ticks = 100, rssPages = 204800, threads = 4, core = 2),
      proc(300, "gone", ticks = 5),
      proc(500, "reused", ticks = 1000, startTime = 100)
    ),
    users
  )

  // the cpu samples are 800 jiffies apart on 4 cores, so 200 jiffies of one process are one full core
  private val cur = Snapshot(
    cpu2,
    mem,
    Vector(
      proc(1, "systemd", uid = 0, ticks = 1000, rssPages = 3000, cmdline = Some("/sbin/init splash")),
      proc(100, "nginx", uid = 33, ticks = 700, rssPages = 20480),
      proc(200, "owl", ticks = 150, rssPages = 204800, threads = 4, core = 2),
      proc(400, "kworker/0:1", uid = 0, ticks = 20, cmdline = Some("")),
      proc(500, "reused", ticks = 30, startTime = 900),
      proc(600, "python3", uid = 1234, ticks = 5000, cmdline = Some("/usr/bin/python3 /opt/Backup.py"))
    ),
    users
  )

  private def rows(before: Option[Snapshot] = Some(prev), now: Snapshot = cur) =
    ProcCalc.processes(before, now, pageSize, totalMem, ncpu = 4)

  private def row(pid: Int, all: Vector[ProcRow] = rows()): ProcRow =
    all.find(_.pid == pid).getOrElse(fail(s"no row for pid $pid"))

  test("CPU% is the CPU time since the last snapshot in percent of one core"):
    assertEquals(row(100).cpu, 100.0)
    assertEquals(row(200).cpu, 25.0)
    assertEquals(row(1).cpu, 0.0)

  test("a new process, or a reused pid, counts all its CPU time; a busy one is capped at all cores"):
    assertEquals(row(400).cpu, 10.0)
    assertEquals(row(500).cpu, 15.0)
    assertEquals(row(600).cpu, 400.0)

  test("the first snapshot, or the same one twice, gives 0 CPU% for everything"):
    assertEquals(rows(before = None).map(_.cpu).distinct, Vector(0.0))
    assertEquals(rows(before = Some(cur)).map(_.cpu).distinct, Vector(0.0))

  test("RSS is in bytes and MEM% is its share of the memory"):
    assertEquals(row(200).rssBytes, 204800L * 4096)
    assertEqualsDouble(row(200).memPercent, 10.0, 1e-9)
    assertEqualsDouble(row(100).memPercent, 1.0, 1e-9)
    assertEquals(ProcCalc.processes(None, cur, pageSize, 0L, 4).map(_.memPercent).distinct, Vector(0.0))

  test("a row carries the user, command, threads, last core and allowed cores"):
    val owl = row(200)
    assertEquals(
      (owl.user, owl.uid, owl.name, owl.threads, owl.lastCore, owl.allowedCores),
      ("alice", 1000, "owl", 4, 2, "0-3")
    )
    assertEquals(row(1).command, "/sbin/init splash")
    assertEquals(row(400).command, "[kworker/0:1]")
    assertEquals(row(600).user, "1234")

  test("a process gone since the last snapshot has no row; the rows keep the snapshot's order"):
    assertEquals(rows().map(_.pid), Vector(1, 100, 200, 400, 500, 600))

  test("the fake source gives its snapshots in turn, so a vanished pid drops out"):
    val src = FakeProcSource(Vector(prev, cur))
    val first = src.snapshot().toOption
    val second = src.snapshot().getOrElse(fail("no second snapshot"))
    assert(!ProcCalc.processes(first, second, pageSize, totalMem, 4).exists(_.pid == 300))
    assertEquals(src.snapshot(), Right(cur), "the last snapshot repeats")
    assertEquals(src.calls, 3)
    assert(FakeProcSource(Vector.empty).snapshot().isLeft)
    assertEquals(src.threads(300, 0, 10), Left("no process 300"))

  test("sorting by CPU puts the busiest first, equal ones by pid"):
    assertEquals(ProcCalc.sort(rows(), SortKey.Cpu).map(_.pid), Vector(600, 100, 200, 500, 400, 1))
    assertEquals(ProcCalc.sort(rows(before = None), SortKey.Cpu).map(_.pid), Vector(1, 100, 200, 400, 500, 600))

  test("sorting by memory puts the biggest RSS first, equal ones by pid"):
    assertEquals(ProcCalc.sort(rows(), SortKey.Mem).map(_.pid), Vector(200, 100, 1, 400, 500, 600))
    assertEquals(SortKey.values.map(_.label).toList, List("CPU", "MEM"))

  test("the uid filter keeps only that user's processes"):
    assertEquals(ProcCalc.ownedBy(rows(), 1000).map(_.pid), Vector(200, 500))
    assertEquals(ProcCalc.ownedBy(rows(), 4242), Vector.empty)

  test("search matches name or command line, ignoring case"):
    assertEquals(ProcCalc.matching(rows(), "NGI").map(_.pid), Vector(100))
    assertEquals(ProcCalc.matching(rows(), "backup").map(_.pid), Vector(600))
    assertEquals(ProcCalc.matching(rows(), "kworker").map(_.pid), Vector(400))
    assertEquals(ProcCalc.matching(rows(), "").size, 6)
    assertEquals(ProcCalc.matching(rows(), "zzz"), Vector.empty)

  test("view filters and searches together, keeping the order of the rows"):
    val byCpu = ProcCalc.sort(rows(), SortKey.Cpu)
    val byMem = ProcCalc.sort(rows(), SortKey.Mem)
    assertEquals(ProcCalc.view(byCpu, Some(1000), "").map(_.pid), Vector(200, 500))
    assertEquals(ProcCalc.view(byMem, None, "E").map(_.pid), Vector(1, 400, 500))
    assertEquals(ProcCalc.view(byCpu, None, "E").map(_.pid), Vector(500, 400, 1))
    assertEquals(ProcCalc.view(rows(), None, "").map(_.pid), rows().map(_.pid), "the rows are not sorted again")
    assertEquals(ProcCalc.view(byCpu, Some(0), "python"), Vector.empty)

  test("the search text is the name and the command line in lower case; a term does not span both"):
    assertEquals(row(600).searchText, "python3\u0000/usr/bin/python3 /opt/backup.py")
    assertEquals(ProcCalc.matching(rows(), "systemd/sbin"), Vector.empty)

  test("the listing holds the sorted rows and the core usage of the sample"):
    val byMem = ProcCalc.listing(Some(prev), cur, pageSize, SortKey.Mem, withSearchText = true)
    assertEquals((byMem.snapshot, byMem.before, byMem.sort), (cur, Some(prev), SortKey.Mem))
    assertEquals(byMem.rows.map(_.pid), Vector(200, 100, 1, 400, 500, 600))
    assertEquals(byMem.usage, CpuCalc.coreUsage(prev.cpu, cur.cpu))
    assertEquals(byMem.rows.head.searchText, "owl\u0000owl")

  test("the listing of a first sample has no CPU figures yet"):
    val first = ProcCalc.listing(None, cur, pageSize, SortKey.Cpu, withSearchText = false)
    assertEquals(first.rows.map(_.cpu).distinct, Vector(0.0))
    assertEquals(first.rows.map(_.pid), Vector(1, 100, 200, 400, 500, 600))
    assertEquals(first.usage, CpuUsage(0.0, cur.cpu.cores.map(c => CoreUsage(c.core, 0.0))))

  test("rows with the same affinity share its formatted list, which is made once per mask"):
    val other = proc(700, "pinned")
    val pinned = other.copy(status = other.status.copy(cpusAllowed = Set(1, 3)))
    val all = rows(now = cur.copy(procs = cur.procs :+ pinned))
    assertEquals(row(700, all).allowedCores, "1,3")
    assertEquals(row(1, all).allowedCores, "0-3")
    assert(row(1, all).allowedCores eq row(200, all).allowedCores)
