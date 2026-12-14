// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import scala.collection.mutable

import owl.app.*
import owl.testkit.{AppHarness, FakeFeature, FakeProcSource, MenuCheck, SyncJobs}
import owl.testkit.FakeProcSource.{cpu1, cpu2, mem, proc}
import owl.ui.{Key, Role, Style, Theme}
import owl.ui.widgets.StatusView

class ProcFeatureSuite extends munit.FunSuite:
  private val users = Map(0 -> "root", 33 -> "www-data", 1000 -> "alice")
  private val nginxCmd = "nginx: master process /usr/sbin/nginx -g daemon on; master_process on;"

  private val first = Snapshot(
    cpu1,
    mem,
    Vector(
      proc(1, "systemd", uid = 0, ticks = 1000, rssPages = 3000, cmdline = Some("/sbin/init splash")),
      proc(100, "nginx", uid = 33, ticks = 500, rssPages = 20480, threads = 2, core = 1, cmdline = Some(nginxCmd)),
      proc(200, "owl", ticks = 100, rssPages = 204800, threads = 4, core = 2, cmdline = Some("./owl --feature proc")),
      proc(300, "bash", ticks = 50, rssPages = 1200, core = 3, cmdline = Some("-bash"))
    ),
    users
  )

  // the cpu samples are 800 jiffies apart on 4 cores, so 200 ticks of one process are one busy core: nginx 100%, owl
  // 25%, the new kworker 10%, systemd 5% and bash 0%
  private val second = first.copy(
    cpu = cpu2,
    procs = Vector(
      proc(1, "systemd", uid = 0, ticks = 1010, rssPages = 3000, cmdline = Some("/sbin/init splash")),
      proc(100, "nginx", uid = 33, ticks = 700, rssPages = 20480, threads = 2, core = 1, cmdline = Some(nginxCmd)),
      proc(200, "owl", ticks = 150, rssPages = 204800, threads = 4, core = 2, cmdline = Some("./owl --feature proc")),
      proc(300, "bash", ticks = 50, rssPages = 1200, core = 3, cmdline = Some("-bash")),
      proc(400, "kworker/0:1", uid = 0, ticks = 20, cmdline = Some(""))
    )
  )

  private val nginxThreads = Vector(ThreadInfo(100, "nginx", 1), ThreadInfo(101, "nginx", 3))

  /** Records the signals sent and answers each with `result`; like `Posix.kill`, runs `pinned` and then sends nothing
    * if `same()` fails.
    */
  private final class Kills(result: Either[String, Unit] = Right(()), pinned: () => Unit = () => ()):
    val sent = mutable.ListBuffer.empty[(Int, Int)]
    def apply(pid: Int, signal: Int, same: () => Boolean): Either[String, Unit] =
      pinned()
      if !same() then Left("the process has ended")
      else
        sent += ((pid, signal))
        result

  private def source(snapshots: Vector[Snapshot] = Vector(first, second)): FakeProcSource =
    FakeProcSource(snapshots, Map(100 -> nginxThreads))

  private def module(src: ProcSource = source(), kills: Kills = Kills()): ProcFeature =
    ProcFeature(src, 1000, 200, kills.apply)

  /** The app at 100×30 with `m` as Processes, active, after two ticks, so both snapshots are taken. */
  private def harness(m: ProcFeature, ticks: Int = 2, active: FeatureId = FeatureId.Processes): AppHarness =
    val h = AppHarness.of(
      Features.modules(FakeFeature(FeatureId.Files), FakeFeature(FeatureId.Network), m),
      100,
      30,
      active
    )
    for _ <- 0 until ticks do h.tick(14, 2)
    h

  private def procs(h: AppHarness): ProcState = h.featureState[ProcState](FeatureId.Processes)
  private def pids(h: AppHarness): Vector[Int] = procs(h).rows.map(_.pid)
  private def context(h: AppHarness): UiContext = h.slot(FeatureId.Processes).context
  private def statusText(view: StatusView): Vector[String] = view.lines.map(_.text)
  private def status(h: AppHarness): Vector[String] = statusText(h.slot(FeatureId.Processes).status)

  /** The text of the menu row at `y` inside the frame, without the padding. */
  private def menuRow(h: AppHarness, y: Int): String = h.lines(y).drop(2).dropRight(1).trim

  private def jobs(cmds: Seq[Cmd]): List[String] = cmds.toList.collect {
    case Cmd.Start(key, _) => key
    case Cmd.Cancel(key)   => s"cancel:$key"
  }

  private val now = WallClock(0L, 14, 2)

  test("nothing is read before the first tick the feature is shown; then a snapshot every 2 s while shown"):
    val m = module()
    val (s0, init) = m.init
    assertEquals(init, Nil)
    assertEquals(m.onTick(s0, now, active = false)._2, Nil)
    val (loading, cmds) = m.onTick(s0, now, active = true)
    assertEquals(jobs(cmds), List(ProcFeature.SnapshotJob))
    assertEquals(m.onTick(loading, now, active = true)._2, Nil, "not while a snapshot job runs")

    val src = source()
    val h = harness(module(src), ticks = 3, active = FeatureId.Files)
    assertEquals(src.calls, 0, "not while another feature is shown")
    h.press(Key.Alt('3'))
    def calls(ticks: Int): Int =
      for _ <- 0 until ticks do h.tick(14, 2)
      src.calls
    assertEquals(calls(1), 1, "the first tick it is shown")
    assertEquals(calls(1), 2, "the next tick, for the CPU deltas")
    assertEquals(List(calls(1), calls(1), calls(1), calls(1)), List(2, 3, 3, 4), "then every second tick")
    h.press(Key.Alt('1'))
    assertEquals(calls(3), 4, "nothing while hidden")
    h.press(Key.Alt('3'))
    assertEquals(calls(1), 5, "at once when shown again")
    assertEquals(calls(1), 6, "and the next tick, for new CPU deltas")

  test("shown again, the CPU figures start over instead of covering the time the feature was hidden"):
    val h = harness(module(source(Vector(first, second, first, second))))
    assertEquals(procs(h).rows.map(_.cpu), Vector(100.0, 25.0, 10.0, 5.0, 0.0))
    h.press(Key.Alt('1'))
    for _ <- 0 until 3 do h.tick(14, 2)
    h.press(Key.Alt('3'))
    h.tick(14, 2)
    val baseline = procs(h)
    assertEquals(baseline.previous, None, "the snapshot from before it was hidden is no baseline")
    assertEquals(baseline.snapshot.map(_.cpu), Some(cpu1))
    assert(baseline.rows.forall(_.cpu == 0.0), baseline.rows.map(_.cpu))
    assert(baseline.usage.cores.forall(_.percent == 0.0), baseline.usage)
    h.tick(14, 2)
    val s = procs(h)
    assertEquals(s.previous.map(_.cpu), Some(cpu1), "the deltas cover the last tick")
    assertEquals(s.rows.map(_.cpu), Vector(100.0, 25.0, 10.0, 5.0, 0.0))
    assertEquals(s.usage.cores.map(_.percent.round), Vector(25L, 100L, 0L, 50L))

  /** What the snapshot job started by `cmds` reports. */
  private def taken(cmds: Seq[Cmd]): ProcListing =
    val job = cmds.collectFirst { case Cmd.Start(ProcFeature.SnapshotJob, job) => job }
    SyncJobs.run(ProcFeature.SnapshotJob, job.getOrElse(fail(s"no snapshot job in $cmds"))) match
      case List(ProcMsg.SnapshotTaken(listing)) => listing
      case other                                => fail(s"unexpected messages: $other")

  /** The state after the first snapshot, with the second one's job running, and that job's commands. */
  private def refreshing(m: ProcFeature): (ProcState, List[Cmd]) =
    val (loading, firstCmds) = m.onTick(m.init._1, now, active = true)
    val (s, _) = m.onMsg(loading, ProcMsg.SnapshotTaken(taken(firstCmds)))
    m.onTick(s, now, active = true)

  test("the snapshot job builds and sorts the rows, and the UI thread only lists them"):
    val m = module()
    val (s, cmds) = refreshing(m)
    val listing = taken(cmds)
    assertEquals(listing.before.map(_.cpu), Some(cpu1))
    assertEquals(listing.rows.map(_.pid), Vector(100, 200, 400, 1, 300))
    assertEquals(listing.usage.cores.map(_.percent.round), Vector(25L, 100L, 0L, 50L))
    val listed = m.onMsg(s, ProcMsg.SnapshotTaken(listing))._1
    assert(listed.all eq listing.rows, "not built or sorted again")
    assert(listed.rows eq listing.rows, "nothing to filter")

  test("a key that changed the order while the snapshot job ran sorts its rows once more; the next job has that order"):
    val m = module()
    val (s, cmds) = refreshing(m)
    val listed = m.onMsg(s.sortedBy(SortKey.Mem), ProcMsg.SnapshotTaken(taken(cmds)))._1
    assertEquals(listed.rows.map(_.pid), Vector(200, 100, 1, 300, 400))
    assertEquals(listed.rows.map(_.cpu).max, 100.0, "the figures of the job stay")
    val (waiting, none) = m.onTick(listed, now, active = true)
    assertEquals(none, Nil)
    val next = taken(m.onTick(waiting, now, active = true)._2)
    assertEquals(next.sort, SortKey.Mem)
    assertEquals(next.rows.map(_.pid), Vector(200, 100, 1, 300, 400))

  test("a baseline that went stale while the snapshot job ran is not used"):
    val m = module()
    val (s, cmds) = refreshing(m)
    val hidden = m.onTick(s, now, active = false)._1
    val (shown, again) = m.onTick(hidden, now, active = true)
    assertEquals(again, Nil, "the job still runs")
    val listed = m.onMsg(shown, ProcMsg.SnapshotTaken(taken(cmds)))._1
    assertEquals(listed.previous, None)
    assertEquals(listed.snapshot.map(_.cpu), Some(cpu2))
    assert(listed.rows.forall(_.cpu == 0.0), listed.rows.map(_.cpu))
    assert(listed.usage.cores.forall(_.percent == 0.0), listed.usage)
    assertEquals(listed.stale, false)

  test("a snapshot job that hangs is warned about after 10 ticks, with the age of the list"):
    val m = module()
    def ticked(s: ProcState, n: Int): ProcState = (0 until n).foldLeft(s)((t, _) => m.onTick(t, now, active = true)._1)
    def warning(s: ProcState): Option[String] = statusText(m.status(s)).find(_.startsWith("!"))
    val (loading, cmds) = m.onTick(m.init._1, now, active = true)
    assertEquals(warning(ticked(loading, 9)), None, "a slow /proc is no reason yet")
    assertEquals(warning(ticked(loading, 10)), Some("! /proc is not answering"), "no list yet")
    val (s, _) = m.onMsg(ticked(loading, 10), ProcMsg.SnapshotTaken(taken(cmds)))
    assertEquals(warning(s), None)
    val hanging = ticked(s, 1)
    assert(hanging.loading)
    assertEquals(warning(ticked(hanging, 12)), Some("! /proc is not answering, the list is 12 s old"))

  test("the list is sorted by CPU%, the busiest first, with the per-core usage of both snapshots"):
    val h = harness(module())
    val s = procs(h)
    assertEquals(pids(h), Vector(100, 200, 400, 1, 300))
    assertEquals(s.rows.map(_.cpu), Vector(100.0, 25.0, 10.0, 5.0, 0.0))
    assertEquals(s.usage.cores.map(_.percent.round), Vector(25L, 100L, 0L, 50L))
    assertEquals(status(h), Vector("Filter: all · Sort: CPU ↓", "Processes: 5"))

  test("[m] sorts by memory and [c] by CPU% again"):
    val h = harness(module())
    h.press(Key.Ch('m'))
    assertEquals(pids(h), Vector(200, 100, 1, 300, 400))
    assertEquals(status(h).head, "Filter: all · Sort: MEM ↓")
    h.press(Key.Ch('c'))
    assertEquals(pids(h), Vector(100, 200, 400, 1, 300))
    assertEquals(status(h).head, "Filter: all · Sort: CPU ↓")

  test("[f] shows only the processes of the uid, and all again"):
    val m = module()
    val h = harness(m)
    assertEquals(m.bindings(procs(h)).find(_.keys == List(Key.Ch('f'))).map(_.label), Some("Own"))
    h.press(Key.Ch('f'))
    assertEquals(pids(h), Vector(200, 300))
    assertEquals(status(h), Vector("Filter: own · Sort: CPU ↓", "Processes: 2 of 5"))
    assertEquals(m.bindings(procs(h)).find(_.keys == List(Key.Ch('f'))).map(_.label), Some("All"))
    h.press(Key.Ch('f'))
    assertEquals(pids(h).size, 5)

  test("[/] opens the search: typing filters live, Enter keeps the search, Esc clears it"):
    val h = harness(module())
    h.press(Key.Ch('/'))
    assertEquals(context(h), UiContext.TextField)
    assertEquals((menuRow(h, 27), menuRow(h, 28)), ("[Enter] Apply  [Esc] Cancel  [←→] Cursor", ""))
    h.press(Key.Ch('n'))
    assertEquals(pids(h), Vector(100, 1), "nginx, and systemd by its command line /sbin/init")
    h.press(Key.Ch('g'))
    assertEquals(pids(h), Vector(100))
    assert(h.lines(19).startsWith("│Search: ng "), h.lines(19))
    h.press(Key.Ch('q'))
    assertEquals((h.quit, procs(h).search, pids(h)), (false, "ngq", Vector()), "q is typed, not quit")
    assert(h.lines.exists(_.contains("No process matches \"ngq\"")), h.lines.mkString("\n"))
    h.press(Key.Backspace, Key.Enter)
    assertEquals((context(h), procs(h).search, pids(h)), (UiContext.List, "ng", Vector(100)))
    assertEquals(status(h), Vector("Filter: all · Sort: CPU ↓", "Search: ng", "Processes: 1 of 5"))
    h.press(Key.Ch('/'))
    assertEquals(procs(h).searchField.map(_.value), Some("ng"), "the field opens with the search")
    h.press(Key.Esc)
    assertEquals((context(h), procs(h).search, pids(h).size), (UiContext.List, "", 5))
    assertEquals(status(h), Vector("Filter: all · Sort: CPU ↓", "Processes: 5"))

  test("a search narrows as it grows and widens again; [m] and [c] reorder the searched list"):
    val h = harness(module())
    h.press(Key.Ch('/'), Key.Ch('-'))
    assertEquals(pids(h), Vector(100, 200, 300), "nginx -g, owl --feature and -bash")
    h.press(Key.Ch('-'))
    assertEquals(pids(h), Vector(200))
    h.press(Key.Left, Key.Left, Key.Ch('b'))
    assertEquals((procs(h).search, pids(h)), ("b--", Vector()))
    h.press(Key.Backspace)
    assertEquals((procs(h).search, pids(h)), ("--", Vector(200)))
    h.press(Key.End, Key.Backspace)
    assertEquals((procs(h).search, pids(h)), ("-", Vector(100, 200, 300)))
    h.press(Key.Enter, Key.Ch('m'))
    assertEquals(pids(h), Vector(200, 100, 300))
    h.press(Key.Ch('c'))
    assertEquals(pids(h), Vector(100, 200, 300))
    h.tick(14, 2).tick(14, 2)
    assertEquals((procs(h).search, pids(h)), ("-", Vector(100, 200, 300)), "a refresh keeps the search")

  test("Esc in the list clears an applied search; the menu keeps [Esc] Clear, dimmed while there is no search"):
    val h = harness(module())
    def clearStyle: Style =
      assert(menuRow(h, 27).matches(""".*\[Esc\] ?Clear.*"""), menuRow(h, 27))
      h.screen.styleAt(h.lines(27).indexOf("[Esc]") + "[Esc] ".length, 27)
    assertEquals(clearStyle, Theme(Role.MenuLabelDim))
    h.press(Key.Esc)
    assertEquals((context(h), procs(h).search, pids(h).size), (UiContext.List, "", 5), "Esc does nothing")
    h.press(Key.Ch('/'), Key.Ch('n'), Key.Ch('g'), Key.Enter)
    assertEquals((context(h), pids(h)), (UiContext.List, Vector(100)))
    assertEquals(clearStyle, Theme(Role.MenuLabel))
    h.press(Key.Esc)
    assertEquals((context(h), procs(h).search, pids(h).size), (UiContext.List, "", 5))
    assertEquals(status(h), Vector("Filter: all · Sort: CPU ↓", "Processes: 5"))
    assertEquals(clearStyle, Theme(Role.MenuLabelDim))

  test("[Enter] opens the detail view with the command line and the threads, refreshed on ticks; Esc goes back"):
    val m = module()
    val h = harness(m)
    h.press(Key.Enter)
    assertEquals(context(h), UiContext.Detail)
    assertEquals(procs(h).detail.map(_.threads), Some(nginxThreads))
    val lines = h.lines
    assert(lines(1).startsWith("│PID 100 · nginx · user www-data · state S "), lines(1))
    assert(lines(2).contains("CPU 100.0% · MEM 80.0 MiB (1.0%) · threads 2 · last core 1 · cores 0-3"), lines(2))
    assert(lines(3).startsWith("│Command line "), lines(3))
    assert(lines(4).contains(nginxCmd), lines(4))
    assert(lines(6).contains("     TID  CORE NAME"), lines(6))
    assert(lines(7).contains("     100     1 nginx"), lines(7))
    assert(lines(8).contains("     101     3 nginx"), lines(8))
    assertEquals(menuRow(h, 27), "[Esc] Back  [k] TERM  [K] KILL  [[/]] Command")
    assert(menuRow(h, 28).startsWith("[↑↓] Move  [PgUp/PgDn] Page  [Home/End] Ends  [Alt+1-4]"), menuRow(h, 28))
    assertEquals(jobs(m.onTick(procs(h), now, active = true)._2), List(ProcFeature.ThreadsJob))
    h.clearCommands()
    h.press(Key.Esc)
    assertEquals(context(h), UiContext.List)
    assertEquals(h.commands, List(AppCmd.Cancel(FeatureId.Processes, ProcFeature.ThreadsJob)))

  test(
    "a tick reads the threads of the detail view only once the last read delivered, so a slow one is not superseded"
  ):
    val m = module()
    val h = harness(m)
    val (opened, cmds) = m.bindings(procs(h)).find(_.keys == List(Key.Enter)).fold(fail("no Enter"))(_.run(procs(h)))
    assertEquals(jobs(cmds), List(ProcFeature.ThreadsJob))
    val (busy, more) = m.onTick(opened, now, active = true)
    assertEquals(jobs(more), Nil, "the threads of Enter are still being read")
    for done <- List(
        ProcMsg.ThreadsLoaded(100, Right(ThreadPage(2, 0, nginxThreads))),
        JobFailed(ProcFeature.ThreadsJob, "boom")
      )
    do
      val (next, again) = m.onTick(m.onMsg(busy, done)._1, now, active = true)
      assert(jobs(again).contains(ProcFeature.ThreadsJob), s"after $done: ${jobs(again)}")
      assert(!jobs(m.onTick(next, now, active = true)._2).contains(ProcFeature.ThreadsJob), s"after $done")

  test("the detail view reads only the threads around its rows, and more as it scrolls to others"):
    val many = (0 until 1000).map(i => ThreadInfo(5000 + i, s"worker$i", i % 4)).toVector
    val m = module(FakeProcSource(Vector(first, second), Map(100 -> many)))
    val h = harness(m)
    h.press(Key.Enter)
    val opened = procs(h)
    val detail = opened.detail.getOrElse(fail("no detail"))
    val height = ProcView.threadsBodyHeight(opened, detail, opened.area)
    assertEquals(detail.threadCount, 1000)
    assertEquals((detail.threadsFirst, detail.threads), (0, many.take(3 * height)))
    def run(s: ProcState, k: Key) = m.bindings(s).find(_.keys == List(k)).fold(fail(s"no $k"))(_.run(s))
    assertEquals(jobs(run(opened, Key.PageDown)._2), Nil, "the rows of the next page are loaded already")
    val (atEnd, read) = run(opened, Key.End)
    assertEquals(jobs(read), List(ProcFeature.ThreadsJob))
    assertEquals(atEnd.detail.map(_.threadsCover(height)), Some(false))
    assertEquals(jobs(run(atEnd, Key.Home)._2), Nil, "the last read is still running")
    val loaded = m.onMsg(atEnd, ProcMsg.ThreadsLoaded(100, Right(ThreadPage(1000, 0, many.take(3)))))
    assertEquals(jobs(loaded._2), List(ProcFeature.ThreadsJob), "the rows on screen are still not the ones read")
    h.press(Key.End)
    assertEquals(procs(h).detail.map(_.threads), Some(many.takeRight(3 * height)))
    assert(h.lines.exists(_.contains("5999     3 worker999")), h.lines.mkString("\n"))
    h.press(Key.Home)
    assert(h.lines.exists(_.contains("worker0 ")), h.lines.mkString("\n"))

  test("[ and ] scroll a long command line of the detail view by a page, within its lines"):
    val m = module()
    val h = harness(m)
    h.press(Key.Enter)
    val short = procs(h)
    def press(s: ProcState, k: Key) = m.bindings(s).find(_.keys == List(k)).fold(fail(s"no $k"))(_.run(s)._1)
    def enabled(s: ProcState) = m.bindings(s).filter(_.keyLabel == "[/]").map(_.enabled)
    assertEquals(enabled(short), List(false, false))
    val long = (0 until 300).map(i => s"--flag$i=value").mkString(" ")
    val s = short.copy(detail = short.detail.map(_.copy(command = long)))
    val d = s.detail.get
    val max = ProcView.maxCommandScroll(d, s.area)
    val room = ProcView.commandLines(d, s.area.w, s.area.h)._2
    assert(max > room, s"$max lines scrolled out, $room shown")
    assertEquals(enabled(s), List(true, true))
    val down = press(s, Key.Ch(']'))
    assertEquals(down.detail.map(_.commandScroll), Some(room))
    assertEquals(press(down, Key.Ch('[')).detail.map(_.commandScroll), Some(0))
    assertEquals(press(s, Key.Ch('[')).detail.map(_.commandScroll), Some(0))
    val end = (0 to max / room).foldLeft(s)((s, _) => press(s, Key.Ch(']')))
    assertEquals(end.detail.map(_.commandScroll), Some(max))
    assertEquals(end.detail.map(_.cursor), Some(d.cursor), "the thread table stays put")
    for width <- List(80, 100, 120) do MenuCheck.assertComplete(m, s, width)

  test("a process without threads shows the error of the threads job"):
    val h = harness(module())
    h.press(Key.Down, Key.Enter)
    assertEquals(procs(h).detail.flatMap(_.error), Some("no process 200"))
    assert(h.lines.exists(_.contains("✗ no process 200")), h.lines.mkString("\n"))

  test("[k] and [K] ask first; [o] sends SIGTERM (15) or SIGKILL (9), [c] and Esc send nothing"):
    val kills = Kills()
    val h = harness(module(kills = kills))
    h.press(Key.Ch('k'))
    assertEquals(context(h), UiContext.Dialog)
    assert(h.lines.exists(_.contains("Send SIGTERM to 100 (nginx)?")), h.lines.mkString("\n"))
    assertEquals((menuRow(h, 27), menuRow(h, 28)), ("[o] OK  [c] Cancel", ""))
    h.press(Key.Ch('o'))
    assertEquals((context(h), kills.sent.toList), (UiContext.List, List((100, 15))))
    assertEquals(status(h).last, "✓ Sent SIGTERM to 100 (nginx)")
    assertEquals(h.screen.styleAt(33, 23), Theme(Role.StatusOk))
    h.press(Key.Ch('K'))
    assert(h.lines.exists(_.contains("Send SIGKILL to 100 (nginx)?")), h.lines.mkString("\n"))
    h.press(Key.Ch('o'))
    assertEquals(kills.sent.toList, List((100, 15), (100, 9)))
    h.press(Key.Ch('k'), Key.Ch('c'), Key.Ch('K'), Key.Esc)
    assertEquals((context(h), kills.sent.size), (UiContext.List, 2))
    h.press(Key.Enter, Key.Ch('K'))
    assert(h.lines.exists(_.contains("Send SIGKILL to 100 (nginx)?")), "from the detail view too")
    h.press(Key.Ch('o'))
    assertEquals((context(h), kills.sent.last), (UiContext.Detail, (100, 9)))

  test("[o] sends nothing once the process has ended or its pid belongs to a newer process"):
    def third(procs: ProcInfo*) = second.copy(procs = second.procs.filter(_.pid != 100) ++ procs)
    for (latest, what) <- List(
        third(proc(100, "evil", uid = 33, ticks = 900, startTime = 900)) -> "a newer process got the pid",
        third() -> "the process ended"
      )
    do
      val kills = Kills()
      val h = harness(module(source(Vector(first, second, latest)), kills))
      h.press(Key.Ch('k'))
      assert(h.lines.exists(_.contains("Send SIGTERM to 100 (nginx)?")), h.lines.mkString("\n"))
      h.tick(14, 2).tick(14, 2)
      h.press(Key.Ch('o'))
      assertEquals(kills.sent.toList, Nil, what)
      assertEquals(status(h).last, "✗ kill 100: the process has ended", what)

  test("the start time is checked once kill has pinned the process, so a pid reused before that gets nothing"):
    val latest = second.copy(procs = second.procs.filter(_.pid != 100) :+ proc(100, "evil", uid = 33, startTime = 900))
    val src = source(Vector(first, second, latest))
    // the pid is reused between the [o] and the pidfd: the next snapshot of the fake has the newer process
    val kills = Kills(pinned = () => src.snapshot(): Unit)
    val h = harness(module(src, kills))
    h.press(Key.Ch('k'), Key.Ch('o'))
    assertEquals(kills.sent.toList, Nil)
    assertEquals(status(h).last, "✗ kill 100: the process has ended")

  test("[k] and [K] are off in the detail view once the threads job finds no process"):
    val kills = Kills()
    val h = harness(module(kills = kills))
    h.press(Key.Down, Key.Enter)
    assertEquals(procs(h).detail.flatMap(_.error), Some("no process 200"))
    h.press(Key.Ch('k'), Key.Ch('o'), Key.Ch('K'), Key.Ch('o'))
    assertEquals((context(h), kills.sent.toList), (UiContext.Detail, Nil))

  test("[K] on owl itself sends nothing and says to quit with [q]; [k] still asks"):
    val kills = Kills()
    val h = harness(module(kills = kills))
    h.press(Key.Down)
    assertEquals(procs(h).selected.map(_.pid), Some(200))
    h.press(Key.Ch('K'))
    assertEquals((context(h), kills.sent.toList), (UiContext.List, Nil))
    assertEquals(status(h).last, "! Not sent: this is owl itself – use [q] to quit")
    h.press(Key.Ch('k'))
    assert(h.lines.exists(_.contains("Send SIGTERM to 200 (owl)?")), h.lines.mkString("\n"))
    h.press(Key.Ch('o'))
    assertEquals(kills.sent.toList, List((200, 15)))

  test("an error of the signal is shown in the status area"):
    val kills = Kills(Left("permission denied"))
    val h = harness(module(kills = kills))
    h.press(Key.End, Key.Up)
    assertEquals(procs(h).selected.map(_.name), Some("systemd"))
    h.press(Key.Ch('k'), Key.Ch('o'))
    assertEquals(kills.sent.toList, List((1, 15)))
    assertEquals(status(h).last, "✗ kill 1: permission denied")
    assert(h.lines(23).contains("│ ✗ kill 1: permission denied"), h.lines(23))
    assertEquals(h.screen.styleAt(33, 23), Theme(Role.StatusError))

  test("once picked, the selection stays on the same process across refreshes, the filter and the order"):
    assertEquals(procs(harness(module())).selected.map(_.pid), Some(100), "before a pick, the top row stays selected")
    val h = harness(module(), ticks = 1)
    assertEquals(pids(h), Vector(1, 100, 200, 300), "no CPU deltas yet, so by pid")
    h.press(Key.Down, Key.Down)
    assertEquals(procs(h).selected.map(_.pid), Some(200))
    h.tick(14, 2)
    assertEquals(pids(h), Vector(100, 200, 400, 1, 300))
    assertEquals((procs(h).cursor.selected, procs(h).selected.map(_.pid)), (1, Some(200)))
    h.press(Key.Ch('m'))
    assertEquals((procs(h).cursor.selected, procs(h).selected.map(_.pid)), (0, Some(200)))
    h.press(Key.Ch('f'))
    assertEquals(procs(h).selected.map(_.pid), Some(200))

  test("a failing snapshot is shown in the status area and the table"):
    val h = harness(module(source(Vector.empty)))
    assertEquals(status(h).last, "✗ cannot read /proc/stat: No such file or directory")
    assert(h.lines.exists(_.contains("The process list could not be read")), h.lines.mkString("\n"))

  test("snapshot at 100×30: core meters, Mem and Swap, the table with command lines"):
    val h = harness(module())
    h.press(Key.Down)
    assertEquals(
      h.lines,
      Vector(
        "┌─ owl ─ [3] Processes ──────────────────────────────────────────────────────────────────── 14:02 ─┐",
        "│0 [█████████▊                               25%] 2 [                                           0%]│",
        "│1 [███████████████████████████████████████ 100%] 3 [████████████████████                      50%]│",
        "│Mem  [██████▎                   2.0 GiB/7.8 GiB] Swap [██████                   512.0 MiB/2.0 GiB]│",
        "│    PID USER       CPU%              MEM        THR LAST CORES   COMMAND                          │",
        "│    100 www-data  100.0 █████   80.0 MiB  1.0%    2    1 0-3     nginx: master process /usr/sbin/…│",
        "│    200 alice      25.0 █▎     800.0 MiB 10.0%    4    2 0-3     ./owl --feature proc             │",
        "│    400 root       10.0 ▌            0 B  0.0%    1    0 0-3     [kworker/0:1]                    │",
        "│      1 root        5.0 ▎       11.7 MiB  0.1%    1    0 0-3     /sbin/init splash                │",
        "│    300 alice       0.0          4.7 MiB  0.1%    1    3 0-3     -bash                            │",
        "│                                                                                                  │",
        "│                                                                                                  │",
        "│                                                                                                  │",
        "│                                                                                                  │",
        "│                                                                                                  │",
        "│                                                                                                  │",
        "│                                                                                                  │",
        "│                                                                                                  │",
        "│                                                                                                  │",
        "│                                                                                                  │",
        "├──────────────────────────────┬───────────────────────────────────────────────────────────────────┤",
        "│ Legend                       │ Filter: all · Sort: CPU ↓                                         │",
        "│   [Alt+1] Files              │ Processes: 5                                                      │",
        "│   [Alt+2] Network            │                                                                   │",
        "│ → [Alt+3] Processes          │                                                                   │",
        "│   [Alt+4] REST               │                                                                   │",
        "├──────────────────────────────┴───────────────────────────────────────────────────────────────────┤",
        "│ [f] Own  [/] Search  [Esc] Clear  [c] Sort CPU  [m] Sort Mem  [Enter] Detail  [k] TERM  [K] KILL │",
        "│ [↑↓] Move  [PgUp/PgDn] Page  [Home/End] Ends  [Alt+1-4] Feature  [Tab] Next  [F1] Help  [q] Quit │",
        "└──────────────────────────────────────────────────────────────────────────────────────────────────┘"
      )
    )
    val screen = h.screen
    assertEquals(screen.styleAt(4, 1), Theme(Role.MeterLow), "core 0 at 25%")
    assertEquals(screen.styleAt(4, 2), Theme(Role.MeterHigh), "core 1 at 100%")
    assertEquals(screen.styleAt(5, 4), Theme(Role.Heading), "the table header")
    assertEquals(screen.styleAt(1, 6), Theme(Role.Selection), "the selected owl")
    assertEquals(screen.styleAt(25, 5), Theme(Role.MeterHigh), "the mini bar of nginx")

  test("the menu is complete in the list, search, detail and dialog contexts"):
    val m = module()
    val h = harness(m)
    val list = procs(h)
    val empty = m.init._1
    val own = m.bindings(list).find(_.keys == List(Key.Ch('f'))).fold(fail("no [f]"))(_.run(list)._1)
    h.press(Key.Ch('/'))
    val search = procs(h)
    h.press(Key.Ch('n'), Key.Enter)
    val searched = procs(h)
    h.press(Key.Esc, Key.Ch('k'))
    val dialog = procs(h)
    h.press(Key.Esc, Key.Enter)
    val detail = procs(h)
    h.press(Key.Ch('K'))
    val detailDialog = procs(h)
    assertEquals(
      List(list, empty, search, searched, dialog, detail, detailDialog).map(m.context),
      List(
        UiContext.List,
        UiContext.List,
        UiContext.TextField,
        UiContext.List,
        UiContext.Dialog,
        UiContext.Detail,
        UiContext.Dialog
      )
    )
    for
      s <- List(list, empty, own, search, searched, dialog, detail, detailDialog)
      width <- List(80, 100, 120)
    do MenuCheck.assertComplete(m, s, width)

  test("the help lists every key of the list, the search, the detail view and the confirmation"):
    assertEquals(
      module().help.map(_._1),
      List(
        "f",
        "/",
        "Esc",
        "c",
        "m",
        "Enter",
        "k",
        "K",
        "↑ ↓",
        "PgUp PgDn",
        "Home End",
        "Enter",
        "Esc",
        "← →",
        "Esc",
        "↑ ↓",
        "PgUp PgDn",
        "Home End",
        "[ ]",
        "o",
        "c Esc"
      )
    )
