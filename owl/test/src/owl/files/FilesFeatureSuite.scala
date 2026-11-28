package owl.files

import owl.app.*
import owl.testkit.{AppHarness, FakeFileSource, FakeScriptSink, MenuCheck, SyncJobs}
import owl.testkit.FakeNode.{dir, file, link, locked}
import owl.testkit.TempDirs.withTempDir
import owl.ui.{Key, Role, StatusLevel, Theme}
import owl.ui.widgets.LineFit
import owl.util.DateTime

class FilesFeatureSuite extends munit.FunSuite:
  private val root = os.root / "data"

  /** /data with, largest first once sized: cache/ (1 item, 1.9 MiB), build/ (4 items, 1.6 MiB, with classes/ in it),
    * src/, notes.txt, the locked secret/, the symlink latest and empty.log.
    */
  private def fixture(): FakeFileSource = FakeFileSource(
    root,
    dir("build", file("app.jar", 1200000), dir("classes", file("A.class", 200000), file("B.class", 300000))),
    dir("cache", file("big.bin", 2000000)),
    dir("src", file("main.scala", 600000)),
    locked("secret", file("key", 10)),
    file("notes.txt", 300000),
    link("latest", "build/app.jar"),
    file("empty.log", 0)
  )

  private def harness(fs: FakeFileSource, start: os.Path = root): AppHarness =
    AppHarness.of(Features.modules(FilesFeature(fs, start)))

  private val sessionStart = DateTime(2026, 11, 2, 10, 15, 30)
  private val scriptName = "delete_files_2026-11-02_10-15-30.sh"
  private val home = os.root / "home" / "me"

  /** A Files feature over `fs` that writes its delete script through `sink` into /data, or else into $HOME. */
  private def scripting(fs: FakeFileSource, sink: FakeScriptSink): FilesFeature =
    val config = DeleteScript.Config(sessionStart, root, Some(home), sink, () => sessionStart)
    FilesFeature(fs, root, scriptConfig = Some(config))

  /** The comment and the `rm` command of `path` in the delete script, after the time. */
  private def scriptLines(details: String, rm: String, path: os.Path): String =
    s"# 2026-11-02 10:15:30  $details\n$rm -- '$path'\n"

  private def files(h: AppHarness): FilesState = h.featureState[FilesState](FeatureId.Files)
  private def names(s: FilesState): Vector[String] = s.entries.map(_.name)
  private def selectedName(s: FilesState): String = if s.onParent then ".." else s.selected.fold("")(_.name)
  private def place(h: AppHarness): (os.Path, String) = (files(h).dir, selectedName(files(h)))

  /** The messages of the job `key` started by `cmds`, run on the spot. */
  private def run(cmds: List[Cmd], key: String): List[FeatureMsg] =
    cmds.collectFirst { case Cmd.Start(`key`, job) => SyncJobs.run(key, job) }.getOrElse(fail(s"no job $key: $cmds"))

  /** `msgs` fed to `module` one after the other, with all the commands they gave. */
  private def feed(module: FilesFeature, s: FilesState, msgs: Seq[FeatureMsg]): Update[FilesState] =
    msgs.foldLeft((s, List.empty[Cmd])) { case ((state, cmds), m) =>
      val (next, more) = module.onMsg(state, m)
      (next, cmds ++ more)
    }

  /** `msgs` with each batch of sizes split into one [[FilesMsg.SizeComputed]] per directory, as from a slow walk. */
  private def oneByOne(msgs: List[FeatureMsg]): List[FeatureMsg] = msgs.flatMap:
    case FilesMsg.SizeComputed(sizes, nested) =>
      sizes.toList.map((p, st) => FilesMsg.SizeComputed(Map(p -> st), nested.filter((q, _) => q.startsWith(p))))
    case m => List(m)

  /** The state after the listing of `module`'s start directory, with no size known yet, and the size job's messages,
    * one per directory.
    */
  private def listedOnly(module: FilesFeature): (FilesState, List[FeatureMsg]) =
    val (s0, cmds0) = module.init
    val (s1, cmds1) = feed(module, s0, run(cmds0, FilesFeature.ListJob))
    (s1, oneByOne(run(cmds1, FilesFeature.SizeJob)))

  /** The snapshot state: everything sized but cache/, whose size job has not reported yet. */
  private def mostlySized(module: FilesFeature): FilesState =
    val (listed, sizeMsgs) = listedOnly(module)
    val sized = sizeMsgs.filter:
      case FilesMsg.SizeComputed(sizes, _) => !sizes.contains(root / "cache")
      case _                               => false
    feed(module, listed, sized)._1

  private def binding(module: FilesFeature, s: FilesState, key: Key): Binding[FilesState] =
    module.bindings(s).find(_.keys.contains(key)).getOrElse(fail(s"no binding for $key"))

  /** The text of the menu row at `y` inside the frame, without the padding. */
  private def menuRow(h: AppHarness, y: Int): String = h.lines(y).drop(2).dropRight(1).trim

  test("snapshot at 80×24: sizes, percentages, bars, a symlink, an unreadable and a pending directory"):
    val module = FilesFeature(fixture(), root)
    val h = AppHarness(Vector(Slot(module, mostlySized(module))) ++ Features.placeholders.tail, runJobs = false)
      .tick(14, 2)
    assertEquals(
      h.lines,
      Vector(
        "┌─ owl ─ [1] Files ──────────────────────────────────────────────────── 14:02 ─┐",
        "│Name                                        Size    %                         │",
        "│..                                                                            │",
        "│build/                                   1.6 MiB  65% ███████████████▋        │",
        "│src/                                   589.9 KiB  23% █████▌                  │",
        "│notes.txt                              293.0 KiB  11% ██▊                     │",
        "│secret/ !                                4.0 KiB   0%                         │",
        "│latest → build/app.jar                      13 B   0%                         │",
        "│empty.log                                    0 B   0%                         │",
        "│cache/                                         /                              │",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "│                                                                              │",
        "├──────────────────────────────┬───────────────────────────────────────────────┤",
        "│ Legend                       │ /data                                         │",
        "│ → [Alt+1] Files              │ Total: 2.5 MiB · 12 items                     │",
        "│   [Alt+2] Network            │ Free: 10.0 GiB                                │",
        "│   [Alt+3] Processes          │                                               │",
        "│   [Alt+4] REST               │ Sizing [████████████████████████         3/4] │",
        "├──────────────────────────────┴───────────────────────────────────────────────┤",
        "│ [Enter] Open  [Bksp/←] Up  [D] Delete  [d] Script  [r] Rescan                │",
        "│ [↑↓]Move [PgUp/PgDn]Pg [Home/End]End [Alt+1-4]Feat [Tab]Next [F1]Help [q]Quit│",
        "└──────────────────────────────────────────────────────────────────────────────┘"
      )
    )
    val screen = h.screen
    assertEquals(screen.styleAt(1, 2), Theme(Role.Selection), "the selection bar on ..")
    assertEquals(screen.styleAt(1, 3), Theme(Role.Heading), "a directory")
    assertEquals(screen.styleAt(1, 5), Theme(Role.Normal), "a file")
    assertEquals(screen.styleAt(1, 6), Theme(Role.Disabled), "an unreadable directory")
    assertEquals(screen.styleAt(55, 3), Theme(Role.MeterMid), "the bar at 65%")
    assertEquals(screen.styleAt(55, 4), Theme(Role.MeterLow), "the bar at 23%")
    assertEquals(
      h.tick(14, 3).lines(9),
      "│cache/                                         -                              │"
    )

  test("navigation in and out restores the selection, and the size cache survives it"):
    val fs = fixture()
    val h = harness(fs)
    assertEquals(names(files(h)), Vector("cache", "build", "src", "notes.txt", "secret", "latest", "empty.log"))
    assertEquals(place(h), (root, ".."))
    h.press(Key.Down, Key.Down, Key.Enter)
    assertEquals(place(h), (root / "build", ".."))
    assertEquals(names(files(h)), Vector("app.jar", "classes"))
    h.press(Key.End, Key.Enter)
    assertEquals(place(h), (root / "build" / "classes", ".."))
    h.press(Key.Backspace)
    assertEquals(place(h), (root / "build", "classes"), "up selects the directory we came from")
    h.press(Key.Left)
    assertEquals(place(h), (root, "build"), "← is Bksp")
    h.press(Key.Enter)
    assertEquals(place(h), (root / "build", "classes"), "each directory keeps its cursor")
    h.press(Key.Home, Key.Enter)
    assertEquals(place(h), (root, "build"), "Enter on .. goes up")
    assertEquals(fs.walks.toList, List("build", "cache", "secret", "src").map(root / _))

  test("the list re-sorts as sizes arrive, and the selection stays on the same entry"):
    val module = FilesFeature(fixture(), root)
    val (listed, sizeMsgs) = listedOnly(module)
    assertEquals(names(listed), Vector("notes.txt", "latest", "empty.log", "build", "cache", "secret", "src"))
    assertEquals(listed.pending, Set("build", "cache", "secret", "src").map(root / _))
    val start = listed.select(root / "notes.txt").getOrElse(fail("no notes.txt"))
    assertEquals(start.cursor.selected, 1)
    val build = feed(module, start, sizeMsgs.take(1))._1
    assertEquals(names(build), Vector("build", "notes.txt", "latest", "empty.log", "cache", "secret", "src"))
    assertEquals((selectedName(build), build.cursor.selected), ("notes.txt", 2))
    assertEquals(build.pending, Set("cache", "secret", "src").map(root / _))
    val all = feed(module, build, sizeMsgs.drop(1))._1
    assertEquals(names(all), Vector("cache", "build", "src", "notes.txt", "secret", "latest", "empty.log"))
    assertEquals((selectedName(all), all.cursor.selected), ("notes.txt", 4))
    assertEquals(all.pending, Set.empty)
    assertEquals(all.sizes(root / "build" / "classes"), DirStats(504096L, 2L, 0L), "nested sizes are cached too")

  test("a batch of sizes re-sorts the list like the sizes one by one, also past MaxMoves"):
    for count <- List(3, FilesFeature.MaxMoves + 5) do
      val sizes = (1 to count).map(i => (i * 7919L) % 1000 * 1000)
      val module =
        FilesFeature(FakeFileSource(root, sizes.zipWithIndex.map((n, i) => dir(s"d$i", file("f", n)))*), root)
      val (s0, cmds0) = module.init
      val (listed, cmds1) = feed(module, s0, run(cmds0, FilesFeature.ListJob))
      val batch = run(cmds1, FilesFeature.SizeJob)
      assertEquals(batch.count(_.isInstanceOf[FilesMsg.SizeComputed]), 1, "a fast job sends one batch")
      val start = listed.select(root / s"d${count - 1}").getOrElse(fail("no last directory"))
      val (together, singly) = (feed(module, start, batch)._1, feed(module, start, oneByOne(batch))._1)
      assertEquals(names(together), names(singly), s"$count directories")
      assertEquals(names(together), names(singly).sortBy(n => (-sizes(n.drop(1).toInt), n)))
      assertEquals((together.totals, together.sizes, together.pending), (singly.totals, singly.sizes, Set.empty))
      assertEquals(selectedName(together), s"d${count - 1}")

  test("a listing sorted with an older size cache is shown in the order of the current one"):
    val module = FilesFeature(fixture(), root)
    val (all, _) = SyncJobs.settle(module, module.init)
    val stale = FilesLogic.sortBySize(all.entries, Map.empty)
    assertNotEquals(names(all.copy(entries = stale)), names(all))
    val listed = FilesMsg.Listed(root, Listing.of(stale, Map.empty, None), None)
    val (shown, _) = module.onMsg(all.copy(loading = Some(root)), listed)
    assertEquals(names(shown), names(all))
    assertEquals((shown.totals, shown.pending), (all.totals, Set.empty))

  test("a listing sorted with the current size cache is shown as the list job worked it out"):
    val module = FilesFeature(fixture(), root)
    val (all, _) = SyncJobs.settle(module, module.init)
    val loading = all.copy(loading = Some(root))
    val listing = Listing.of(all.entries, all.sizes, None).copy(totals = Totals(1L, 2L))
    val todo = listing.copy(pending = Vector(root / "new"), pendingSet = Set(root / "new"))
    val (sizing, cmds) = module.onMsg(loading, FilesMsg.Listed(root, todo, None))
    assert(sizing.entries eq all.entries, "the entries are not gone over")
    assertEquals(sizing.totals, Totals(1L, 2L))
    assertEquals((sizing.pending, sizing.sizing), (Set(root / "new"), 1))
    assert(cmds.exists { case Cmd.Start(FilesFeature.SizeJob, _) => true; case _ => false }, cmds.toString)
    val sized = listing.copy(stats = Some(DirStats(7L, 8L, 0L)))
    val (done, cancel) = module.onMsg(loading, FilesMsg.Listed(root, sized, None))
    assertEquals(done.sizes(root), DirStats(7L, 8L, 0L))
    assertEquals(cancel, List(Cmd.Cancel(FilesFeature.SizeJob)))

  test("loading a directory stops the size job until the listing is in, and a failed listing starts it again"):
    val module = FilesFeature(fixture(), root)
    val (listed, _) = listedOnly(module)
    val todo = Set("build", "cache", "secret", "src").map(root / _)
    assertEquals(listed.pending, todo)
    val onBuild = listed.select(root / "build").getOrElse(fail("no build"))
    for (key, why) <- Seq(Key.Enter -> "opening build/", Key.Ch('r') -> "a rescan") do
      val (loading, cmds) = binding(module, onBuild, key).run(onBuild)
      assertEquals(cmds.headOption, Some(Cmd.Cancel(FilesFeature.SizeJob)), why)
      assertEquals(loading.pending, Set.empty, why)
    val (opening, _) = binding(module, onBuild, Key.Enter).run(onBuild)
    for failure <- Seq(FilesMsg.ListFailed(root / "build", "gone"), JobFailed(FilesFeature.ListJob, "boom")) do
      val (failed, cmds) = module.onMsg(opening, failure)
      assertEquals((failed.dir, failed.loading, failed.pending), (root, None, todo), failure.toString)
      val sized = feed(module, failed, run(cmds, FilesFeature.SizeJob))._1
      assertEquals(sized.pending, Set.empty, failure.toString)
      assert(todo.forall(sized.sizes.contains), sized.sizes.keySet.toString)

  test("a repeated Enter or Backspace doesn't start the listing of the directory being opened over; r does"):
    val module = FilesFeature(fixture(), root)
    val (listed, _) = listedOnly(module)
    val onBuild = listed.select(root / "build").getOrElse(fail("no build"))
    def startsListing(cmds: List[Cmd]) = cmds.exists {
      case Cmd.Start(FilesFeature.ListJob, _) => true; case _ => false
    }
    val (opening, cmds) = binding(module, onBuild, Key.Enter).run(onBuild)
    assertEquals((opening.selected.map(_.path), opening.loading), (Some(root / "build"), Some(root / "build")))
    // while build/ loads the selection stays on it, so each key repeat of Enter opens it again
    assertEquals(binding(module, opening, Key.Enter).run(opening), (opening, Nil))
    val inBuild = feed(module, opening, run(cmds, FilesFeature.ListJob))._1
    assertEquals((inBuild.dir, inBuild.loading), (root / "build", None))
    val (leaving, _) = binding(module, inBuild, Key.Backspace).run(inBuild)
    assertEquals(leaving.loading, Some(root))
    assertEquals(binding(module, leaving, Key.Backspace).run(leaving), (leaving, Nil))
    val (rescanning, again) = binding(module, opening, Key.Ch('r')).run(opening)
    assertEquals(rescanning.loading, Some(root))
    assert(startsListing(again), again.toString)

  test("D is disabled on .., on a directory being sized and while a delete runs"):
    val module = FilesFeature(fixture(), root)
    val (listed, sizeMsgs) = listedOnly(module)
    val delete = Key.Ch('D')
    assert(!binding(module, listed, delete).enabled, "on ..")
    val onBuild = listed.select(root / "build").getOrElse(fail("no build"))
    assert(!binding(module, onBuild, delete).enabled, "build is being sized")
    assertEquals(Slot(module, onBuild).onKey(delete)._1.state.confirm, None)
    val sized = feed(module, onBuild, sizeMsgs.take(1))._1
    assert(binding(module, sized, delete).enabled, "build has its size")
    val busy = sized.copy(deleting = Some(Deleting(sized.selected.get, 0, 5L)))
    assert(!binding(module, busy, delete).enabled, "a delete runs")

  test("D is disabled on a directory whose size is unknown: after a rescan and after a failed size job"):
    val module = FilesFeature(fixture(), root)
    val (listed, sizeMsgs) = listedOnly(module)
    val delete = Key.Ch('D')
    val onBuild = feed(module, listed, sizeMsgs)._1.select(root / "build").getOrElse(fail("no build"))
    assert(binding(module, onBuild, delete).enabled, "build has its size")
    val rescanning = binding(module, onBuild, Key.Ch('r')).run(onBuild)._1
    assertEquals((rescanning.pending, rescanning.sizes.get(root / "build")), (Set.empty, None))
    assert(!binding(module, rescanning, delete).enabled, "the rescan dropped the size of build")
    assert(!binding(module, rescanning, Key.Ch('d')).enabled, "d: the rescan dropped the size of build")
    val rescanOnFile = rescanning.select(root / "notes.txt").getOrElse(fail("no notes.txt"))
    assert(binding(module, rescanOnFile, Key.Ch('d')).enabled, "d: a rescan doesn't stop a file")
    assertEquals(Slot(module, rescanning).onKey(delete)._1.state.confirm, None)
    val failed = module.onMsg(listed, JobFailed(FilesFeature.SizeJob, "disk on fire"))._1
    val unsized = failed.select(root / "build").getOrElse(fail("no build"))
    assert(!binding(module, unsized, delete).enabled, "the size job failed before sizing build")
    assert(!binding(module, unsized, Key.Ch('d')).enabled, "d: the size job failed before sizing build")
    val onFile = failed.select(root / "notes.txt").getOrElse(fail("no notes.txt"))
    assert(binding(module, onFile, delete).enabled, "a file needs no size job")

  test("D is disabled while another directory loads, and a new listing closes an open confirmation"):
    val module = FilesFeature(fixture(), root)
    val (listed, sizeMsgs) = listedOnly(module)
    val sized = feed(module, listed, sizeMsgs)._1
    val onBuild = sized.select(root / "build").getOrElse(fail("no build"))
    val (opening, cmds) = binding(module, onBuild, Key.Enter).run(onBuild)
    assertEquals((opening.dir, opening.loading), (root, Some(root / "build")))
    assert(!binding(module, opening, Key.Ch('D')).enabled, "build/ is being opened")
    assert(!binding(module, opening, Key.Ch('d')).enabled, "d: build/ is being opened")
    assertEquals(Slot(module, opening).onKey(Key.Ch('D'))._1.state.confirm, None)
    val onNotes = sized.select(root / "notes.txt").getOrElse(fail("no notes.txt"))
    val rescanning = binding(module, onNotes, Key.Ch('r')).run(onNotes)._1
    assert(binding(module, rescanning, Key.Ch('D')).enabled, "a rescan keeps the list")
    val asking = binding(module, onBuild, Key.Ch('D')).run(onBuild)._1.copy(loading = Some(root / "build"))
    val shown = feed(module, asking, run(cmds, FilesFeature.ListJob))._1
    assertEquals((shown.dir, shown.confirm), (root / "build", None))

  test("the delete flow: D asks, c and Esc cancel, o deletes and refreshes"):
    val fs = fixture()
    val h = harness(fs)
    h.press(Key.Down, Key.Ch('D'))
    assertEquals(h.slot(FeatureId.Files).context, UiContext.Dialog)
    assert(h.lines.exists(_.contains("│ Delete \"cache/\" (1 item, 1.9 MiB)? │")), h.lines.mkString("\n"))
    assertEquals((menuRow(h, 21), menuRow(h, 22)), ("[o] OK  [c] Cancel", ""))
    h.press(Key.Ch('q'), Key.Ch('D'), Key.Ch('c'))
    assertEquals((h.slot(FeatureId.Files).context, h.quit), (UiContext.List, false), "q is just a key in the dialog")
    h.press(Key.Ch('D'), Key.Esc)
    assertEquals(h.slot(FeatureId.Files).context, UiContext.List)
    assert(fs.exists(root / "cache"))
    h.press(Key.Ch('D'), Key.Ch('o'))
    assert(!fs.exists(root / "cache"))
    val s = files(h)
    assertEquals(names(s), Vector("build", "src", "notes.txt", "secret", "latest", "empty.log"))
    assertEquals(selectedName(s), "build")
    assertEquals(s.note, Some(Note(StatusLevel.Ok, "Deleted \"cache/\"")))
    assertEquals((s.deleting, s.loading), (None, None))
    assert(h.lines(18).contains("│ ✓ Deleted \"cache/\""), h.lines(18))
    assertEquals(h.screen.styleAt(33, 18), Theme(Role.StatusOk))
    assertEquals(fs.walks.size, 4, "the sizes of the other directories stay cached")

  test("a delete that ends while another directory is being opened does not cancel that navigation"):
    val fs = fixture()
    val module = FilesFeature(fs, root)
    val (listed, sizeMsgs) = listedOnly(module)
    val sized = feed(module, listed, sizeMsgs)._1
    val onCache = sized.select(root / "cache").getOrElse(fail("no cache"))
    val deleting = onCache.copy(deleting = Some(Deleting(onCache.selected.get, 0, 2L)))
    val onBuild = deleting.select(root / "build").getOrElse(fail("no build"))
    val (opening, _) = binding(module, onBuild, Key.Enter).run(onBuild)
    assertEquals(opening.loading, Some(root / "build"))
    val result = fs.delete(fs.entry(root / "cache"), _ => (), () => false)
    for (end, how) <- List(
        FilesMsg.Deleted(root / "cache", result) -> "the delete ends",
        JobFailed(FilesFeature.DeleteJob, "boom") -> "the delete fails"
      )
    do
      val (after, cmds) = module.onMsg(opening, end)
      assertEquals((after.deleting, after.loading), (None, Some(root / "build")), how)
      assert(!after.sizes.contains(root / "cache"), how)
      val shown = feed(module, after, run(cmds, FilesFeature.ListJob))._1
      assertEquals((shown.dir, names(shown)), (root / "build", Vector("app.jar", "classes")), how)

  test("D and d on .. are dimmed and do nothing"):
    val h = harness(fixture())
    val at = h.lines(21).indexOf("[D]") + 3
    assertEquals(h.screen.styleAt(at, 21), Theme(Role.MenuLabelDim))
    val atScript = h.lines(21).indexOf("[d]") + 3
    assertEquals(h.screen.styleAt(atScript, 21), Theme(Role.MenuLabelDim))
    h.press(Key.Ch('D'), Key.Ch('d'))
    assertEquals(
      (h.slot(FeatureId.Files).context, files(h).note, files(h).script),
      (UiContext.List, None, ScriptState())
    )
    h.press(Key.Down)
    assertEquals(h.screen.styleAt(at, 21), Theme(Role.MenuLabel))
    assertEquals(h.screen.styleAt(atScript, 21), Theme(Role.MenuLabel))

  test("d adds an rm command to the delete script in the start directory: it asks nothing and deletes nothing"):
    val fs = fixture()
    val sink = FakeScriptSink()
    val h = AppHarness.of(Features.modules(scripting(fs, sink)))
    h.press(Key.Down, Key.Ch('d'))
    assertEquals(h.slot(FeatureId.Files).context, UiContext.List)
    assert(fs.exists(root / "cache"))
    assertEquals(names(files(h)), Vector("cache", "build", "src", "notes.txt", "secret", "latest", "empty.log"))
    assertEquals(
      sink.files.toMap,
      Map(
        root / scriptName -> (DeleteScript.header(sessionStart, scriptName) +
          scriptLines("directory, 1 item, 1.9 MiB", "rm -rf", root / "cache"))
      )
    )
    val s = files(h)
    assertEquals(s.script, ScriptState(ScriptFile.Intact(root / scriptName, Set(root / "cache"))))
    assertEquals(s.note, Some(FilesLogic.addedNote(root / scriptName, 1, Some(home))))
    assert(h.lines(18).contains("│ ✓ Added to the delete script (1 entry)"), h.lines(18))
    assert(h.lines(19).contains(s"│ /data/$scriptName"), h.lines(19))

  test("d collects entries in one script, marks them in the list, and the marks stay across navigation"):
    val fs = fixture()
    val sink = FakeScriptSink()
    val h = AppHarness.of(Features.modules(scripting(fs, sink)))
    h.press(Key.Down, Key.Ch('d'), Key.Down, Key.Down, Key.Down, Key.Ch('d'), Key.Down, Key.Down, Key.Ch('d'))
    assertEquals(files(h).note, Some(FilesLogic.addedNote(root / scriptName, 3, Some(home))))
    assertEquals(sink.creates.toList, List(root / scriptName))
    assertEquals(
      sink.files(root / scriptName),
      DeleteScript.header(sessionStart, scriptName) +
        scriptLines("directory, 1 item, 1.9 MiB", "rm -rf", root / "cache") +
        scriptLines("file, 293.0 KiB", "rm -f", root / "notes.txt") +
        scriptLines("symlink, 13 B", "rm -f", root / "latest")
    )
    def marks(h: AppHarness) = (3 to 9).map(y => h.lines(y).startsWith(s"│${FilesLogic.ScriptMark} ")).toVector
    assertEquals(marks(h), Vector(true, false, false, true, false, true, false))
    assert(h.lines(3).startsWith("│× cache/ "), h.lines(3))
    assertEquals(h.screen.styleAt(1, 3), Theme(FilesFeature.ScriptRole), "a marked directory")
    assertEquals(h.screen.styleAt(1, 4), Theme(Role.Heading), "an unmarked directory")
    h.press(Key.Home, Key.Down, Key.Down, Key.Enter)
    assertEquals(files(h).dir, root / "build")
    h.press(Key.Backspace)
    assertEquals(files(h).dir, root)
    assertEquals(marks(h), Vector(true, false, false, true, false, true, false))
    assert(Seq("cache", "notes.txt", "latest").forall(n => fs.exists(root / n)), "nothing is deleted")

  test("the marks stay after a rescan"):
    val h = AppHarness.of(Features.modules(scripting(fixture(), FakeScriptSink())))
    h.press(Key.Down, Key.Ch('d'), Key.Ch('r'), Key.Home)
    assertEquals((files(h).loading, files(h).pending), (None, Set.empty))
    assert(h.lines(3).startsWith("│× cache/ "), h.lines(3))
    assertEquals(h.screen.styleAt(1, 3), Theme(FilesFeature.ScriptRole))

  test("a marked unreadable entry stays dimmed"):
    val h = AppHarness.of(Features.modules(scripting(fixture(), FakeScriptSink())))
    h.press(Key.Down, Key.Down, Key.Down, Key.Down, Key.Down, Key.Ch('d'), Key.Home)
    assertEquals(files(h).script.paths, Set(root / "secret"))
    assert(h.lines(7).startsWith("│× secret/ ! "), h.lines(7))
    assertEquals(h.screen.styleAt(1, 7), Theme(Role.Disabled))

  test("a second d on an entry in the script adds nothing and says so"):
    val sink = FakeScriptSink()
    val module = scripting(fixture(), sink)
    val h = AppHarness.of(Features.modules(module))
    h.press(Key.Down, Key.Ch('d'))
    val once = sink.files(root / scriptName)
    val s = files(h)
    val (checking, cmds) = binding(module, s, Key.Ch('d')).run(s)
    assertEquals(sink.files(root / scriptName), once, "nothing is written outside the job")
    val again = feed(module, checking, run(cmds, FilesFeature.ScriptJob))._1
    assertEquals(again.script, s.script)
    assertEquals(again.note, Some(FilesLogic.alreadyNote(root / scriptName, Some(home))))
    assertEquals(again.note.map(_.text), Some("Already in the delete script"))
    h.press(Key.Ch('d'))
    assertEquals(
      (sink.files(root / scriptName), files(h).script.paths),
      (once, Set(root / "cache"))
    )

  test("d falls back to $HOME, shown as ~"):
    val toHome = FakeScriptSink(root)
    val h = AppHarness.of(Features.modules(scripting(fixture(), toHome)))
    h.press(Key.Down, Key.Ch('d'))
    assertEquals(toHome.files.keySet, Set(home / scriptName))
    assertEquals(files(h).note.flatMap(_.detail).map(_.text), Some(s"~/$scriptName"))
    assert(h.lines(19).contains(s"│ ~/$scriptName"), h.lines(19))

  test("d shows the whole error when neither place can be written, and marks nothing"):
    val nowhere = FakeScriptSink(root, home)
    val failing = AppHarness.of(Features.modules(scripting(fixture(), nowhere)))
    failing.press(Key.Down, Key.Ch('d'))
    val error =
      s"Delete script not written: Permission denied: ${root / scriptName}; Permission denied: ${home / scriptName}"
    assertEquals(files(failing).note, Some(FilesLogic.scriptFailedNote(error)))
    assertEquals((files(failing).script, nowhere.files.isEmpty), (ScriptState(), true))
    assert(!failing.lines(3).startsWith("│×"), "nothing is marked")
    val shown = statusRows(failing).mkString
    assert(shown.contains(s"${root / scriptName}; Permission"), shown)
    assert(shown.contains(s"${home / scriptName}"), shown)
    assert(failing.lines(15).contains("Not added to the delete script"), failing.lines(15))

  /** The rows of the status panel, 45 cells each. */
  private def statusRows(h: AppHarness): Vector[String] = (15 to 19).map(h.lines(_).drop(33).take(45)).toVector

  /** What the status panel shows after `d` in the start directory `dir`. */
  private def statusAfterScript(dir: os.Path): Vector[String] =
    val fs = FakeFileSource(dir, file("a.txt", 10))
    val config = DeleteScript.Config(sessionStart, dir, None, FakeScriptSink(), () => sessionStart)
    val h = AppHarness.of(Features.modules(FilesFeature(fs, dir, scriptConfig = Some(config))))
    assert(h.lines(16).contains("Total: ") && h.lines(17).contains("Free: "), h.lines)
    h.press(Key.Down, Key.Ch('d'))
    statusRows(h)

  test("a note that needs one more row takes that of the free space"):
    val dir = os.root / "home" / "someone" / "projects" / "a-rather-long-directory-name"
    val shown = statusAfterScript(dir)
    assert(shown.mkString.contains((dir / scriptName).toString), shown)
    assert(!shown.exists(_.startsWith("Free: ")), shown)
    assert(shown(1).startsWith("Total: "), shown)

  test("a note that needs two more rows takes those of the free space and the total, and the directory stays"):
    val dir = os.root / "home" / "someone" / "projects" / "a-rather-long-directory-name" / "and-another-long-one"
    val shown = statusAfterScript(dir)
    assert(shown.mkString.contains((dir / scriptName).toString), shown)
    assert(!shown.exists(l => l.startsWith("Free: ") || l.startsWith("Total: ")), shown)
    assert(shown(0).startsWith("…") && shown(0).trim.endsWith("/and-another-long-one"), shown)

  test("without a script config, d writes nowhere and says so"):
    val h = harness(fixture())
    h.press(Key.Down, Key.Ch('d'))
    assertEquals(
      (files(h).note, files(h).script),
      (Some(Note(StatusLevel.Error, FilesFeature.NoScript)), ScriptState())
    )

  test("a failed d keeps the script file and the entries collected before"):
    val module = scripting(fixture(), FakeScriptSink())
    val (s0, _) = SyncJobs.settle(module, module.init)
    val onCache = s0.select(root / "cache").getOrElse(fail("no cache"))
    val added = SyncJobs.settle(module, binding(module, onCache, Key.Ch('d')).run(onCache))._1
    val kept = ScriptState(ScriptFile.Intact(root / scriptName, Set(root / "cache")))
    assertEquals(added.script, kept)
    val adding = added.copy(script = kept.copy(adding = Some(root / "notes.txt")))
    val boom = ScriptError.Write(root / "notes.txt", "boom")
    for (end, message) <- List(
        FilesMsg.ScriptFailed(root / "notes.txt", boom) -> boom.message,
        JobFailed(FilesFeature.ScriptJob, "boom") -> "boom"
      )
    do
      val failed = module.onMsg(adding, end)._1
      assertEquals(failed.script, kept, end)
      assertEquals(failed.note, Some(FilesLogic.scriptFailedNote(message)), end)

  test("a d that finds the script gone clears the marks and says so, and the next d starts a new script"):
    val sink = FakeScriptSink()
    val h = AppHarness.of(Features.modules(scripting(fixture(), sink)))
    h.press(Key.Down, Key.Ch('d'))
    assert(h.lines(3).startsWith("│× cache/ "), h.lines(3))
    sink.files.clear()
    h.press(Key.Down, Key.Ch('d'))
    assertEquals(files(h).script, ScriptState())
    assertEquals(files(h).note, Some(FilesLogic.scriptGoneNote(root / scriptName, Some(home))))
    assert(!h.lines(3).startsWith("│×"), h.lines(3))
    h.press(Key.Ch('d'))
    assertEquals(sink.files(root / scriptName).split("#!/usr/bin/env bash", -1).length, 2)
    assertEquals(files(h).note, Some(FilesLogic.addedNote(root / scriptName, 1, Some(home))))

  test(
    "d on a marked entry finds the script gone: it clears the marks and says so, and the next d starts a new script"
  ):
    val sink = FakeScriptSink()
    val h = AppHarness.of(Features.modules(scripting(fixture(), sink)))
    h.press(Key.Down, Key.Ch('d'))
    assert(h.lines(3).startsWith("│× cache/ "), h.lines(3))
    sink.files.clear()
    h.press(Key.Ch('d'))
    assertEquals(files(h).script, ScriptState())
    assertEquals(files(h).note, Some(FilesLogic.scriptGoneNote(root / scriptName, Some(home))))
    assert(!h.lines(3).startsWith("│×"), h.lines(3))
    assert(sink.files.isEmpty, "that d writes nothing")
    h.press(Key.Ch('d'))
    assertEquals(sink.creates.toList, List(root / scriptName, root / scriptName))
    assertEquals(files(h).note, Some(FilesLogic.addedNote(root / scriptName, 1, Some(home))))
    assert(h.lines(3).startsWith("│× cache/ "), h.lines(3))

  test("d on a comment-only entry finds the script gone: it clears the marks and says so"):
    val sink = FakeScriptSink()
    val fs = fixture()
    fs.mounts += root / "cache" / "mnt"
    val h = AppHarness.of(Features.modules(scripting(fs, sink)))
    h.press(Key.Down, Key.Down, Key.Ch('d'), Key.Up, Key.Ch('d'))
    assertEquals(
      files(h).script,
      ScriptState(ScriptFile.Intact(root / scriptName, Set(root / "build"), Set(root / "cache")))
    )
    sink.files.clear()
    h.press(Key.Ch('d'))
    assertEquals(files(h).script, ScriptState())
    assertEquals(files(h).note, Some(FilesLogic.scriptGoneNote(root / scriptName, Some(home))))
    assert(sink.files.isEmpty, "that d writes nothing")

  test(
    "d on a name that is not valid UTF-8 writes a comment, keeps what was collected, and neither counts nor marks it"
  ):
    val sink = FakeScriptSink()
    val fs = FakeFileSource(root, file("bad\uFFFD.txt", 10), file("ok.txt", 5), file("zz.txt", 1))
    val h = AppHarness.of(Features.modules(scripting(fs, sink)))
    h.press(Key.Down, Key.Down, Key.Ch('d'))
    assert(h.lines(4).startsWith("│× ok.txt"), h.lines(4))
    h.press(Key.Up, Key.Ch('d'))
    assertEquals(
      files(h).note,
      Some(FilesLogic.skippedNote(root / scriptName, SkipReason.InvalidName, Some(home)))
    )
    assertEquals(
      files(h).script,
      ScriptState(ScriptFile.Intact(root / scriptName, Set(root / "ok.txt"), Set(root / "bad\uFFFD.txt")))
    )
    assertEquals(sink.files(root / scriptName).linesIterator.count(_.startsWith("rm ")), 1)
    assert(!h.lines(3).startsWith("│×"), h.lines(3))
    assert(h.lines(4).startsWith("│× ok.txt"), h.lines(4))
    h.press(Key.Down, Key.Down, Key.Ch('d'))
    assertEquals(files(h).note, Some(FilesLogic.addedNote(root / scriptName, 2, Some(home))))
    assertEquals(sink.creates.toList, List(root / scriptName))
    assertEquals(
      files(h).script,
      ScriptState(
        ScriptFile.Intact(root / scriptName, Set(root / "ok.txt", root / "zz.txt"), Set(root / "bad\uFFFD.txt"))
      )
    )

  test("d on a first entry that gets only a comment still creates the script, with nothing marked"):
    val sink = FakeScriptSink()
    val h = AppHarness.of(Features.modules(scripting(FakeFileSource(root, file("bad\uFFFD.txt", 10)), sink)))
    h.press(Key.Down, Key.Ch('d'))
    assertEquals(
      files(h).script,
      ScriptState(ScriptFile.Intact(root / scriptName, Set.empty, Set(root / "bad\uFFFD.txt")))
    )
    assert(!sink.files(root / scriptName).contains("rm "), sink.files(root / scriptName))

  test("d on a directory with mount points below it warns, and writes no command"):
    val sink = FakeScriptSink()
    val fs = fixture()
    fs.mounts += root / "cache" / "mnt"
    val h = AppHarness.of(Features.modules(scripting(fs, sink)))
    h.press(Key.Down, Key.Ch('d'))
    assertEquals(
      files(h).note,
      Some(FilesLogic.skippedNote(root / scriptName, SkipReason.MountsBelow(1), Some(home)))
    )
    assertEquals(files(h).note.map(_.level), Some(StatusLevel.Warn))
    assert(h.lines(18).contains("Not added: 1 mount point at or below it"), h.lines(18))
    assert(!h.lines(3).startsWith("│×"), h.lines(3))
    assert(!sink.files(root / scriptName).contains("rm "), sink.files(root / scriptName))

  test("a second d on a comment-only entry repeats the warning with no second comment, and adds it once it can"):
    val sink = FakeScriptSink()
    val fs = fixture()
    fs.mounts += root / "cache" / "mnt"
    val h = AppHarness.of(Features.modules(scripting(fs, sink)))
    h.press(Key.Down, Key.Ch('d'))
    val once = sink.files(root / scriptName)
    val warning = files(h).note
    h.press(Key.Ch('d'))
    assertEquals(sink.files(root / scriptName), once)
    assertEquals((files(h).note, files(h).script.adding), (warning, None))
    assertEquals(files(h).script, ScriptState(ScriptFile.Intact(root / scriptName, Set.empty, Set(root / "cache"))))
    fs.mounts.clear()
    h.press(Key.Ch('d'))
    assertEquals(sink.files(root / scriptName).linesIterator.count(_ == "rm -rf -- '/data/cache'"), 1)
    assertEquals(sink.files(root / scriptName).length > once.length, true)
    assertEquals(files(h).note, Some(FilesLogic.addedNote(root / scriptName, 1, Some(home))))
    assert(h.lines(3).startsWith("│× cache/"), h.lines(3))
    assertEquals(files(h).script, ScriptState(ScriptFile.Intact(root / scriptName, Set(root / "cache"))))

  test("after a write left a cut-off line in the script, d says so and appends nothing"):
    val sink = FakeScriptSink()
    val module = scripting(fixture(), sink)
    val (s0, _) = SyncJobs.settle(module, module.init)
    val onCache = s0.select(root / "cache").getOrElse(fail("no cache"))
    val added = SyncJobs.settle(module, binding(module, onCache, Key.Ch('d')).run(onCache))._1
    val adding = added.copy(script = added.script.copy(adding = Some(root / "notes.txt")))
    val damaged = FilesMsg.ScriptFailed(root / "notes.txt", ScriptError.Damaged(root / scriptName, "boom"))
    val broken = module.onMsg(adding, damaged)._1
    val warning = Some(FilesLogic.scriptDamagedNote(root / scriptName, Some(home)))
    assertEquals(broken.note, warning)
    assertEquals(broken.script, ScriptState(ScriptFile.Damaged(root / scriptName, Set(root / "cache"))))
    val onNotes = broken.select(root / "notes.txt").getOrElse(fail("no notes.txt")).copy(note = None)
    assert(binding(module, onNotes, Key.Ch('d')).enabled, "d stays on, to say why it adds nothing")
    val once = sink.files(root / scriptName)
    val (checking, cmds) = binding(module, onNotes, Key.Ch('d')).run(onNotes)
    val next = feed(module, checking, run(cmds, FilesFeature.ScriptJob))._1
    assertEquals((next.note, next.script), (warning, broken.script))
    assertEquals(sink.files(root / scriptName), once)

  test("d on a damaged script that is gone clears the marks and says so, and the next d starts a new script"):
    val sink = FakeScriptSink()
    val module = scripting(fixture(), sink)
    val (s0, _) = SyncJobs.settle(module, module.init)
    val onCache = s0.select(root / "cache").getOrElse(fail("no cache"))
    val added = SyncJobs.settle(module, binding(module, onCache, Key.Ch('d')).run(onCache))._1
    val damaged = FilesMsg.ScriptFailed(root / "notes.txt", ScriptError.Damaged(root / scriptName, "boom"))
    val broken = module.onMsg(added, damaged)._1
    sink.files.clear()
    val onNotes = broken.select(root / "notes.txt").getOrElse(fail("no notes.txt"))
    val gone = SyncJobs.settle(module, binding(module, onNotes, Key.Ch('d')).run(onNotes))._1
    assertEquals(gone.script, ScriptState())
    assertEquals(gone.note, Some(FilesLogic.scriptGoneNote(root / scriptName, Some(home))))
    assert(sink.files.isEmpty, "that d writes nothing")
    val fresh = SyncJobs.settle(module, binding(module, gone, Key.Ch('d')).run(gone))._1
    assertEquals(fresh.script, ScriptState(ScriptFile.Intact(root / scriptName, Set(root / "notes.txt"))))
    assertEquals(fresh.note, Some(FilesLogic.addedNote(root / scriptName, 1, Some(home))))

  test("a damaged script stays damaged, whatever arrives after it"):
    val state = ScriptState(ScriptFile.Damaged(root / scriptName, Set(root / "cache")))
    assertEquals(state.added(root / scriptName, root / "a"), state)
    assertEquals(state.skipped(root / scriptName, root / "a"), state)

  test("d is disabled on .., on a directory being sized, while a delete runs and while an entry is being added"):
    val sink = FakeScriptSink()
    val module = scripting(fixture(), sink)
    val (listed, sizeMsgs) = listedOnly(module)
    val script = Key.Ch('d')
    assert(!binding(module, listed, script).enabled, "on ..")
    val onBuild = listed.select(root / "build").getOrElse(fail("no build"))
    assert(!binding(module, onBuild, script).enabled, "build is being sized")
    assertEquals(Slot(module, onBuild).onKey(script)._1.state.script, ScriptState())
    val sized = feed(module, onBuild, sizeMsgs)._1
    assert(binding(module, sized, script).enabled, "build has its size")
    val busy = sized.copy(deleting = Some(Deleting(sized.selected.get, 0, 5L)))
    assert(!binding(module, busy, script).enabled, "a delete runs")
    val (adding, cmds) = binding(module, sized, script).run(sized)
    assertEquals((adding.script.adding, adding.confirm), (Some(root / "build"), None))
    assertEquals(cmds.collect { case Cmd.Start(key, _) => key }, List(FilesFeature.ScriptJob), "no delete job")
    assert(!binding(module, adding, script).enabled, "an entry is being added")
    assert(binding(module, adding, Key.Ch('D')).enabled, "D still works")
    assert(sink.files.isEmpty, "nothing is written outside the job")
    val added = feed(module, adding, run(cmds, FilesFeature.ScriptJob))._1
    assert(binding(module, added, script).enabled, "the add is done")

  test("a delete shows its progress in the status area"):
    val fs = fixture()
    val module = FilesFeature(fs, root)
    val (s0, _) = SyncJobs.settle(module, module.init)
    val onBuild = s0.select(root / "build").getOrElse(fail("no build"))
    val (asking, _) = binding(module, onBuild, Key.Ch('D')).run(onBuild)
    val (deleting, cmds) = binding(module, asking, Key.Ch('o')).run(asking)
    assertEquals(deleting.confirm, None)
    assertEquals(deleting.deleting.map(d => (d.entry.name, d.handled, d.total)), Some(("build", 0, 5L)))
    assertEquals(cmds.collect { case Cmd.Start(key, _) => key }, List(FilesFeature.DeleteJob))
    assertEquals(module.status(deleting).progress, Some((0L, 5L, "Deleting")))
    val moved = module.onMsg(deleting, FilesMsg.DeleteProgress(root / "build", 3))._1
    assertEquals(module.status(moved).progress, Some((3L, 5L, "Deleting")))
    assert(fs.exists(root / "build"), "nothing is deleted outside the job")

  test("a partial failure says how many entries could not be deleted"):
    val fs = fixture()
    fs.stuck += root / "build" / "classes" / "A.class"
    val h = harness(fs)
    h.press(Key.Down, Key.Down, Key.Ch('D'), Key.Ch('o'))
    val s = files(h)
    val error = s"Permission denied: ${root / "build" / "classes" / "A.class"}"
    assertEquals(s.note, Some(Note(StatusLevel.Warn, "3 entries could not be deleted", Some(NoteDetail.Cut(error)))))
    assert(!fs.exists(root / "build" / "app.jar") && fs.exists(root / "build" / "classes" / "A.class"))
    assertEquals(s.sizes(root / "build"), DirStats(208192L, 2L, 0L), "the rest is sized again")
    assertEquals(selectedName(s), "build")
    assert(h.lines(18).contains("│ ! 3 entries could not be deleted"), h.lines(18))
    assert(h.lines(19).contains("│ Permission denied: /data/build/classes/"), h.lines(19))
    assertEquals(h.screen.styleAt(33, 18), Theme(Role.StatusWarn))

  test("a delete that fails completely shows the error"):
    val fs = fixture()
    fs.stuck += root / "notes.txt"
    val h = harness(fs)
    h.press(Key.Down, Key.Down, Key.Down, Key.Down, Key.Ch('D'))
    assert(h.lines.exists(_.contains("Delete \"notes.txt\" (file, 293.0 KiB)?")), h.lines.mkString("\n"))
    h.press(Key.Ch('o'))
    assertEquals(
      files(h).note,
      Some(
        Note(
          StatusLevel.Error,
          "Could not delete \"notes.txt\"",
          Some(NoteDetail.Cut(s"Permission denied: ${root / "notes.txt"}"))
        )
      )
    )
    assertEquals(h.screen.styleAt(33, 18), Theme(Role.StatusError))

  test("a confirmed symlink that became a directory meanwhile is not deleted"):
    val fs = fixture()
    val h = harness(fs)
    h.press(Key.Down, Key.Down, Key.Down, Key.Down, Key.Down, Key.Down, Key.Ch('D'))
    assert(h.lines.exists(_.contains("Delete \"latest\" (symlink, 13 B)?")), h.lines.mkString("\n"))
    fs.put(root / "latest", dir("latest", file("release.jar", 5000000)))
    h.press(Key.Ch('o'))
    assertEquals(
      files(h).note,
      Some(
        Note(
          StatusLevel.Error,
          "Could not delete \"latest\"",
          Some(NoteDetail.Cut(s"Changed since it was listed: ${root / "latest"}"))
        )
      )
    )
    assert(fs.exists(root / "latest" / "release.jar"))

  test("r drops the sizes of the current subtree and computes them again"):
    val fs = fixture()
    val h = harness(fs)
    h.press(Key.Down, Key.Down, Key.Enter)
    fs.put(root / "build" / "classes" / "C.class", file("C.class", 100000))
    h.press(Key.Down, Key.Ch('r'))
    assertEquals(fs.walks.drop(4).toList, List(root / "build" / "classes"))
    assertEquals(files(h).sizes(root / "build" / "classes").bytes, 604096L)
    assertEquals(selectedName(files(h)), "app.jar")
    h.press(Key.Backspace)
    assertEquals(fs.walks.drop(5).toList, Nil, "build/ comes from the sizes of its entries, the others stay cached")
    assertEquals(files(h).sizes(root / "build").bytes, 1808192L)

  test("going up does not walk the directory we came from again: its stats come from its entries"):
    val fs = fixture()
    val h = harness(fs, root / "build")
    assertEquals(fs.walks.toList, List(root / "build" / "classes"))
    h.press(Key.Backspace)
    assertEquals(place(h), (root, "build"))
    assertEquals(fs.walks.toList, List("build/classes", "cache", "secret", "src").map(p => root / os.RelPath(p)))
    assertEquals(files(h).sizes(root / "build"), fs.walk(root / "build", () => false))
    assertEquals(names(files(h)), Vector("cache", "build", "src", "notes.txt", "secret", "latest", "empty.log"))

  test("the size job takes the sizes the cache has for the directories below the ones it walks"):
    val module = FilesFeature(fixture(), root)
    val (s0, cmds0) = module.init
    val classes = DirStats(7L, 3L, 1L)
    val (s1, cmds1) =
      feed(module, s0.copy(sizes = Map(root / "build" / "classes" -> classes)), run(cmds0, FilesFeature.ListJob))
    val (s2, _) = feed(module, s1, run(cmds1, FilesFeature.SizeJob))
    assertEquals(s2.sizes(root / "build"), DirStats(FakeFileSource.DirSize + 1200000L + 7L, 5L, 1L))

  test("Enter is dimmed and does nothing on a file or symlink, on an unreadable directory it shows the error"):
    val h = harness(fixture())
    val at = h.lines(21).indexOf("[Enter]") + 7
    assertEquals(h.screen.styleAt(at, 21), Theme(Role.MenuLabel), "on ..")
    h.press(Key.Down)
    assertEquals(h.screen.styleAt(at, 21), Theme(Role.MenuLabel), "on a directory")
    h.press(Key.Down, Key.Down, Key.Down)
    assertEquals(selectedName(files(h)), "notes.txt")
    assertEquals(h.screen.styleAt(at, 21), Theme(Role.MenuLabelDim), "on a file")
    val onFile = files(h)
    h.press(Key.Enter)
    assertEquals(files(h), onFile)
    h.press(Key.Down, Key.Down)
    assertEquals(selectedName(files(h)), "latest")
    assertEquals(h.screen.styleAt(at, 21), Theme(Role.MenuLabelDim), "on a symlink")
    val onLink = files(h)
    h.press(Key.Enter)
    assertEquals(files(h), onLink)
    h.press(Key.Up)
    assertEquals(h.screen.styleAt(at, 21), Theme(Role.MenuLabel), "on an unreadable directory")
    h.press(Key.Enter)
    assertEquals(place(h), (root, "secret"))
    assertEquals(files(h).note, Some(Note(StatusLevel.Error, s"Permission denied: ${root / "secret"}")))
    assert(h.lines(18).contains("│ ✗ Permission denied: /data/secret"), h.lines(18))

  test("a start directory that can't be listed shows the error and an empty list"):
    val h = harness(fixture(), root / "secret")
    val s = files(h)
    assertEquals((s.dir, s.entries, s.loading), (root / "secret", Vector.empty, None))
    assertEquals(s.note.map(_.text), Some(s"Permission denied: ${root / "secret"}"))
    h.press(Key.Backspace)
    assertEquals(place(h), (root, "secret"))

  test("a rescan that fails puts the cursor on .., where Enter goes up"):
    val fs = fixture()
    val h = harness(fs)
    h.press(Key.Down, Key.Down, Key.Enter, Key.End)
    assertEquals(place(h), (root / "build", "classes"))
    fs.delete(fs.entry(root / "build"), _ => (), () => false)
    h.press(Key.Ch('r'))
    assertEquals((files(h).entries, place(h)), (Vector.empty, (root / "build", "..")))
    h.press(Key.Enter)
    assertEquals(place(h)._1, root)

  test("Enter, r and the reload after a delete list a directory only if its path still leads to the one listed"):
    val fs = fixture()
    fs.ids(root / "build") = FileId(1L, 2L)
    fs.ids(root / "src") = FileId(1L, 3L)
    val h = harness(fs)
    h.press(Key.Down, Key.Down, Key.Enter)
    assertEquals((place(h), files(h).dirId), ((root / "build", ".."), Some(FileId(1L, 2L))))
    def changed(dir: os.Path) = Some(Note(StatusLevel.Error, s"Changed since it was listed: $dir"))
    // another directory at the path now, e.g. through a symlink swapped in for it
    fs.ids(root / "build") = FileId(1L, 4L)
    h.press(Key.Ch('r'))
    assertEquals((files(h).entries, files(h).note), (Vector.empty, changed(root / "build")))
    h.press(Key.Enter, Key.Down)
    assertEquals(place(h), (root, "src"))
    fs.ids(root / "src") = FileId(1L, 5L)
    h.press(Key.Enter)
    assertEquals((place(h), files(h).note), ((root, "src"), changed(root / "src")))
    h.press(Key.Up, Key.Enter, Key.Home, Key.Down)
    assertEquals(place(h), (root / "build", "app.jar"))
    h.press(Key.Ch('D'))
    fs.ids(root / "build") = FileId(1L, 6L)
    h.press(Key.Ch('o'))
    assertEquals((files(h).entries, files(h).note), (Vector.empty, changed(root / "build")))

  test("the status shows how many entries the size job has counted in the directory it walks"):
    val module = FilesFeature(fixture(), root)
    val (listed, sizeMsgs) = listedOnly(module)
    val walking = module.onMsg(listed, FilesMsg.SizingProgress(root / "cache", 1234567L))._1
    assertEquals(module.status(walking).lines.last.spans.map(_.text), Vector("| Sizing cache/ · 1 234 567 items"))
    assertEquals(module.status(walking).progress, Some((0L, 4L, "Sizing")))
    val stale = module.onMsg(listed, FilesMsg.SizingProgress(root / "elsewhere", 5L))._1
    assertEquals(stale.counted, None, "progress of a directory not being sized is ignored")
    val cacheSized = sizeMsgs.collect {
      case m @ FilesMsg.SizeComputed(sizes, _) if sizes.contains(root / "cache") => m
    }
    val done = feed(module, walking, cacheSized)._1
    assertEquals(done.counted, None)
    assert(!module.status(done).lines.last.text.contains("Sizing"))

  test("the status shows how many entries the listing has read"):
    val module = FilesFeature(fixture(), root)
    val (s0, _) = module.init
    assertEquals(module.status(s0).lines.last.spans.map(_.text), Vector("| Reading the directory…"))
    val reading = module.onMsg(s0, FilesMsg.ListProgress(root, 1234567))._1
    assertEquals(
      module.status(reading).lines.last.spans.map(_.text),
      Vector("| Reading the directory… · 1 234 567 entries")
    )
    assertEquals(module.onMsg(s0, FilesMsg.ListProgress(root / "elsewhere", 5))._1.read, 0)

  test("job failures end the work they belong to with an error note"):
    val module = FilesFeature(fixture(), root)
    val (listed, _) = listedOnly(module)
    val sizing = module.onMsg(listed, JobFailed(FilesFeature.SizeJob, "disk on fire"))._1
    assertEquals(sizing.pending, Set.empty)
    assertEquals(sizing.note, Some(Note(StatusLevel.Error, "Sizing failed", Some(NoteDetail.Cut("disk on fire")))))
    val onFile = listed.select(root / "notes.txt").getOrElse(fail("no notes.txt"))
    val deleting = onFile.copy(deleting = Some(Deleting(onFile.selected.get, 0, 1L)))
    val (after, cmds) = module.onMsg(deleting, JobFailed(FilesFeature.DeleteJob, "boom"))
    assertEquals((after.deleting, after.loading), (None, Some(root)))
    assertEquals(cmds.collect { case Cmd.Start(key, _) => key }, List(FilesFeature.ListJob), "the list is refreshed")
    val stale =
      module.onMsg(listed, FilesMsg.Listed(root / "elsewhere", Listing.of(Vector.empty, Map.empty, None), None))
    assertEquals(stale, (listed, Nil), "a listing nobody waits for is ignored")

  test("the status shows the path, the totals, the free space and the start note"):
    val note =
      Note(
        StatusLevel.Error,
        "--path: no such directory: /nope",
        Some(NoteDetail.Cut("Showing the current directory instead"))
      )
    val module = FilesFeature(fixture(), root, Some(note))
    val (s, _) = SyncJobs.settle(module, module.init)
    assertEquals(
      module.status(s).lines.map(_.text),
      Vector(
        "/data",
        "Total: 4.4 MiB · 13 items",
        "Free: 10.0 GiB",
        "✗ --path: no such directory: /nope",
        "Showing the current directory instead"
      )
    )
    assertEquals(module.status(s).lines.head.fit, LineFit.CutStart(), "cut at the path's start")
    assertEquals(module.status(s).progress, None)
    assertEquals(module.status(s.copy(freeSpace = None)).lines(2).spans.map(_.text), Vector("Free: unknown"))
    assertEquals(
      module.status(s.copy(loading = Some(root))).lines.last.spans.map(_.text),
      Vector("| Reading the directory…")
    )

  test("the menu is complete in the list and the dialog context"):
    val module = FilesFeature(fixture(), root)
    val (listed, sizeMsgs) = listedOnly(module)
    val sized = feed(module, listed, sizeMsgs)._1
    val atRoot = FilesFeature(FakeFileSource(os.root, dir("etc", file("hosts", 10))), os.root)
    val rootState = SyncJobs.settle(atRoot, atRoot.init)._1
    assert(!binding(atRoot, rootState, Key.Backspace).enabled, "no parent above the root")
    val empty = FilesFeature(FakeFileSource(root), root)
    val emptyState = SyncJobs.settle(empty, empty.init)._1
    val dialog = binding(module, sized, Key.Ch('D')).run(sized.select(root / "cache").get)._1
    assertEquals(module.context(dialog), UiContext.Dialog)
    for width <- List(80, 120) do
      val onNotes = sized.select(root / "notes.txt").get
      val adding = onNotes.copy(script =
        ScriptState(ScriptFile.Intact(root / scriptName, Set(root / "cache")), Some(root / "notes.txt"))
      )
      for s <- List(listed, listed.select(root / "build").get, sized, onNotes, dialog, adding) do
        MenuCheck.assertComplete(module, s, width)
      MenuCheck.assertComplete(atRoot, rootState, width)
      MenuCheck.assertComplete(empty, emptyState, width)

  test("the help describes every key of the list and the dialog"):
    val help = FilesFeature(fixture(), root).help
    assertEquals(help.map(_._1), Vector("Enter", "Bksp ←", "D", "d", "r", "↑ ↓", "PgUp PgDn", "Home End", "o", "c Esc"))
    assert(help.forall(_._2.nonEmpty))

  test("startDir resolves --path against the working directory, or falls back to it with a note"):
    withTempDir: cwd =>
      os.makeDir(cwd / "sub")
      os.write(cwd / "f.txt", "x")
      assertEquals(FilesFeature.startDir(None, cwd), (cwd, None))
      assertEquals(FilesFeature.startDir(Some("sub"), cwd), (cwd / "sub", None))
      assertEquals(FilesFeature.startDir(Some("sub/.."), cwd), (cwd, None))
      assertEquals(FilesFeature.startDir(Some((cwd / "sub").toString), os.root), (cwd / "sub", None))
      val fallback = Some(NoteDetail.Cut("Showing the current directory instead"))
      assertEquals(
        FilesFeature.startDir(Some("missing"), cwd),
        (cwd, Some(Note(StatusLevel.Error, s"--path: no such directory: ${cwd / "missing"}", fallback)))
      )
      assertEquals(
        FilesFeature.startDir(Some("f.txt"), cwd),
        (cwd, Some(Note(StatusLevel.Error, s"--path: not a directory: ${cwd / "f.txt"}", fallback)))
      )
