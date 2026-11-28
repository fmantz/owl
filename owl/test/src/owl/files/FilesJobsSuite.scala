package owl.files

import scala.collection.mutable

import owl.app.{FeatureMsg, JobContext}
import owl.testkit.{FakeFileSource, FakeNode, FakeScriptSink, SyncJobs}
import owl.testkit.TempDirs.{file, withTempDir}
import owl.util.DateTime

class FilesJobsSuite extends munit.FunSuite:
  private val fs = OsFileSource
  private val never = () => false

  /** Runs `job` with a context that reports cancelled once `cancelAfter` messages were emitted. */
  private def runCancelling(cancelAfter: Int)(job: JobContext => Unit): List[FeatureMsg] =
    val emitted = mutable.ListBuffer.empty[FeatureMsg]
    val ctx = new JobContext:
      def emit(msg: FeatureMsg): Unit = emitted += msg
      def isCancelled: Boolean = emitted.size >= cancelAfter
    job(ctx)
    emitted.toList

  test("listJob emits the entries sorted with the size cache it got and the free space, or the error"):
    withTempDir: root =>
      file(root / "a.txt", 3)
      file(root / "b.txt", 5)
      os.makeDir(root / "d")
      val sizes = Map(root / "d" -> DirStats(4L, 1L, 0L))
      SyncJobs.run("list", FilesJobs.listJob(fs, root, sizes)) match
        case List(FilesMsg.Listed(dir, listing, free)) =>
          assertEquals(dir, root)
          assertEquals(listing.entries.map(_.name), Vector("b.txt", "d", "a.txt"))
          assertEquals(listing.entries, FilesLogic.sortBySize(fs.list(root).fold(fail(_), identity), sizes))
          assertEquals(listing.sortedWith, sizes)
          assertEquals(listing.totals, Totals(12L, 4L))
          assert(free.isDefined)
        case other => fail(s"unexpected messages $other")
      assertEquals(
        SyncJobs.run("list", FilesJobs.listJob(fs, root / "nope")),
        List(FilesMsg.ListFailed(root / "nope", s"No such file or directory: ${root / "nope"}"))
      )

  /** A clock that moves on by `step` nanoseconds on each reading. */
  private def ticking(step: Long): () => Long =
    var now = 0L
    () =>
      val t = now
      now += step
      t

  test("listJob reports the entries read at most once per SizingInterval and stops once cancelled"):
    withTempDir: root =>
      (1 to 5).foreach(i => file(root / s"f$i", 1))
      val msgs = SyncJobs.run("list", FilesJobs.listJob(fs, root, clock = ticking(FilesJobs.SizingInterval / 2)))
      assertEquals(msgs.take(2), List(FilesMsg.ListProgress(root, 2), FilesMsg.ListProgress(root, 4)))
      assertEquals(msgs.drop(2).map(_.getClass.getSimpleName), List("Listed"))
      val read = mutable.ListBuffer.empty[Int]
      val counting = new FileSource:
        def list(
            dir: os.Path,
            cancelled: () => Boolean,
            progress: Int => Unit,
            expected: Option[FileId],
            opened: FileId => Unit
        ) =
          fs.list(dir, cancelled, n => { read += n; progress(n) }, expected, opened)
        def walk(
            dir: os.Path,
            cancelled: () => Boolean,
            onSubdir: (os.Path, DirStats) => Unit,
            progress: Long => Unit,
            known: os.Path => Option[DirStats]
        ) = fs.walk(dir, cancelled, onSubdir, progress, known)
        def ownStats(dir: os.Path, entries: Seq[Entry]) = fs.ownStats(dir, entries)
        def delete(entry: Entry, progress: Int => Unit, cancelled: () => Boolean) =
          fs.delete(entry, progress, cancelled)
        def freeSpace(dir: os.Path) = fs.freeSpace(dir)
        def mountsBelow(dir: os.Path) = fs.mountsBelow(dir)
      assertEquals(
        runCancelling(1)(FilesJobs.listJob(counting, root, clock = ticking(FilesJobs.SizingInterval))),
        List(FilesMsg.ListProgress(root, 1))
      )
      assertEquals(read.toList, List(1), "it reads no entry after it was cancelled")
      assertEquals(runCancelling(0)(FilesJobs.listJob(fs, root)), Nil)

  test("sizeJob emits the directories' sizes with the nested directories it saw, then SizingDone"):
    withTempDir: root =>
      val a = root / "a"
      val deep = a / "1" / "2" / "3"
      file(deep / "f", 100)
      file(root / "b" / "g", 200)
      val msgs = SyncJobs.run("size", FilesJobs.sizeJob(fs, root, Seq(a, root / "b")))
      val nestedA = mutable.Map.empty[os.Path, DirStats]
      val statsA = fs.walk(a, never, (p, s) => nestedA(p) = s)
      assertEquals(
        msgs,
        List(
          FilesMsg.SizeComputed(Map(a -> statsA, root / "b" -> fs.walk(root / "b", never)), nestedA.toMap - deep),
          FilesMsg.SizingDone(root)
        )
      )
      assertEquals(nestedA.keySet.toSet - deep, Set(a / "1", a / "1" / "2"))

  test("sizeJob sends the sizes that finished within a SizingInterval together"):
    withTempDir: root =>
      val dirs = (1 to 5).map(i => root / s"d$i")
      dirs.foreach(os.makeDir.all(_))
      val msgs = SyncJobs.run("size", FilesJobs.sizeJob(fs, root, dirs, clock = ticking(FilesJobs.SizingInterval / 3)))
      val batches = msgs.collect { case FilesMsg.SizeComputed(sizes, _) => sizes.keySet }
      assertEquals(batches, List(Set(dirs(0), dirs(1)), Set(dirs(2), dirs(3)), Set(dirs(4))))
      assertEquals(msgs.last, FilesMsg.SizingDone(root))

  test("batchInterval grows with the list, from a list too long for a SizingInterval on"):
    assertEquals(FilesJobs.batchInterval(0), FilesJobs.SizingInterval)
    assertEquals(FilesJobs.batchInterval(50_000), FilesJobs.SizingInterval)
    assertEquals(FilesJobs.batchInterval(100_000), 400_000_000L)
    assertEquals(FilesJobs.batchInterval(1_000_000), 4_000_000_000L)
    assertEquals(FilesJobs.batchInterval(Int.MaxValue), Int.MaxValue * FilesJobs.BatchTimePerEntry)

  test("sizeJob sends the sizes that finished within its longer batch interval together"):
    withTempDir: root =>
      val dirs = (1 to 5).map(i => root / s"d$i")
      dirs.foreach(os.makeDir.all(_))
      val tick = FilesJobs.SizingInterval / 3
      val msgs =
        SyncJobs.run(
          "size",
          FilesJobs.sizeJob(fs, root, dirs, interval = 6 * tick, clock = ticking(tick))
        )
      val batches = msgs.collect { case FilesMsg.SizeComputed(sizes, _) => sizes.keySet }
      assertEquals(batches, List(Set(dirs(0), dirs(1), dirs(2)), Set(dirs(3), dirs(4))))

  test("sizeJob keeps reporting progress in a long walk, but sends the finished sizes only when they are due"):
    withTempDir: root =>
      os.makeDir.all(root / "a")
      (1 to 5).foreach(i => file(root / "b" / s"f$i", 1))
      val msgs = SyncJobs.run(
        "size",
        FilesJobs.sizeJob(
          fs,
          root,
          Seq(root / "a", root / "b"),
          interval = 100 * FilesJobs.SizingInterval,
          clock = ticking(FilesJobs.SizingInterval / 4)
        )
      )
      assertEquals(
        msgs.map:
          case FilesMsg.SizeComputed(sizes, _) => sizes.keySet.map(_.last).toList.sorted.mkString
          case m                               => m.getClass.getSimpleName
        ,
        List("SizingProgress", "ab", "SizingDone")
      )

  test("sizeJob sends the finished sizes before it reports progress in a long walk"):
    withTempDir: root =>
      os.makeDir.all(root / "a")
      (1 to 5).foreach(i => file(root / "b" / s"f$i", 1))
      val msgs = SyncJobs.run(
        "size",
        FilesJobs.sizeJob(fs, root, Seq(root / "a", root / "b"), clock = ticking(FilesJobs.SizingInterval / 4))
      )
      assertEquals(
        msgs.map:
          case FilesMsg.SizeComputed(sizes, _) => sizes.keySet.map(_.last).mkString
          case m                               => m.getClass.getSimpleName
        ,
        List("a", "SizingProgress", "b", "SizingDone")
      )

  test("sizeJob reports the entries counted in a directory at most once per SizingInterval while it walks it"):
    withTempDir: root =>
      (1 to 5).foreach(i => file(root / "a" / s"f$i", 1))
      val msgs =
        SyncJobs.run(
          "size",
          FilesJobs.sizeJob(fs, root, Seq(root / "a"), clock = ticking(FilesJobs.SizingInterval / 2))
        )
      assertEquals(
        msgs.take(2),
        List(FilesMsg.SizingProgress(root / "a", 2L), FilesMsg.SizingProgress(root / "a", 4L))
      )
      assertEquals(msgs.drop(2).map(_.getClass.getSimpleName), List("SizeComputed", "SizingDone"))

  test("sizeJob stops once cancelled"):
    withTempDir: root =>
      os.makeDir.all(root / "a")
      os.makeDir.all(root / "b")
      val msgs =
        runCancelling(1)(
          FilesJobs.sizeJob(fs, root, Seq(root / "a", root / "b"), clock = ticking(FilesJobs.SizingInterval))
        )
      assertEquals(
        msgs.map { case FilesMsg.SizeComputed(sizes, _) => sizes.keySet; case m => m },
        List(Set(root / "a"))
      )
      assertEquals(runCancelling(0)(FilesJobs.sizeJob(fs, root, Seq(root / "a"))), Nil)

  test("sizeJob does not walk into the directories the size cache knows"):
    withTempDir: root =>
      file(root / "a" / "f", 100)
      file(root / "a" / "known" / "g", 200)
      val cached = DirStats(5000L, 7L, 1L)
      val msgs = SyncJobs.run("size", FilesJobs.sizeJob(fs, root, Seq(root / "a"), Map(root / "a" / "known" -> cached)))
      assertEquals(
        msgs,
        List(
          FilesMsg.SizeComputed(
            Map(root / "a" -> fs.walk(root / "a", never, known = Map(root / "a" / "known" -> cached).get)),
            Map.empty
          ),
          FilesMsg.SizingDone(root)
        )
      )
      msgs.head match
        case FilesMsg.SizeComputed(sizes, _) => assertEquals(sizes(root / "a").items, 9L)
        case m                               => fail(s"unexpected $m")

  test("sizeJob sends the directories below the one it walks as they finish, so a cancelled walk keeps them"):
    val data = os.root / "data"
    val fake = FakeFileSource(
      data,
      FakeNode.dir("a", FakeNode.dir("done", FakeNode.file("f", 10)), FakeNode.dir("todo", FakeNode.file("g", 20)))
    )
    val msgs =
      runCancelling(4)(FilesJobs.sizeJob(fake, data, Seq(data / "a"), clock = ticking(FilesJobs.SizingInterval)))
    val done = DirStats(FakeFileSource.DirSize + 10L, 1L, 0L)
    assertEquals(
      msgs,
      List(
        FilesMsg.SizingProgress(data / "a", 1L),
        FilesMsg.SizingProgress(data / "a", 2L),
        FilesMsg.SizeComputed(Map.empty, Map(data / "a" / "done" -> done)),
        FilesMsg.SizingProgress(data / "a", 3L)
      )
    )
    // a size job started again with that size goes on from there
    val again = SyncJobs.run("size", FilesJobs.sizeJob(fake, data, Seq(data / "a"), Map(data / "a" / "done" -> done)))
    assertEquals(
      again.collect { case FilesMsg.SizeComputed(_, nested) => nested.keySet },
      List(Set(data / "a" / "todo"))
    )
    assertEquals(
      again.collect { case FilesMsg.SizeComputed(sizes, _) => sizes },
      List(Map(data / "a" -> fake.walk(data / "a", never)))
    )

  test("deleteJob reports progress after the first entry and then at most once per SizingInterval, then the result"):
    withTempDir: root =>
      val victim = root / "victim"
      (1 to 100).foreach(i => file(victim / s"f$i", 1))
      val entry = fs.list(root).fold(fail(_), identity).head
      assertEquals(
        SyncJobs.run("delete", FilesJobs.deleteJob(fs, entry, clock = ticking(FilesJobs.SizingInterval / 40))),
        List(
          FilesMsg.DeleteProgress(victim, 1),
          FilesMsg.DeleteProgress(victim, 41),
          FilesMsg.DeleteProgress(victim, 81),
          FilesMsg.Deleted(victim, DeleteResult(101, 0, None))
        )
      )
      assert(!os.exists(victim))

  private val scriptStart = DateTime(2026, 11, 2, 10, 15, 30)
  private val scriptName = DeleteScript.fileName(scriptStart)
  private val (scriptCwd, scriptHome) = (os.root / "work", os.root / "home" / "me")
  private val noFiles = FakeFileSource(os.root)

  /** The delete script config of a session writing through `sink`, with entries collected at 10:17:40. */
  private def scriptConfig(sink: FakeScriptSink): DeleteScript.Config =
    DeleteScript.Config(scriptStart, scriptCwd, Some(scriptHome), sink, () => DateTime(2026, 11, 2, 10, 17, 40))

  private val iso = Entry("debian.iso", scriptHome, EntryKind.File, 2254857830L, readable = true, None)
  private val build = Entry("build", scriptHome, EntryKind.Dir, 4096L, readable = true, None)

  test("scriptJob creates the delete script, then appends to it, and emits where it went"):
    val sink = FakeScriptSink(scriptCwd)
    val config = scriptConfig(sink)
    val stats = DirStats(432328294L, 1284L, 0L)
    val script = scriptHome / scriptName
    assertEquals(
      SyncJobs.run("script", FilesJobs.scriptJob(noFiles, config, ScriptTarget.New, iso, None)),
      List(FilesMsg.ScriptAdded(iso.path, script))
    )
    assertEquals(
      SyncJobs.run("script", FilesJobs.scriptJob(noFiles, config, ScriptTarget.Existing(script), build, Some(stats))),
      List(FilesMsg.ScriptAdded(build.path, script))
    )
    assertEquals(sink.creates.toList, List(script))
    assertEquals(
      sink.files(script),
      DeleteScript.header(scriptStart, scriptName) +
        "# 2026-11-02 10:17:40  file, 2.1 GiB\nrm -f -- '/home/me/debian.iso'\n" +
        "# 2026-11-02 10:17:40  directory, 1 284 items, 412.3 MiB\nrm -rf -- '/home/me/build'\n"
    )

  test("scriptJob emits why it failed"):
    val script = scriptCwd / scriptName
    val config = scriptConfig(FakeScriptSink(scriptCwd))
    assertEquals(
      SyncJobs.run("script", FilesJobs.scriptJob(noFiles, config, ScriptTarget.Existing(script), iso, None)),
      List(FilesMsg.ScriptFailed(iso.path, ScriptError.Write(script, "Permission denied")))
    )

  test("scriptJob writes only a comment for a directory with mount points at or below it, and says why"):
    val sink = FakeScriptSink()
    val mounted = FakeFileSource(os.root)
    mounted.mounts ++= Set(build.path / "cache", build.path / "cache" / "deep", build.path, scriptHome / "buildx")
    val script = scriptCwd / scriptName
    assertEquals(
      SyncJobs.run("script", FilesJobs.scriptJob(mounted, scriptConfig(sink), ScriptTarget.New, build, None)),
      List(FilesMsg.ScriptSkipped(build.path, script, SkipReason.MountsBelow(3)))
    )
    assert(!sink.files(script).contains("rm "), sink.files(script))
    assert(
      sink.files(script).contains("# not written: 3 mount points at or below '/home/me/build' would be emptied\n"),
      sink.files(script)
    )

  test("scriptJob adds no second comment, but the command once nothing keeps it out"):
    val sink = FakeScriptSink()
    val mounted = FakeFileSource(os.root)
    mounted.mounts += build.path / "cache"
    val script = scriptCwd / scriptName
    val config = scriptConfig(sink)
    val again = FilesJobs.scriptJob(mounted, config, ScriptTarget.AlreadyCommented(script), build, None)
    SyncJobs.run("script", FilesJobs.scriptJob(mounted, config, ScriptTarget.New, build, None))
    val once = sink.files(script)
    assertEquals(
      SyncJobs.run("script", again),
      List(FilesMsg.ScriptSkipped(build.path, script, SkipReason.MountsBelow(1)))
    )
    assertEquals(sink.files(script), once)
    mounted.mounts.clear()
    assertEquals(SyncJobs.run("script", again), List(FilesMsg.ScriptAdded(build.path, script)))
    assertEquals(sink.files(script), once + "# 2026-11-02 10:17:40  directory\nrm -rf -- '/home/me/build'\n")

  test("scriptJob finds the script gone when it adds no second comment, and writes nothing"):
    val sink = FakeScriptSink()
    val mounted = FakeFileSource(os.root)
    mounted.mounts += build.path / "cache"
    val script = scriptCwd / scriptName
    val job = FilesJobs.scriptJob(mounted, scriptConfig(sink), ScriptTarget.AlreadyCommented(script), build, None)
    assertEquals(SyncJobs.run("script", job), List(FilesMsg.ScriptFailed(build.path, ScriptError.Missing(script))))
    assert(sink.files.isEmpty, sink.files)

  test("scriptCheckJob says whether the script is there, and writes nothing"):
    val sink = FakeScriptSink()
    val script = scriptCwd / scriptName
    val job = FilesJobs.scriptCheckJob(scriptConfig(sink), iso.path, script)
    assertEquals(SyncJobs.run("script", job), List(FilesMsg.ScriptFailed(iso.path, ScriptError.Missing(script))))
    assert(sink.files.isEmpty, sink.files)
    sink.files(script) = "text"
    assertEquals(SyncJobs.run("script", job), List(FilesMsg.ScriptThere(script)))
    assertEquals(sink.files(script), "text")
