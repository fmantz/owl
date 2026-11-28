package owl.files

import owl.ui.StatusLevel

class FilesLogicSuite extends munit.FunSuite:
  private val dir = os.root / "data"

  private def fileE(name: String, size: Long, readable: Boolean = true): Entry =
    Entry(name, dir, EntryKind.File, size, readable, None)

  private def dirE(name: String, readable: Boolean = true): Entry =
    Entry(name, dir, EntryKind.Dir, 4096L, readable, None)

  private def linkE(name: String, target: String): Entry =
    Entry(name, dir, EntryKind.Symlink, target.length.toLong, readable = true, Some(target))

  private def stats(bytes: Long, items: Long = 1L): DirStats = DirStats(bytes, items, 0L)

  test("sortBySize puts the largest first, ties by name, and pending directories last by name"):
    val entries = Vector(fileE("a", 10), fileE("b", 500), dirE("c"), dirE("d"), dirE("A"), fileE("e", 500))
    val sizes = Map(dir / "d" -> stats(300))
    assertEquals(FilesLogic.sortBySize(entries, sizes).map(_.name), Vector("b", "e", "d", "a", "A", "c"))
    val all = sizes + (dir / "c" -> stats(1000)) + (dir / "A" -> stats(10))
    assertEquals(FilesLogic.sortBySize(entries, all).map(_.name), Vector("c", "b", "e", "d", "A", "a"))

  test("an entry gets its path from its directory and name when asked for it"):
    assertEquals(fileE("a", 1).path, dir / "a")
    assertEquals(dirE("b").path, dir / "b")
    // no path can be built for this name, so whatever asks for the path of this entry throws
    val noPath = Entry("a/b", dir, EntryKind.File, 7L, readable = true, None)
    intercept[os.PathError.InvalidSegment](noPath.path)
    val entries = Vector(fileE("x", 10), noPath, dirE("y"))
    val sizes = Map(dir / "y" -> stats(9, items = 2))
    val sorted = FilesLogic.sortBySize(entries, sizes)
    assertEquals(sorted.map(_.name), Vector("x", "y", "a/b"))
    assertEquals(FilesLogic.totals(entries, sizes), Totals(26L, 5L))
    assertEquals(FilesLogic.pending(entries, Map.empty), Vector(dir / "y"))
    assertEquals(FilesLogic.resized(sorted, Totals(26L, 5L), sizes, Map.empty)._2, Totals(17L, 3L))
    assertEquals(FilesState(dir, sorted).select(dir / "y").flatMap(_.selected.map(_.name)), Some("y"))

  test("select goes by the whole path, not by the name alone"):
    val shown = FilesState(dir, Vector(fileE("a", 1)))
    assertEquals(shown.select(dir / "a").flatMap(_.selected), Some(fileE("a", 1)))
    assertEquals(shown.select(os.root / "other" / "a"), None)
    assertEquals(shown.select(dir / "b"), None)

  test("resorted moves the entry whose size arrived to the place sortBySize gives it"):
    val entries = Vector(fileE("a", 10), fileE("b", 500), dirE("c"), dirE("d"), dirE("A"), fileE("e", 500), dirE("f"))
    val arrivals = List("f" -> 500L, "c" -> 1000L, "A" -> 10L, "d" -> 0L)
    val (last, sizes) = arrivals.foldLeft((FilesLogic.sortBySize(entries, Map.empty), Map.empty[os.Path, DirStats])):
      case ((shown, before), (name, bytes)) =>
        val after = before + (dir / name -> stats(bytes))
        val next = FilesLogic.resorted(shown, dir / name, before, after)
        assertEquals(next, FilesLogic.sortBySize(entries, after), s"after $name")
        for (e, i) <- next.zipWithIndex do assertEquals(FilesLogic.indexOf(next, e, after), Some(i), e.name)
        (next, after)
    assertEquals(last.map(_.name), Vector("c", "b", "e", "f", "A", "a", "d"))
    val changed = sizes + (dir / "c" -> stats(1))
    assertEquals(FilesLogic.resorted(last, dir / "c", sizes, changed), FilesLogic.sortBySize(entries, changed))

  test("resorted sorts again if it cannot find the entry, e.g. as the entries were not in size order"):
    val entries = Vector(dirE("b"), fileE("a", 10), dirE("c"))
    val before = Map(dir / "c" -> stats(50))
    val after = Map(dir / "c" -> stats(60))
    assertEquals(FilesLogic.resorted(entries, dir / "c", before, after).map(_.name), Vector("c", "a", "b"))
    assertEquals(FilesLogic.resorted(entries, os.root / "x", before, after).map(_.name), Vector("c", "a", "b"))
    assertEquals(FilesLogic.indexOf(entries, dirE("c"), after), None)

  test("indexOfDir finds a directory by its size and name"):
    val sizes = Map(dir / "c" -> stats(1000), dir / "A" -> stats(10))
    val entries =
      FilesLogic.sortBySize(Vector(fileE("a", 10), fileE("b", 500), dirE("c"), dirE("d"), dirE("A"), dirE("f")), sizes)
    for name <- List("c", "d", "A", "f") do
      assertEquals(FilesLogic.indexOfDir(entries, dir / name, sizes), Some(entries.indexWhere(_.name == name)), name)
    assertEquals(FilesLogic.indexOfDir(entries, dir / "gone", sizes), None)
    assertEquals(FilesLogic.indexOfDir(entries, dir / "b", sizes), None, "not a directory")

  test("Listing.of works out the totals, the pending directories and, once there are none, the stats"):
    val entries = Vector(dirE("c"), fileE("a", 10), dirE("p"))
    val sizes = Map(dir / "c" -> DirStats(100L, 3L, 1L))
    val own = DirStats(4096L, 1L, 0L)
    val listing = Listing.of(entries, sizes, Some(own))
    assertEquals(listing.totals, Totals(110L, 6L))
    assertEquals((listing.pending, listing.pendingSet), (Vector(dir / "p"), Set(dir / "p")))
    assertEquals(listing.stats, None)
    val all = sizes + (dir / "p" -> DirStats(5L, 2L, 0L))
    val sized = Listing.of(FilesLogic.sortBySize(entries, all), all, Some(own))
    assertEquals((sized.pending, sized.pendingSet), (Vector.empty, Set.empty))
    assertEquals(sized.stats, Some(FilesLogic.dirStats(own, entries, all)))
    assertEquals(Listing.of(sized.entries, all, None).stats, None)

  test("Listing.withSizes keeps a listing made with the same size cache and brings an older one up to date"):
    val entries = Vector(dirE("c"), fileE("a", 10), dirE("p"))
    val sizes = Map(dir / "c" -> stats(100))
    val listing = Listing.of(FilesLogic.sortBySize(entries, sizes), sizes, Some(DirStats(1L, 1L, 0L)))
    assert(listing.withSizes(sizes) eq listing)
    val all = sizes + (dir / "p" -> stats(500))
    assertEquals(
      listing.withSizes(all),
      Listing.of(FilesLogic.sortBySize(entries, all), all, Some(DirStats(1L, 1L, 0L)))
    )

  test("the name order ignores case first, then upper case comes first"):
    val entries = Vector(fileE("b", 1), fileE("B", 1), fileE("a", 1), fileE("C", 1))
    assertEquals(FilesLogic.sortBySize(entries, Map.empty).map(_.name), Vector("a", "B", "b", "C"))

  test("a directory's size comes from the cache, other sizes from lstat"):
    val sizes = Map(dir / "d" -> stats(300))
    assertEquals(FilesLogic.sizeOf(dirE("d"), sizes), Some(300L))
    assertEquals(FilesLogic.sizeOf(dirE("x"), sizes), None)
    assertEquals(FilesLogic.sizeOf(fileE("f", 12), sizes), Some(12L))
    assertEquals(FilesLogic.sizeOf(linkE("l", "/etc/hosts"), sizes), Some(10L))

  test("total, item count and pending skip the directories without a size"):
    val entries = Vector(fileE("f", 100), dirE("d"), dirE("p"), linkE("l", "abc"))
    val sizes = Map(dir / "d" -> stats(1000, items = 41))
    assertEquals(FilesLogic.total(entries, sizes), 1103L)
    assertEquals(FilesLogic.itemCount(entries, sizes), 45L)
    assertEquals(FilesLogic.pending(entries, sizes), Vector(dir / "p"))

  test("retotaled follows a size change like summing up again, also on unsorted entries and unknown paths"):
    val entries = Vector(fileE("f", 100), dirE("d"), dirE("p"), linkE("l", "abc"))
    val before = Map(dir / "d" -> stats(1000, items = 41))
    val sorted = FilesLogic.sortBySize(entries, before)
    val t = FilesLogic.totals(sorted, before)
    assertEquals(t, Totals(1103L, 45L))
    for
      (path, after) <- Seq(
        dir / "p" -> (before + (dir / "p" -> stats(50, items = 7))),
        dir / "d" -> (before + (dir / "d" -> stats(10, items = 2))),
        dir / "d" -> Map.empty[os.Path, DirStats],
        dir / "f" -> before,
        os.root / "elsewhere" -> (before + (os.root / "elsewhere" -> stats(9)))
      )
      list <- Seq(sorted, entries)
    do
      val expected = FilesLogic.totals(list, after)
      assertEquals(FilesLogic.retotaled(FilesLogic.totals(list, before), list, path, before, after), expected, path)

  test("resized merges a batch of changed sizes into the list like sorting and summing up again"):
    val entries = Vector.tabulate(40)(i => if i % 3 == 0 then fileE(s"f$i", (i * 7 % 11).toLong) else dirE(s"d$i"))
    val dirs = entries.filter(_.isDir).map(_.path)
    val before = dirs.zipWithIndex.collect { case (p, i) if i % 2 == 0 => p -> stats(i * 5 % 13, items = i) }.toMap
    val sorted = FilesLogic.sortBySize(entries, before)
    for
      after <- Seq(
        before,
        before ++ dirs.zipWithIndex.collect { case (p, i) if i % 2 == 1 => p -> stats(i * 3 % 17, items = 2) },
        before ++ dirs.take(9).map(_ -> stats(4)) -- dirs.drop(20).take(3),
        Map.empty[os.Path, DirStats]
      )
      list <- Seq(sorted, entries)
    do
      val (next, totals) = FilesLogic.resized(list, FilesLogic.totals(list, before), before, after)
      assertEquals(next, FilesLogic.sortBySize(entries, after))
      assertEquals(totals, FilesLogic.totals(entries, after))

  test("percentOf is on the 0-100 scale and 0 for an empty total"):
    assertEqualsDouble(FilesLogic.percentOf(50, 200), 25.0, 1e-9)
    assertEqualsDouble(FilesLogic.percentOf(200, 200), 100.0, 1e-9)
    assertEqualsDouble(FilesLogic.percentOf(0, 0), 0.0, 1e-9)

  /** The rows of a state listing `entries` in the given order. */
  private def rowsOf(at: os.Path, entries: Vector[Entry], sizes: Map[os.Path, DirStats]): Vector[Row] =
    val s = FilesState(at).listing(entries, sizes)
    Vector.tabulate(s.rowCount)(s.row)

  test("rows start with .. below the root and mark directories, symlinks, unreadable and pending entries"):
    val entries = Vector(
      dirE("build"),
      fileE("a.txt", 250),
      linkE("lnk", "/etc/hosts"),
      dirE("secret", readable = false),
      fileE("key", 0, readable = false),
      dirE("src")
    )
    val sizes = Map(dir / "build" -> stats(740), dir / "secret" -> stats(0))
    val rows = rowsOf(dir, entries, sizes)
    assertEquals(
      rows.map(r => (r.name, r.size, r.percent)),
      Vector(
        ("..", "", ""),
        ("build/", "740 B", "74%"),
        ("a.txt", "250 B", "25%"),
        ("lnk → /etc/hosts", "10 B", "1%"),
        ("secret/ !", "0 B", "0%"),
        ("key !", "0 B", "0%"),
        ("src/", "…", "")
      )
    )
    assertEquals(rows.map(_.isParent), Vector(true, false, false, false, false, false, false))
    assertEquals(rows.map(_.isDir), Vector(true, true, false, false, true, false, true))
    assertEquals(rows.map(_.readable), Vector(true, true, true, true, false, false, true))
    assertEquals(rows.map(_.pending), Vector(false, false, false, false, false, false, true))
    assertEquals(rows.map(_.entry.map(_.name)), None +: entries.map(e => Some(e.name)))
    assertEqualsDouble(rows(1).fraction, 0.74, 1e-9)
    assertEqualsDouble(rows(6).fraction, 0.0, 1e-9)

  test("rows of entries in the delete script start with the mark, the other rows are unchanged"):
    val entries =
      Vector(dirE("build"), fileE("a.txt", 250), linkE("lnk", "/etc/hosts"), dirE("secret", readable = false))
    val sizes = Map(dir / "build" -> stats(740), dir / "secret" -> stats(0))
    def rows(scripted: Boolean) = entries.map(FilesLogic.row(_, sizes, 1000L, scripted = scripted))
    assertEquals(
      rows(scripted = true).map(r => (r.name, r.scripted)),
      Vector(("× build/", true), ("× a.txt", true), ("× lnk → /etc/hosts", true), ("× secret/ !", true))
    )
    assertEquals(
      rows(scripted = false).map(r => (r.name, r.scripted)),
      Vector(("build/", false), ("a.txt", false), ("lnk → /etc/hosts", false), ("secret/ !", false))
    )
    assertEquals(rows(scripted = false), entries.map(FilesLogic.row(_, sizes, 1000L)))
    assertEquals(
      rows(scripted = true).map(_.copy(name = "", scripted = false)),
      rows(scripted = false).map(_.copy(name = ""))
    )
    val pending = FilesLogic.row(dirE("src"), Map.empty, 0L, scripted = true)
    assertEquals((pending.name, pending.pending, pending.scripted), ("× src/", true, true))
    assertEquals(
      pending.copy(name = "", scripted = false),
      FilesLogic.row(dirE("src"), Map.empty, 0L).copy(name = "")
    )
    assertEquals(FilesLogic.ParentRow.scripted, false)

  test("the rows of the state mark the entries whose paths are in the delete script"):
    val entries = Vector(fileE("f", 100), dirE("d"), fileE("g", 5))
    val sizes = Map(dir / "d" -> stats(1000))
    val file = ScriptFile.Intact(dir / "delete_files_x.sh", Set(dir / "d", dir / "g", dir / "gone"))
    val s = FilesState(dir, script = ScriptState(file)).listing(FilesLogic.sortBySize(entries, sizes), sizes)
    assertEquals(
      Vector.tabulate(s.rowCount)(s.row).map(r => (r.name, r.scripted)),
      Vector(("..", false), ("× d/", true), ("f", false), ("× g", true))
    )

  test("the root has no .. row, and an empty directory has no rows"):
    val rows = rowsOf(os.root, Vector(Entry("etc", os.root, EntryKind.Dir, 4096L, true, None)), Map.empty)
    assertEquals(rows.map(r => (r.name, r.size)), Vector(("etc/", "…")))
    assertEquals(rowsOf(os.root, Vector.empty, Map.empty), Vector.empty)
    assertEquals(rowsOf(dir, Vector.empty, Map.empty).map(_.name), Vector(".."))

  test("names and link targets are sanitized for the screen"):
    val entry = Entry("bad\u0007\tname", dir, EntryKind.Symlink, 3L, readable = true, Some("t\u001bx"))
    assertEquals(FilesLogic.displayName(entry), "bad name → tx")
    assertEquals(FilesLogic.displayName(entry.copy(linkTarget = None)), "bad name →")

  test("wide names keep their characters, so different names stay apart"):
    assertEquals(FilesLogic.displayName(fileE("报告.txt", 1)), "报告.txt")
    assertEquals(FilesLogic.displayName(dirE("日志 🎉")), "日志 🎉/")
    assertEquals(FilesLogic.deletePrompt(fileE("报告.txt", 1), None), "Delete \"报告.txt\" (file, 1 B)?")
    assertEquals(FilesLogic.deletePrompt(fileE("日志.txt", 1), None), "Delete \"日志.txt\" (file, 1 B)?")

  test("the delete prompt names the type, the grouped item count and the size"):
    assertEquals(
      FilesLogic.deletePrompt(dirE("build"), Some(DirStats(432328704L, 1284L, 0L))),
      "Delete \"build/\" (1 284 items, 412.3 MiB)?"
    )
    assertEquals(
      FilesLogic.deletePrompt(dirE("one"), Some(stats(5000, items = 1))),
      "Delete \"one/\" (1 item, 4.9 KiB)?"
    )
    assertEquals(FilesLogic.deletePrompt(dirE("big"), Some(stats(0, items = 0))), "Delete \"big/\" (0 items, 0 B)?")
    assertEquals(FilesLogic.deletePrompt(dirE("pending"), None), "Delete \"pending/\" (directory)?")
    assertEquals(FilesLogic.deletePrompt(fileE("a.txt", 12288), None), "Delete \"a.txt\" (file, 12.0 KiB)?")
    assertEquals(FilesLogic.deletePrompt(linkE("lnk", "/etc/hosts"), None), "Delete \"lnk\" (symlink, 10 B)?")
    val fifo = Entry("pipe", dir, EntryKind.Other, 0L, readable = true, None)
    assertEquals(FilesLogic.deletePrompt(fifo, None), "Delete \"pipe\" (special file, 0 B)?")
    assertEquals(FilesLogic.deletePrompt(fileE("x\u0007y", 1), None), "Delete \"xy\" (file, 1 B)?")

  test("invalidate drops the path, everything below it and the directories above it"):
    val sizes = Seq(
      os.root / "data",
      dir / "src",
      dir / "src" / "main",
      dir / "src" / "main" / "scala",
      dir / "srcx",
      dir / "docs",
      dir / "docs" / "api"
    ).map(_ -> stats(1)).toMap
    assertEquals(
      FilesLogic.invalidate(sizes, dir / "src" / "main").keySet,
      Set(dir / "srcx", dir / "docs", dir / "docs" / "api")
    )
    assertEquals(FilesLogic.invalidate(sizes, os.root / "elsewhere"), sizes)
    assertEquals(FilesLogic.invalidate(sizes, dir / "sr"), sizes - os.root / "data", "only whole names match")
    assertEquals(FilesLogic.invalidate(sizes, os.root), Map.empty, "the root is above everything")
    assertEquals(FilesLogic.invalidate(sizes + (os.root -> stats(1)), dir).keySet, Set.empty)

  test("bounded keeps the sizes nearest to the directory shown once the cache passes its limit"):
    val here = dir / "home"
    val near = Seq(dir, here, here / "a", here / "b")
    val step2 = Seq(dir / "srv", here / "a" / "x")
    val step3 = Seq(os.root / "etc", dir / "srv" / "www", here / "a" / "x" / "y")
    val sizes = (near ++ step2 ++ step3).map(_ -> stats(1)).toMap
    assertEquals(FilesLogic.bounded(sizes, here, sizes.size), sizes, "within the limit nothing is dropped")
    assertEquals(FilesLogic.bounded(sizes, here, 8).keySet, (near ++ step2).toSet)
    assertEquals(FilesLogic.bounded(sizes, here, 2).keySet, near.toSet, "the entries of the directory always stay")

  test("bounded leaves room for as many new sizes as it keeps beyond the ones next to the directory shown"):
    val here = dir / "home"
    val near = Seq(dir, here) ++ (1 to 5).map(i => here / s"e$i")
    val step2 = Seq(dir / "srv", here / "e1" / "x")
    val step3 = Seq(os.root / "etc", dir / "srv" / "www")
    val sizes = (near ++ step2 ++ step3).map(_ -> stats(1)).toMap
    assertEquals(FilesLogic.bounded(sizes, here, 10).keySet, near.toSet, "3 places left, at most 1 kept")
    assertEquals(FilesLogic.bounded(sizes, here, 10 + 4).keySet, sizes.keySet, "within the limit")
    assertEquals(FilesLogic.bounded(sizes + (os.root / "x" -> stats(1)), here, 11).keySet, (near ++ step2).toSet)
    assertEquals(FilesLogic.bounded(sizes, os.root, 2).keySet, Set(os.root / "etc", dir), "around the root")

  test("the delete note tells success, a complete failure or how many entries are left"):
    assertEquals(
      FilesLogic.deleteNote(dirE("build"), DeleteResult(12, 0, None)),
      Note(StatusLevel.Ok, "Deleted \"build/\"")
    )
    assertEquals(
      FilesLogic
        .deleteNote(fileE("a.txt", 1), DeleteResult(0, 1, Some("Permission denied: /data/a.txt"))),
      Note(StatusLevel.Error, "Could not delete \"a.txt\"", Some(NoteDetail.Cut("Permission denied: /data/a.txt")))
    )
    assertEquals(
      FilesLogic.deleteNote(dirE("big"), DeleteResult(5, 1284, Some("Permission denied: /data/big/x"))),
      Note(
        StatusLevel.Warn,
        "1 284 entries could not be deleted",
        Some(NoteDetail.Cut("Permission denied: /data/big/x"))
      )
    )
    assertEquals(FilesLogic.deleteNote(dirE("one"), DeleteResult(3, 1, None)).text, "1 entry could not be deleted")

  private val scriptHome = Some(os.root / "home" / "me")
  private val scriptPath = os.root / "home" / "me" / "project" / "delete_files_2026-11-02_10-15-30.sh"
  private val shownScript = Some(NoteDetail.Wrapped("~/project/delete_files_2026-11-02_10-15-30.sh"))

  test("shownPath writes $HOME as ~, only for what is below it, and sanitizes"):
    assertEquals(FilesLogic.shownPath(scriptPath, scriptHome), "~/project/delete_files_2026-11-02_10-15-30.sh")
    assertEquals(FilesLogic.shownPath(scriptPath, None), scriptPath.toString)
    assertEquals(FilesLogic.shownPath(os.root / "home" / "meme" / "x.sh", scriptHome), "/home/meme/x.sh")
    assertEquals(FilesLogic.shownPath(os.root / "x.sh", Some(os.root)), "/x.sh")
    assert(!FilesLogic.shownPath(os.root / "a\nb" / "x.sh", None).contains('\n'))

  test("the added note counts the entries, with the script's path below it"):
    assertEquals(
      FilesLogic.addedNote(scriptPath, 3, scriptHome),
      Note(StatusLevel.Ok, "Added to the delete script (3 entries)", shownScript)
    )
    assertEquals(FilesLogic.addedNote(scriptPath, 1, None).text, "Added to the delete script (1 entry)")
    assertEquals(FilesLogic.addedNote(scriptPath, 1, None).detail, Some(NoteDetail.Wrapped(scriptPath.toString)))
    assertEquals(FilesLogic.addedNote(scriptPath, 1284, scriptHome).text.takeRight(15), "(1 284 entries)")

  test("the other delete script notes have their level and text, with the script's path below them"):
    assertEquals(
      FilesLogic.alreadyNote(scriptPath, scriptHome),
      Note(StatusLevel.Info, "Already in the delete script", shownScript)
    )
    assertEquals(
      FilesLogic.scriptGoneNote(scriptPath, scriptHome),
      Note(StatusLevel.Warn, "The delete script is gone: d starts a new one", shownScript)
    )
    assertEquals(
      FilesLogic.scriptDamagedNote(scriptPath, scriptHome),
      Note(StatusLevel.Error, "The script has a cut-off line: don't run it", shownScript)
    )

  test("the note of an entry that got only a comment says why"):
    def text(reason: SkipReason) = FilesLogic.skippedNote(scriptPath, reason, scriptHome).text
    assertEquals(
      FilesLogic.skippedNote(scriptPath, SkipReason.MountsBelow(2), scriptHome),
      Note(StatusLevel.Warn, "Not added: 2 mount points at or below it", shownScript)
    )
    assertEquals(text(SkipReason.InvalidName), "Not added: the name is not valid UTF-8")
    assertEquals(
      text(SkipReason.MountsUnknown(MountLookupError.TableUnreadable)),
      "Not added: the mount table can't be read"
    )
