package owl.files

import java.nio.charset.StandardCharsets

import scala.scalanative.posix.sys.stat
import scala.scalanative.unsigned.*

import owl.sys.Posix
import owl.testkit.FakeScriptSink
import owl.testkit.TempDirs.{file, withTempDir}
import owl.util.DateTime

class DeleteScriptSuite extends munit.FunSuite:
  private val start = DateTime(2026, 11, 2, 10, 15, 30)
  private val at = DateTime(2026, 11, 2, 10, 16, 2)
  private val dir = os.root / "home" / "user"

  private val cwd = os.root / "work"
  private val home = os.root / "home" / "me"
  private val name = "delete_files_2026-11-02_10-15-30.sh"
  private val header = DeleteScript.header(start, name)

  private def assumeNotRoot(): Unit = assume(!Posix.isRoot, "root ignores file permissions")

  /** The lines of a file entry at `p`. */
  private def lines(p: os.Path): String =
    DeleteScript
      .entry(Entry(p.last, p / os.up, EntryKind.File, 1L, readable = true, None), None, at, BelowDir.NoMounts)
      .text

  test("the file name has the session start in local time, without colons"):
    assertEquals(DeleteScript.fileName(start), "delete_files_2026-11-02_10-15-30.sh")
    assertEquals(DeleteScript.fileName(DateTime(987, 1, 9, 0, 5, 7)), "delete_files_0987-01-09_00-05-07.sh")

  test("the header names the session start and how to run the script"):
    assertEquals(
      DeleteScript.header(start, DeleteScript.fileName(start)),
      """#!/usr/bin/env bash
        |# Delete script written by owl, session started 2026-11-02 10:15:30.
        |# Nothing has been deleted yet. Review the commands, then run:  bash delete_files_2026-11-02_10-15-30.sh
        |# Mounts added below a listed directory after it was collected would be emptied: check before running.
        |set -u
        |
        |""".stripMargin
    )

  test("quote uses single quotes, with ' written as '\\''"):
    assertEquals(DeleteScript.quote("plain"), "'plain'")
    assertEquals(DeleteScript.quote("with space"), "'with space'")
    assertEquals(DeleteScript.quote("it's"), "'it'\\''s'")
    assertEquals(DeleteScript.quote("''"), "''\\'''\\'''")
    assertEquals(DeleteScript.quote("-rf"), "'-rf'")
    assertEquals(DeleteScript.quote("$HOME `x` \\ \"*\""), "'$HOME `x` \\ \"*\"'")
    assertEquals(DeleteScript.quote(""), "''")

  test("quote keeps non-ASCII names as they are"):
    assertEquals(DeleteScript.quote("Grüße 日本 🦉"), "'Grüße 日本 🦉'")

  test("quote uses $'…' for control characters, so the command stays on one line"):
    assertEquals(DeleteScript.quote("a\nb"), "$'a\\012b'")
    assertEquals(DeleteScript.quote("a\tb"), "$'a\\011b'")
    assertEquals(DeleteScript.quote("it's\n\\"), "$'it\\'s\\012\\\\'")
    // octal escapes have three digits, so a following digit can't join them
    assertEquals(DeleteScript.quote("\u00017"), "$'\\0017'")
    assertEquals(DeleteScript.quote("x\u001by\u007f"), "$'x\\033y\\177'")
    assertEquals(DeleteScript.quote("Grüße\n"), "$'Grüße\\012'")
    assert(!DeleteScript.quote("a\nb\rc").exists(_ < ' '))

  test("quote writes C1 controls, format characters and separators as the octal escapes of their UTF-8 bytes"):
    assertEquals(DeleteScript.quote("a\u0085b"), "$'a\\302\\205b'")
    assertEquals(DeleteScript.quote("\u009b31m"), "$'\\302\\23331m'")
    assertEquals(DeleteScript.quote("rtl\u202Ex"), "$'rtl\\342\\200\\256x'")
    assertEquals(DeleteScript.quote("a\u2028b\u2029"), "$'a\\342\\200\\250b\\342\\200\\251'")
    // a format character outside the BMP, in a name that also keeps a raw emoji
    assertEquals(DeleteScript.quote("🦉\uDB40\uDC01"), "$'🦉\\363\\240\\200\\201'")

  test("a directory goes with rm -rf, its item count and size in the comment"):
    val e = Entry("build", dir / "project", EntryKind.Dir, 4096L, readable = true, None)
    assertEquals(
      DeleteScript.entry(e, Some(DirStats(432329523L, 1284L, 0L)), at, BelowDir.NoMounts).text,
      "# 2026-11-02 10:16:02  directory, 1 284 items, 412.3 MiB\nrm -rf -- '/home/user/project/build'\n"
    )
    assertEquals(
      DeleteScript.entry(e, Some(DirStats(4096L, 1L, 0L)), at, BelowDir.NoMounts).text,
      "# 2026-11-02 10:16:02  directory, 1 item, 4.0 KiB\nrm -rf -- '/home/user/project/build'\n"
    )

  test("a directory whose size is not known has just its type in the comment"):
    val e = Entry("it's new", dir, EntryKind.Dir, 4096L, readable = true, None)
    assertEquals(
      DeleteScript.entry(e, None, at, BelowDir.NoMounts).text,
      "# 2026-11-02 10:16:02  directory\nrm -rf -- '/home/user/it'\\''s new'\n"
    )

  test("files, symlinks and special files go with rm -f, and -- comes before a name starting with -"):
    val file = Entry("debian.iso", dir, EntryKind.File, 2254857830L, readable = true, None)
    assertEquals(
      DeleteScript.entry(file, None, at, BelowDir.NoMounts).text,
      "# 2026-11-02 10:16:02  file, 2.1 GiB\nrm -f -- '/home/user/debian.iso'\n"
    )
    val link = Entry("latest", dir, EntryKind.Symlink, 13L, readable = true, Some("build/app.jar"))
    assertEquals(
      DeleteScript.entry(link, None, at, BelowDir.NoMounts).text,
      "# 2026-11-02 10:16:02  symlink, 13 B\nrm -f -- '/home/user/latest'\n"
    )
    val fifo = Entry("-pipe", dir, EntryKind.Other, 0L, readable = true, None)
    assertEquals(
      DeleteScript.entry(fifo, None, at, BelowDir.NoMounts).text,
      "# 2026-11-02 10:16:02  special file, 0 B\nrm -f -- '/home/user/-pipe'\n"
    )

  test("a name with a newline stays one command on one line"):
    val e = Entry("two\nlines", dir, EntryKind.File, 1L, readable = true, None)
    val lines = DeleteScript.entry(e, None, at, BelowDir.NoMounts).text.linesIterator.toVector
    assertEquals(lines, Vector("# 2026-11-02 10:16:02  file, 1 B", "rm -f -- $'/home/user/two\\012lines'"))

  test("a name that was not valid UTF-8 gets no command, as it could name another file"):
    val e = Entry("bad\uFFFDname", dir, EntryKind.File, 1L, readable = true, None)
    assertEquals(
      DeleteScript.entry(e, None, at, BelowDir.NoMounts),
      ScriptLines.CommentOnly(
        "# 2026-11-02 10:16:02  file, 1 B\n# not written: the name '/home/user/bad\uFFFDname' is not valid UTF-8, so this command could delete another file\n",
        SkipReason.InvalidName
      )
    )

  test("a directory with mount points below it gets no command, as rm -rf would empty them"):
    val e = Entry("build", dir, EntryKind.Dir, 4096L, readable = true, None)
    assertEquals(
      DeleteScript.entry(e, None, at, BelowDir.Mounts(2)),
      ScriptLines.CommentOnly(
        "# 2026-11-02 10:16:02  directory\n# not written: 2 mount points at or below '/home/user/build' would be emptied\n",
        SkipReason.MountsBelow(2)
      )
    )

  test("a directory that may have mount points below it gets no command either"):
    val e = Entry("build", dir, EntryKind.Dir, 4096L, readable = true, None)
    assertEquals(
      DeleteScript.entry(e, None, at, BelowDir.Unknown(MountLookupError.TableUnreadable)),
      ScriptLines.CommentOnly(
        "# 2026-11-02 10:16:02  directory\n# not written: can't tell if '/home/user/build' has mount points that rm -rf would empty: the mount table can't be read\n",
        SkipReason.MountsUnknown(MountLookupError.TableUnreadable)
      )
    )

  test("a comment names the entry on one line, however its name looks"):
    val e = Entry("a\nrm -rf x", dir, EntryKind.Dir, 4096L, readable = true, None)
    val text = DeleteScript.entry(e, None, at, BelowDir.Mounts(1)).text
    assertEquals(text.linesIterator.count(_.startsWith("#")), 2, text)
    assertEquals(text.linesIterator.size, 2, text)
    assert(text.contains("$'/home/user/a\\012rm -rf x'"), text)

  test("a file gets its command whatever is said about mount points"):
    val e = Entry("a", dir, EntryKind.File, 1L, readable = true, None)
    assert(
      DeleteScript.entry(e, None, at, BelowDir.Unknown(MountLookupError.TableEmpty)).isInstanceOf[ScriptLines.Command],
      e
    )

  test("BelowDir: mount points that can't be told are not taken for none"):
    assertEquals(
      BelowDir.of(Left(MountLookupError.TableUnreadable)),
      BelowDir.Unknown(MountLookupError.TableUnreadable)
    )
    assertEquals(BelowDir.of(Right(Set.empty)), BelowDir.NoMounts)
    assertEquals(BelowDir.of(Right(Set("/a", "/b"))), BelowDir.Mounts(2))

  test("add: the first entry creates the script in the start directory, with the header and the entry"):
    val sink = FakeScriptSink()
    val first = lines(dir / "a")
    assertEquals(DeleteScript.add(sink, cwd, List(home), start, None, first), Right(cwd / name))
    assertEquals(sink.files.toMap, Map(cwd / name -> (header + first)))

  test("add: with the session's script known, it appends and writes the header no second time"):
    val sink = FakeScriptSink()
    val (a, b, c) = (lines(dir / "a"), lines(dir / "b"), lines(dir / "c"))
    val path = DeleteScript.add(sink, cwd, List(home), start, None, a).fold(e => fail(e.message), identity)
    assertEquals(DeleteScript.add(sink, cwd, List(home), start, Some(path), b), Right(path))
    assertEquals(DeleteScript.add(sink, cwd, List(home), start, Some(path), c), Right(path))
    assertEquals(sink.creates.toList, List(cwd / name))
    assertEquals(sink.files(path), header + a + b + c)
    assertEquals(sink.files(path).split("#!/usr/bin/env bash", -1).length, 2)

  test("add: an unwritable start directory falls back to $HOME"):
    val sink = FakeScriptSink(cwd)
    val first = lines(dir / "a")
    assertEquals(DeleteScript.add(sink, cwd, List(home), start, None, first), Right(home / name))
    assertEquals(sink.files.toMap, Map(home / name -> (header + first)))

  test("add: when neither place can be written, the error names both"):
    val sink = FakeScriptSink(cwd, home)
    val error = DeleteScript.add(sink, cwd, List(home), start, None, lines(dir / "a"))
    assertEquals(
      error,
      Left(
        ScriptError.NoPlace(
          List(
            ScriptError.Create(cwd / name, "Permission denied"),
            ScriptError.Create(home / name, "Permission denied")
          )
        )
      )
    )
    assertEquals(
      error.left.map(_.message),
      Left(s"Delete script not written: Permission denied: ${cwd / name}; Permission denied: ${home / name}")
    )
    assert(sink.files.isEmpty)

  test("add: a partial file left in the start directory stops it, so the user learns of it"):
    val sink = FakeScriptSink()
    val partial = ScriptError.Partial(cwd / name, "boom")
    sink.createErrors(cwd / name) = partial
    assertEquals(DeleteScript.add(sink, cwd, List(home), start, None, lines(dir / "a")), Left(partial))
    assert(sink.files.isEmpty)

  test("add: a start directory that can't keep the file private falls back to $HOME"):
    val sink = FakeScriptSink()
    sink.createErrors(cwd / name) = ScriptError.NotKept(cwd / name)
    assertEquals(DeleteScript.add(sink, cwd, List(home), start, None, lines(dir / "a")), Right(home / name))
    assertEquals(sink.files.keySet.toSet, Set(home / name))

  test("add: a start directory that is $HOME is tried once"):
    val sink = FakeScriptSink(home)
    assertEquals(
      DeleteScript.add(sink, home, List(home), start, None, lines(dir / "a")),
      Left(ScriptError.NoPlace(List(ScriptError.Create(home / name, "Permission denied"))))
    )

  test("add: a failing append gives the error, and creates nothing"):
    val sink = FakeScriptSink()
    assertEquals(
      DeleteScript.add(sink, cwd, List(home), start, Some(cwd / name), lines(dir / "a")),
      Left(ScriptError.Missing(cwd / name))
    )
    assert(sink.files.isEmpty)

  test("OsScriptSink: creates the script with mode 0744 under the umask 022"):
    withTempDir: tmp =>
      val old = stat.umask(Integer.parseInt("022", 8).toUInt)
      try assertEquals(OsScriptSink.create(tmp / name, "x\n"), Right(()))
      finally stat.umask(old)
      assertEquals(os.perms(tmp / name).toString, "rwxr--r--")

  test("OsScriptSink: appends keep the earlier bytes"):
    withTempDir: tmp =>
      val first = lines(tmp / "Grüße")
      val path = DeleteScript.add(OsScriptSink, tmp, Nil, start, None, first).fold(e => fail(e.message), identity)
      assertEquals(path, tmp / name)
      val before = os.read.bytes(path)
      assertEquals(before.toSeq, (header + first).getBytes(StandardCharsets.UTF_8).toSeq)
      val second = lines(tmp / "two\nlines")
      assertEquals(DeleteScript.add(OsScriptSink, tmp, Nil, start, Some(path), second), Right(path))
      val after = os.read.bytes(path)
      assertEquals(after.take(before.length).toSeq, before.toSeq)
      assertEquals(os.read(path), header + first + second)

  test("OsScriptSink: create refuses an existing file, a symlink and a dangling symlink"):
    withTempDir: tmp =>
      val target = file(tmp / "target", 3)
      os.symlink(tmp / "link", target)
      os.symlink(tmp / "dangling", tmp / "nowhere")
      for p <- Seq(target, tmp / "link", tmp / "dangling") do
        assertEquals(OsScriptSink.create(p, "x\n"), Left(ScriptError.Exists(p)))
      assertEquals(os.read(target), "xxx")
      assert(!os.exists(tmp / "nowhere", followLinks = false))

  test("OsScriptSink: a file already at the name in the start directory is left alone, and the next place is used"):
    withTempDir: tmp =>
      val (first, second) = (tmp / "first", tmp / "second")
      os.makeDir(second)
      file(first / name, 3)
      assertEquals(
        DeleteScript.add(OsScriptSink, first, List(second), start, None, lines(dir / "a")),
        Right(second / name)
      )
      assertEquals(os.read(first / name), "xxx")

  /** A script made by owl at `tmp / name`. */
  private def created(tmp: os.Path): os.Path =
    DeleteScript.add(OsScriptSink, tmp, Nil, start, None, lines(dir / "a")).fold(e => fail(e.message), identity)

  test("OsScriptSink: append never creates a file or writes through a symlink"):
    withTempDir: tmp =>
      val target = created(tmp)
      val before = os.read(target)
      os.symlink(tmp / "link", target)
      assertEquals(OsScriptSink.append(tmp / "gone", "x\n"), Left(ScriptError.Missing(tmp / "gone")))
      assertEquals(OsScriptSink.append(tmp / "link", "x\n"), Left(ScriptError.NotRegular(tmp / "link")))
      assert(!os.exists(tmp / "gone", followLinks = false))
      assertEquals(os.read(target), before)

  test("OsScriptSink: missing is true only if nothing is at the path, not even a dangling symlink"):
    withTempDir: tmp =>
      val script = created(tmp)
      os.symlink(tmp / "dangling", tmp / "nowhere")
      assert(!OsScriptSink.missing(script))
      assert(!OsScriptSink.missing(tmp / "dangling"))
      assert(OsScriptSink.missing(tmp / "gone"))
      assert(OsScriptSink.missing(tmp / "no-dir" / "gone"))

  test("OsScriptSink: append refuses a file put at the path that the group or others can write"):
    withTempDir: tmp =>
      val path = created(tmp)
      val theirs = "#!/usr/bin/env bash\necho theirs\n"
      os.remove(path)
      os.write(path, theirs)
      for perms <- Seq("rw-rw-r--", "rw-r--rw-") do
        os.perms.set(path, perms)
        assertEquals(OsScriptSink.append(path, "x\n"), Left(ScriptError.NotPrivate(path)), perms)
        assertEquals(os.read(path), theirs, perms)

  test("OsScriptSink: append refuses a file with another hard link"):
    withTempDir: tmp =>
      val path = created(tmp)
      val before = os.read(path)
      os.hardlink(tmp / "other", path)
      assertEquals(OsScriptSink.append(path, "x\n"), Left(ScriptError.NotPrivate(path)))
      assertEquals(os.read(path), before)

  test("OsScriptSink: append goes on after the user replaced the script with their own edit, as sed -i does"):
    withTempDir: tmp =>
      val path = created(tmp)
      val edited = header + "# edited\n"
      os.write(tmp / "edit.tmp", edited, perms = "rwxr--r--")
      os.perms.set(tmp / "edit.tmp", "rwxr--r--")
      os.move(tmp / "edit.tmp", path, replaceExisting = true)
      assertEquals(OsScriptSink.append(path, "# more\n"), Right(()))
      assertEquals(os.read(path), edited + "# more\n")

  test("OsScriptSink: an entry appended to an edit without a final newline stays out of the last command"):
    val bash = findBash()
    assume(bash.nonEmpty, "bash not found")
    withTempDir: tmp =>
      val work = tmp / "work"
      file(work / "edited", 1)
      file(work / "added", 1)
      file(work / "1", 1)
      file(work / "B", 1)
      val path = created(tmp)
      os.write.over(path, s"$header${lines(work / "edited").stripSuffix("\n")}", perms = "rwx------")
      assertEquals(OsScriptSink.append(path, lines(work / "added")), Right(()))
      assertEquals(runBash(bash.get, work, path.toString), (0, ""))
      assertEquals(os.list(work).map(_.last).toSet, Set("1", "B"))

  test("OsScriptSink: a read-only start directory falls back to the second directory"):
    assumeNotRoot()
    withTempDir: tmp =>
      val (locked, other) = (tmp / "locked", tmp / "home")
      os.makeDir(locked)
      os.makeDir(other)
      os.perms.set(locked, "r-x------")
      assertEquals(
        DeleteScript.add(OsScriptSink, locked, List(other), start, None, lines(dir / "a")),
        Right(other / name)
      )
      assert(!os.exists(locked / name))

  test("OsScriptSink: when neither directory can be written, the error names both"):
    assumeNotRoot()
    withTempDir: tmp =>
      val (locked, other) = (tmp / "locked", tmp / "home")
      for d <- Seq(locked, other) do
        os.makeDir(d)
        os.perms.set(d, "r-x------")
      assertEquals(
        DeleteScript.add(OsScriptSink, locked, List(other), start, None, lines(dir / "a")),
        Left(
          ScriptError.NoPlace(
            List(
              ScriptError.Create(locked / name, "Permission denied"),
              ScriptError.Create(other / name, "Permission denied")
            )
          )
        )
      )

  test("OsScriptSink: append refuses a FIFO swapped in at the path"):
    withTempDir: tmp =>
      val fifo = tmp / "fifo"
      val made =
        try ProcessBuilder("mkfifo", fifo.toString).start().waitFor() == 0
        catch case _: java.io.IOException => false
      assume(made, "mkfifo not found")
      assertEquals(OsScriptSink.append(fifo, "x\n"), Left(ScriptError.NotRegular(fifo)))

  /** bash at a usual place or on the `PATH`, if there is one. */
  private def findBash(): Option[os.Path] =
    val onPath = sys.env.get("PATH").toSeq.flatMap(_.split(':')).filter(_.startsWith("/")).map(os.Path(_) / "bash")
    (Seq(os.root / "bin" / "bash", os.root / "usr" / "bin" / "bash") ++ onPath).find(p => os.isFile(p))

  /** Runs bash on `args` in `work`, and gives its exit code and output. */
  private def runBash(bash: os.Path, work: os.Path, args: String*): (Int, String) =
    val process = ProcessBuilder((bash.toString +: args)*).directory(work.toIO).redirectErrorStream(true).start()
    val output = String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    (process.waitFor(), output)

  /** The script of a session with the `entries` in `dir`. */
  private def scriptOf(dir: os.Path, entries: Seq[Entry]): os.Path =
    entries
      .foldLeft(Option.empty[os.Path]): (existing, e) =>
        Some(
          DeleteScript
            .add(OsScriptSink, dir, Nil, start, existing, DeleteScript.entry(e, None, at, BelowDir.NoMounts).text)
            .fold(error => fail(error.message), identity)
        )
      .get

  test("bash runs the script: exactly the listed entries go, tricky names too, and symlink targets stay"):
    val bash = findBash()
    assume(bash.nonEmpty, "bash not found")
    withTempDir: tmp =>
      val work = tmp / "work"
      val keep = tmp / "keep"
      file(keep / "kept.txt", 4)
      os.makeDir.all(keep / "kept-dir")
      file(keep / "kept-dir" / "inner", 2)
      // listed
      file(work / "build" / "classes" / "A.class", 10)
      file(work / "build" / ".hidden", 1)
      os.makeDir.all(work / "build" / "empty")
      val tricky = Seq(
        "with space",
        "it's",
        "-rf",
        "-",
        "two\nlines",
        "Grüße 日本 🦉",
        "tab\there",
        "$HOME",
        "*",
        // the escapes of $'…': a quote and a backslash, and octal ones that a following digit must not join
        "it's\nnew",
        "back\\slash\n",
        "ctl\u00017",
        "esc\u001bx\u007f",
        // octal escapes of UTF-8 bytes
        "c1\u0085\u009bx",
        "rtl\u202Ex",
        "sep\u2028x",
        "tag\uDB40\uDC01x"
      )
      tricky.foreach(n => file(work / n, 3))
      os.symlink(work / "to-file", keep / "kept.txt")
      os.symlink(work / "to-dir", keep / "kept-dir")
      os.symlink(work / "dangling", work / "nowhere")
      // not listed, some of them what a wrong escape would name
      val others = Set(
        "with",
        "space",
        "it",
        "s",
        "two",
        "survivor.txt",
        "src",
        "ctl\u0001",
        "ctl\u00017x",
        "back\\\\slash\n",
        "it\\'s\nnew",
        "c1\u0085x",
        "rtlx"
      )
      others.filterNot(_ == "src").foreach(n => file(work / n, 1))
      os.makeDir.all(work / "src" / "main")
      val listed = Set("build", "to-file", "to-dir", "dangling") ++ tricky
      val entries = OsFileSource.list(work, () => false, _ => ()).fold(fail(_), identity)
      assertEquals(entries.map(_.name).toSet, listed ++ others)
      val path = scriptOf(tmp, entries.filter(e => listed(e.name)).sortBy(_.name))
      assertEquals(os.read(path).linesIterator.count(_.startsWith("rm ")), listed.size)
      assertEquals(runBash(bash.get, work, path.toString), (0, ""))
      assertEquals(os.list(work).map(_.last).toSet, others)
      assert(os.isDir(work / "src" / "main"))
      assertEquals(os.read(keep / "kept.txt"), "xxxx")
      assertEquals(os.read(keep / "kept-dir" / "inner"), "xx")
      assert(os.exists(path))

  test("a listed name that is not valid UTF-8 gets no command, and the script deletes neither it nor its decoded twin"):
    val bash = findBash()
    assume(bash.nonEmpty, "bash not found")
    withTempDir: tmp =>
      val work = tmp / "work"
      os.makeDir(work)
      try
        assertEquals(runBash(bash.get, work, "-c", "touch $'bad\\xff' $'bad\\xef\\xbf\\xbd'"), (0, ""))
        val entries = OsFileSource.list(work, () => false, _ => ()).fold(fail(_), identity)
        assertEquals(entries.size, 2, entries)
        for e <- entries do
          assert(DeleteScript.entry(e, None, at, BelowDir.NoMounts).isInstanceOf[ScriptLines.CommentOnly], e)
        val path = scriptOf(tmp, entries)
        assertEquals(os.read(path).linesIterator.count(_.startsWith("rm ")), 0)
        assertEquals(runBash(bash.get, work, path.toString), (0, ""))
        assertEquals(runBash(bash.get, work, "-c", "ls -A | wc -l")._2.trim, "2")
      // os-lib can't remove a name that is not valid UTF-8, as it could not name it
      finally runBash(bash.get, tmp, "-c", "rm -rf work")
