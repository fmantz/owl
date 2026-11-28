package owl.files

import scala.collection.mutable

import owl.sys.Posix
import owl.testkit.TempDirs.{file, withTempDir}

class FileSourceSuite extends munit.FunSuite:
  private val fs = OsFileSource
  private val never = () => false

  private def lsize(p: os.Path): Long = os.stat(p, followLinks = false).size

  private def perms(p: os.Path, s: String): Unit = os.perms.set(p, os.PermSet.fromString(s))

  private def id(p: os.Path): Option[FileId] =
    Posix.statAt(Posix.AtCwd, p.toString).toOption.map(st => FileId(st.dev, st.ino))

  /** The entry of `p` as listing its directory gives it. */
  private def listed(p: os.Path): Entry =
    fs.list(p / os.up).fold(fail(_), identity).find(_.path == p).getOrElse(fail(s"$p is not listed"))

  private def delete(p: os.Path, progress: Int => Unit, cancelled: () => Boolean): DeleteResult =
    fs.delete(listed(p), progress, cancelled)

  private def assumeNotRoot(): Unit = assume(!Posix.isRoot, "root ignores file permissions")

  test("list gives every entry with its kind, lstat size and symlink target"):
    withTempDir: root =>
      file(root / "a.txt", 100)
      os.makeDir(root / "dir")
      os.symlink(root / "link", os.sub / "a.txt")
      val entries = fs.list(root).fold(fail(_), identity).sortBy(_.name)
      assertEquals(entries.map(_.name), Vector("a.txt", "dir", "link"))
      assert(entries.forall(_.dir eq root), "the entries share the path of their directory")
      assertEquals(
        entries,
        Vector(
          Entry("a.txt", root, EntryKind.File, 100L, readable = true, None, id(root / "a.txt")),
          Entry("dir", root, EntryKind.Dir, lsize(root / "dir"), readable = true, None, id(root / "dir")),
          Entry("link", root, EntryKind.Symlink, 5L, readable = true, Some("a.txt"), id(root / "link"))
        )
      )

  test("list of a missing path or a file is a readable Left"):
    withTempDir: root =>
      file(root / "a.txt", 1)
      assertEquals(fs.list(root / "nope"), Left(s"No such file or directory: ${root / "nope"}"))
      assertEquals(fs.list(root / "a.txt"), Left(s"Not a directory: ${root / "a.txt"}"))

  test("list reports the entries read so far and stops once cancelled"):
    withTempDir: root =>
      (1 to 5).foreach(i => file(root / s"f$i", 1))
      val reads = mutable.ListBuffer.empty[Int]
      assertEquals(fs.list(root, never, reads += _).map(_.size), Right(5))
      assertEquals(reads.toList, List(1, 2, 3, 4, 5))
      reads.clear()
      assertEquals(fs.list(root, () => reads.size >= 2, reads += _).map(_.size), Right(2))
      assertEquals(reads.toList, List(1, 2))

  test("walk sums the apparent sizes and counts every entry below the directory"):
    withTempDir: root =>
      file(root / "f1", 1000)
      file(root / "sub" / "f2", 2000)
      file(root / "sub" / "deeper" / "f3", 3000)
      os.makeDir(root / "empty")
      val dirs = Seq(root, root / "sub", root / "sub" / "deeper", root / "empty").map(lsize).sum
      val seen = mutable.ListBuffer.empty[(os.Path, DirStats)]
      val stats = fs.walk(root, never, (p, s) => seen += p -> s)
      assertEquals(stats, DirStats(6000L + dirs, 6L, 0L))
      val deeper = DirStats(3000L + lsize(root / "sub" / "deeper"), 1L, 0L)
      val sub = DirStats(5000L + lsize(root / "sub") + lsize(root / "sub" / "deeper"), 3L, 0L)
      assertEquals(
        seen.toMap,
        Map(
          root / "sub" / "deeper" -> deeper,
          root / "sub" -> sub,
          root / "empty" -> DirStats(lsize(root / "empty"), 0L, 0L)
        )
      )
      assert(seen.indexWhere(_._1 == root / "sub" / "deeper") < seen.indexWhere(_._1 == root / "sub"), seen)

  test("a symlink to a big file or directory counts only its own size and is not followed"):
    withTempDir: root =>
      file(root / "big", 1 << 20)
      file(root / "bigdir" / "inner", 1 << 20)
      os.makeDir(root / "m")
      os.symlink(root / "m" / "file-link", root / "big")
      os.symlink(root / "m" / "dir-link", root / "bigdir")
      val links = (root / "big").toString.length + (root / "bigdir").toString.length
      assertEquals(fs.walk(root / "m", never), DirStats(lsize(root / "m") + links, 2L, 0L))
      assertEquals(fs.walk(root / "m" / "dir-link", never), DirStats((root / "bigdir").toString.length, 0L, 0L))
      val entries = fs.list(root / "m").fold(fail(_), identity)
      assertEquals(entries.map(_.kind), Vector(EntryKind.Symlink, EntryKind.Symlink))
      assertEquals(
        entries.map(_.size),
        Vector((root / "bigdir").toString.length, (root / "big").toString.length).map(_.toLong)
      )
      assertEquals(entries.map(_.linkTarget), Vector(Some((root / "bigdir").toString), Some((root / "big").toString)))

  test("an unreadable directory or file is flagged, and the listing still succeeds"):
    assumeNotRoot()
    withTempDir: root =>
      file(root / "locked" / "inside", 10)
      file(root / "secret", 10)
      file(root / "open", 10)
      perms(root / "locked", "---------")
      perms(root / "secret", "---------")
      val entries = fs.list(root).fold(fail(_), identity).sortBy(_.name)
      assertEquals(entries.map(e => e.name -> e.readable), Vector("locked" -> false, "open" -> true, "secret" -> false))
      assertEquals(entries.head.kind, EntryKind.Dir)
      assertEquals(fs.list(root / "locked"), Left(s"Permission denied: ${root / "locked"}"))
      // the locked directory counts, its content can't be seen
      assertEquals(fs.walk(root, never).items, 3L)
      assertEquals(fs.walk(root, never).unreadable, 1L)
      assertEquals(fs.walk(root / "locked", never), DirStats(lsize(root / "locked"), 0L, 1L))

  test("walk reports the running count of entries after each one"):
    withTempDir: root =>
      file(root / "f1", 10)
      file(root / "sub" / "f2", 10)
      file(root / "sub" / "deeper" / "f3", 10)
      val counts = mutable.ListBuffer.empty[Long]
      val stats = fs.walk(root, never, (_, _) => (), counts += _)
      assertEquals(counts.toList, (1L to stats.items).toList)

  test("walk goes by directory descriptors, so it sizes a tree deeper than a path can be long"):
    withTempDir: root =>
      // 20 levels of 250-character names: the deepest paths are longer than PATH_MAX (4096), so a walk that stats
      // full paths would count what is down there as unreadable
      val name = "d" * 250
      // a path of the first `n` levels, each named `x`
      def short(n: Int) = (1 to n).foldLeft(root)((p, _) => p / "x")
      // renaming from the deepest level up keeps every path that is used short; undoing it goes from the top down
      def rename(level: Int, from: String, to: String) = os.move(short(level - 1) / from, short(level - 1) / to)
      file(short(20) / "f", 1)
      for level <- 20 to 1 by -1 do rename(level, "x", name)
      try
        val seen = mutable.ListBuffer.empty[os.Path]
        val asked = mutable.ListBuffer.empty[os.Path]
        val stats = fs.walk(root, never, (p, _) => seen += p, known = p => { asked += p; None })
        assertEquals((stats.items, stats.unreadable), (21L, 0L))
        // a path past PATH_MAX is of no use, so the walk doesn't keep one for those levels
        val reachable = (1 to 20).map(n => (1 to n).foldLeft(root)((p, _) => p / name)).filter(_.toString.length < 4096)
        assert(reachable.size < 20, reachable.size)
        assertEquals(seen.toList, reachable.reverse.toList)
        assertEquals(asked.toList, reachable.toList)
      finally for level <- 1 to 20 do rename(level, name, "x")

  test("walk does not enter a directory below whose stats known gives, it counts those"):
    withTempDir: root =>
      file(root / "f", 10)
      file(root / "sub" / "deeper" / "g", 20)
      val cached = DirStats(1000L, 50L, 2L)
      val seen = mutable.ListBuffer.empty[os.Path]
      val counts = mutable.ListBuffer.empty[Long]
      val stats = fs.walk(root, never, (p, _) => seen += p, counts += _, Map(root / "sub" / "deeper" -> cached).get)
      assertEquals(stats, DirStats(lsize(root) + 10L + lsize(root / "sub") + 1000L, 53L, 2L))
      assertEquals(seen.toList, List(root / "sub"))
      assertEquals(counts.last, 53L)

  test("walk stops once cancelled"):
    withTempDir: root =>
      file(root / "sub" / "f", 10)
      val seen = mutable.ListBuffer.empty[os.Path]
      assertEquals(fs.walk(root, () => true, (p, _) => seen += p), DirStats(lsize(root), 0L, 0L))
      assertEquals(seen.toList, Nil)

  test("delete removes a tree bottom-up, removes symlinks but never their targets"):
    withTempDir: root =>
      val keep = file(root / "keep.txt", 10)
      file(root / "keepdir" / "inner", 10)
      val victim = root / "victim"
      file(victim / "a" / "b" / "c.txt", 10)
      file(victim / "d.txt", 10)
      os.symlink(victim / "file-link", keep)
      os.symlink(victim / "dir-link", root / "keepdir")
      val progress = mutable.ListBuffer.empty[Int]
      val result = delete(victim, progress += _, never)
      // c.txt, b, a, d.txt, the two links and victim itself
      assertEquals(result, DeleteResult(7, 0, None))
      assertEquals(progress.toList, (1 to 7).toList)
      assert(!os.exists(victim, followLinks = false))
      assert(os.exists(keep))
      assert(os.exists(root / "keepdir" / "inner"))

  test("delete keeps to the directories it started in when one is swapped for a symlink meanwhile"):
    withTempDir: root =>
      file(root / "keep" / "sub" / "precious", 10)
      file(root / "victim" / "sub" / "f", 10)
      var calls = 0
      // the second check comes once victim is listed, before sub is handled: swap victim for a symlink to keep
      val swap = () =>
        calls += 1
        if calls == 2 then
          os.move(root / "victim", root / "moved")
          os.symlink(root / "victim", root / "keep")
        false
      val result = delete(root / "victim", _ => (), swap)
      assert(os.exists(root / "keep" / "sub" / "precious"), result)
      // f and sub go from where they really were; victim is now the symlink, so rmdir refuses it
      assertEquals(os.list(root / "moved"), IndexedSeq.empty)
      assertEquals((result.deleted, result.failed), (2, 1))
      assertEquals(result.firstError, Some(s"Not a directory: ${root / "victim"}"))

  test("walk counts a mount point below the directory but doesn't enter it"):
    val dev = os.root / "dev"
    def device(p: os.Path) = Posix.statAt(Posix.AtCwd, p.toString).toOption.map(_.dev)
    def nonEmpty(p: os.Path) = scala.util.Try(os.list(p).nonEmpty).getOrElse(false)
    val mounts = scala.util
      .Try(os.list(dev))
      .getOrElse(IndexedSeq.empty)
      .filter: p =>
        os.isDir(p, followLinks = false) && device(p) != device(dev)
    assume(mounts.exists(nonEmpty), "needs a non-empty file system mounted below a readable /dev")
    val seen = mutable.ListBuffer.empty[os.Path]
    fs.walk(dev, never, (p, _) => seen += p)
    assertEquals(seen.filter(p => mounts.exists(p.startsWith)).toList, Nil)
    val inside = mounts.find(nonEmpty).get
    assert(fs.walk(inside, never).items > 0L, "the mount point itself is entered when it is walked")

  test("ownStats and the walks of the directory entries add up to the walk of the directory"):
    withTempDir: root =>
      file(root / "f1", 1000)
      file(root / "sub" / "f2", 2000)
      file(root / "sub" / "deeper" / "f3", 3000)
      os.makeDir(root / "empty")
      os.symlink(root / "link", os.sub / "sub")
      val entries = fs.list(root).fold(fail(_), identity)
      val own = fs.ownStats(root, entries).getOrElse(fail("no own stats"))
      assertEquals(own, DirStats(lsize(root), 0L, 0L))
      val sizes = entries.filter(_.isDir).map(e => e.path -> fs.walk(e.path, never)).toMap
      assertEquals(FilesLogic.dirStats(own, entries, sizes), fs.walk(root, never))
      assertEquals(fs.ownStats(root / "nope", Vector.empty), None)

  test("ownStats goes by the devices the listing saw, without an lstat of each entry"):
    withTempDir: root =>
      os.makeDir(root / "sub")
      file(root / "f", 10)
      val entries = fs.list(root).fold(fail(_), identity)
      // gone since the listing: a new lstat of it would fail, the listed device still tells it is no mount point
      os.remove(root / "sub")
      assertEquals(fs.ownStats(root, entries), Some(DirStats(lsize(root), 0L, 0L)))

  test("list goes into a directory reached through a symlink"):
    withTempDir: root =>
      file(root / "dir" / "a.txt", 7)
      os.symlink(root / "via", os.sub / "dir")
      val entries = fs.list(root / "via").fold(fail(_), identity)
      assertEquals(entries.map(e => (e.path, e.kind, e.size)), Vector((root / "via" / "a.txt", EntryKind.File, 7L)))

  test("list with an expected id fails once the path leads to another directory, and tells the one it opened"):
    withTempDir: root =>
      file(root / "dir" / "a.txt", 7)
      file(root / "other" / "secret", 9)
      val dirId = listed(root / "dir").id
      val opened = mutable.ListBuffer.empty[FileId]
      assertEquals(fs.list(root / "dir", never, _ => (), dirId, opened += _).map(_.map(_.name)), Right(Vector("a.txt")))
      assertEquals(opened.toList, dirId.toList)
      os.remove.all(root / "dir")
      os.symlink(root / "dir", os.sub / "other")
      assertEquals(fs.list(root / "dir", never, _ => (), dirId), Left(s"Changed since it was listed: ${root / "dir"}"))
      assertEquals(fs.list(root / "dir").map(_.map(_.name)), Right(Vector("secret")), "without an id it follows")

  test("ownStats is None for a directory with a mount point in it"):
    val dev = os.root / "dev"
    def device(p: os.Path) = Posix.statAt(Posix.AtCwd, p.toString).toOption.map(_.dev)
    val entries = fs.list(dev).getOrElse(Vector.empty)
    assume(entries.exists(e => e.isDir && device(e.path) != device(dev)), "needs a file system mounted below /dev")
    assertEquals(fs.ownStats(dev, entries), None)

  test("the mount points at or below a directory are the directory itself and those below it, not next to it"):
    val points = Set("/", "/data/build", "/data/build/mnt", "/data/build/mnt/deep", "/data/build2", "/data/buil")
    assertEquals(
      OsFileSource.below(points, "/data/build"),
      Set("/data/build", "/data/build/mnt", "/data/build/mnt/deep")
    )
    assertEquals(OsFileSource.below(points, "/data/build/mnt/deep"), Set("/data/build/mnt/deep"))
    assertEquals(OsFileSource.below(Set("/", "/proc"), "/"), Set("/", "/proc"))

  test("mountsBelow finds the mount points of a directory reached through a symlink"):
    withTempDir: tmp =>
      val atRoot = OsFileSource.mountsBelow(os.root)
      assume(atRoot.isInstanceOf[BelowDir.Mounts], "needs the mount table")
      os.symlink(tmp / "root", os.root)
      assertEquals(OsFileSource.mountsBelow(tmp / "root"), atRoot)

  test("mountsBelow counts a directory that is a mount point itself"):
    val table = scala.util.Try(os.read.lines(os.root / "proc" / "self" / "mountinfo")).getOrElse(Seq.empty)
    assume(OsFileSource.parseMountPoints(table).contains("/proc"), "needs /proc in the mount table")
    assert(OsFileSource.mountsBelow(os.root / "proc").isInstanceOf[BelowDir.Mounts])

  test("mountsBelow finds none at a plain directory, and can't tell for one that is gone"):
    assume(os.exists(os.root / "proc" / "self" / "mountinfo"), "needs the mount table")
    withTempDir: tmp =>
      assertEquals(OsFileSource.mountsBelow(tmp), BelowDir.NoMounts)
      assertEquals(
        OsFileSource.mountsBelow(tmp / "gone"),
        BelowDir.Unknown(MountLookupError.PathUnresolved("No such file or directory"))
      )

  test("a mount table that can't be read or lists nothing is not taken for no mount points"):
    val line = "36 35 98:0 / /mnt rw,noatime master:1 - ext3 /dev/root rw,errors=continue"
    assertEquals(OsFileSource.mountTable(Seq(line)), Right(Set("/mnt")))
    assertEquals(OsFileSource.mountTable(throw java.io.IOException("no /proc")), Left(MountLookupError.TableUnreadable))
    assertEquals(OsFileSource.mountTable(Nil), Left(MountLookupError.TableEmpty))

  test("walks share a mount table up to its age limit, then read it again"):
    var now = 0L
    var reads = 0
    val table = OsFileSource.RecentTable(() => { reads += 1; Right(Set("/")) }, () => now, maxAge = 10L)
    def walkLookup() = OsFileSource.Mounts(1L, None, table()).lookup(Posix.AtCwd, "x", "/x", 1L)
    (1 to 3).foreach(_ => assertEquals(walkLookup(), Right(false)))
    assertEquals(reads, 1)
    now = 9L
    table()
    assertEquals(reads, 1)
    now = 10L
    table()
    table()
    assertEquals(reads, 2)

  test("mount ids tell a mount point apart, unlike the device for a bind mount"):
    withTempDir: root =>
      os.makeDir(root / "sub")
      def mount(p: os.Path) = Posix.mountIdAt(Posix.AtCwd, p.toString)
      assume(mount(os.root).nonEmpty, "needs mount ids from statx (Linux 5.8)")
      assertEquals(mount(root / "sub"), mount(root))
      assertNotEquals(mount(os.root / "proc"), mount(os.root))
      assertEquals(mount(root / "nope"), None)

  test("the mount points of a mountinfo table are read with their escapes undone"):
    val lines = Seq(
      "29 1 8:1 / / rw,relatime shared:1 - ext4 /dev/sda1 rw",
      """70 29 8:1 /home/me/photos /home/me/my\040build/mnt rw,relatime shared:1 - ext4 /dev/sda1 rw""",
      """71 29 8:1 /a /x\134y\011z rw - ext4 /dev/sda1 rw"""
    )
    assertEquals(OsFileSource.parseMountPoints(lines), Set("/", "/home/me/my build/mnt", "/x\\y\tz"))

  test("a bind mount on the same device is neither walked into nor counted by ownStats"):
    // e.g. `mount --bind`, as containers and chroots use it; it needs root to set up, so one that exists is used
    def device(p: os.Path) = Posix.statAt(Posix.AtCwd, p.toString).toOption.map(_.dev)
    val sameDevice = OsFileSource
      .parseMountPoints(scala.util.Try(os.read.lines(os.root / "proc" / "self" / "mountinfo")).getOrElse(Seq.empty))
      .toSeq
      .filter(_ != "/")
      .map(os.Path(_))
      .filter(p => os.isDir(p, followLinks = false) && device(p).isDefined && device(p) == device(p / os.up))
    val parent = sameDevice.map(_ / os.up).find(p => fs.list(p).isRight)
    assume(parent.nonEmpty, "needs a directory bind-mounted from the same file system")
    val dir = parent.get
    val seen = mutable.ListBuffer.empty[os.Path]
    fs.walk(dir, () => seen.size > 10000, (p, _) => seen += p)
    assertEquals(seen.filter(p => sameDevice.exists(m => p.startsWith(m) && p != m)).toList, Nil)
    assertEquals(fs.ownStats(dir, fs.list(dir).fold(fail(_), identity)), None)

  /** The delete of `entry` on a kernel without mount ids, with the mount points that `table` gives. */
  private def deleteByTable(entry: Entry, table: Either[MountLookupError, Set[String]]): DeleteResult =
    val deletion = OsFileSource.Deletion(_ => (), never, (dev, _) => OsFileSource.Mounts(dev, None, table))
    deletion.remove(entry)
    deletion.result

  test("delete refuses a directory that is a mount point itself and enters nothing"):
    // nothing in these can be removed, so a delete that did go in could do no harm
    val table = scala.util.Try(os.read.lines(os.root / "proc" / "self" / "mountinfo")).getOrElse(Seq.empty)
    val points = OsFileSource.parseMountPoints(table)
    val mount = Seq("/proc", "/proc/sys/fs/binfmt_misc")
      .filter(points.contains)
      .map(os.Path(_))
      .find(p => fs.list(p / os.up).isRight)
    assume(mount.nonEmpty, "needs /proc or binfmt_misc in the mount table, in a readable directory")
    assertEquals(delete(mount.get, _ => (), never), DeleteResult(0, 1, Some(s"Is a mount point: ${mount.get}")))

  test("delete refuses a directory on another mount of the same device"):
    // like a bind mount, whose mount id differs from the directory it is in; it needs root to set up
    withTempDir: root =>
      file(root / "bind" / "data", 10)
      assume(Posix.mountIdAt(Posix.AtCwd, root.toString).nonEmpty, "needs mount ids from statx (Linux 5.8)")
      val deletion = OsFileSource.Deletion(_ => (), never, (dev, id) => OsFileSource.Mounts(dev, id.map(_ + 1)))
      deletion.remove(listed(root / "bind"))
      assertEquals(deletion.result, DeleteResult(0, 1, Some(s"Is a mount point: ${root / "bind"}")))
      assert(os.exists(root / "bind" / "data"))

  test("without mount ids, delete refuses the mount points the table lists, at the entry and below it"):
    withTempDir: root =>
      file(root / "mnt" / "data", 10)
      val mnt = root / "mnt"
      assertEquals(
        deleteByTable(listed(mnt), Right(Set(mnt.toString))),
        DeleteResult(0, 1, Some(s"Is a mount point: $mnt"))
      )
      assert(os.exists(mnt / "data"))
      val victim = root / "victim"
      file(victim / "bind" / "data", 10)
      file(victim / "other", 10)
      assertEquals(
        deleteByTable(listed(victim), Right(Set((victim / "bind").toString))),
        DeleteResult(1, 2, Some(s"Is a mount point: ${victim / "bind"}"))
      )
      assert(os.exists(victim / "bind" / "data"))
      assert(!os.exists(victim / "other"))

  test("without mount ids and a mount table, delete enters no directory"):
    withTempDir: root =>
      val victim = root / "victim"
      file(victim / "bind" / "data", 10)
      val lost = Left(MountLookupError.TableUnreadable)
      assertEquals(
        deleteByTable(listed(victim), lost),
        DeleteResult(0, 1, Some(s"Can't tell if it is a mount point, as the mount table can't be read: $victim"))
      )
      assert(os.exists(victim / "bind" / "data"))
      // a file holds no mount that could be emptied
      assertEquals(deleteByTable(listed(file(root / "a.txt", 10)), lost), DeleteResult(1, 0, None))

  test("delete of a file or a symlink removes just that"):
    withTempDir: root =>
      val target = file(root / "target", 10)
      os.symlink(root / "link", target)
      assertEquals(delete(root / "link", _ => (), never), DeleteResult(1, 0, None))
      assert(os.exists(target))
      assertEquals(delete(target, _ => (), never), DeleteResult(1, 0, None))
      assertEquals(os.list(root), IndexedSeq.empty)

  test("delete removes what a listing through a symlink to a directory gives, but not the symlink or its target"):
    withTempDir: root =>
      file(root / "dir" / "a.txt", 10)
      file(root / "dir" / "sub" / "f", 10)
      os.symlink(root / "via", os.sub / "dir")
      assertEquals(delete(root / "via" / "a.txt", _ => (), never), DeleteResult(1, 0, None))
      assertEquals(delete(root / "via" / "sub", _ => (), never), DeleteResult(2, 0, None))
      assertEquals(os.list(root / "dir"), IndexedSeq.empty)
      assert(os.isLink(root / "via"))

  test("delete refuses an entry when a symlink on its way now leads to another directory"):
    withTempDir: root =>
      file(root / "dir" / "a.txt", 10)
      file(root / "other" / "a.txt", 10)
      os.symlink(root / "via", os.sub / "dir")
      val entry = listed(root / "via" / "a.txt")
      os.remove(root / "via")
      os.symlink(root / "via", os.sub / "other")
      assertEquals(
        fs.delete(entry, _ => (), never),
        DeleteResult(0, 1, Some(s"Changed since it was listed: ${entry.path}"))
      )
      assert(os.exists(root / "dir" / "a.txt") && os.exists(root / "other" / "a.txt"))

  test("without mount ids, delete through a symlink finds the mount points the table lists by their real paths"):
    withTempDir: root =>
      val real = root / "real"
      val via = root / "via"
      file(real / "mnt" / "data", 10)
      file(real / "victim" / "bind" / "data", 10)
      file(real / "victim" / "other", 10)
      os.symlink(via, os.sub / "real")
      assertEquals(
        deleteByTable(listed(via / "mnt"), Right(Set((real / "mnt").toString))),
        DeleteResult(0, 1, Some(s"Is a mount point: ${via / "mnt"}"))
      )
      assert(os.exists(real / "mnt" / "data"))
      assertEquals(
        deleteByTable(listed(via / "victim"), Right(Set((real / "victim" / "bind").toString))),
        DeleteResult(1, 2, Some(s"Is a mount point: ${via / "victim" / "bind"}"))
      )
      assert(os.exists(real / "victim" / "bind" / "data"))
      assert(!os.exists(real / "victim" / "other"))

  test("without mount ids, a path that can't be resolved is not taken for no mount point"):
    withTempDir: root =>
      val gone = (root / "gone").toString
      val mounts = OsFileSource.Mounts(1L, None, Right(Set("/"))).through(gone)
      assertEquals(
        mounts.lookup(Posix.AtCwd, s"$gone/x", s"$gone/x", 1L),
        Left(MountLookupError.PathUnresolved("No such file or directory"))
      )

  test("delete refuses an entry whose path holds something else than was listed"):
    withTempDir: root =>
      file(root / "target" / "f", 10)
      os.symlink(root / "current", os.sub / "target")
      file(root / "a.txt", 10)
      file(root / "dir" / "old", 10)
      val link = listed(root / "current")
      val plain = listed(root / "a.txt")
      val dir = listed(root / "dir")
      // a deploy swaps the symlink for a real directory; a.txt and dir are replaced by new ones of their kind
      os.remove(root / "current")
      file(root / "current" / "release" / "app.jar", 10)
      os.move(file(root / "new.txt", 20), root / "a.txt", replaceExisting = true)
      os.move(root / "dir", root / "old-dir")
      file(root / "dir" / "new", 10)
      for e <- List(link, plain, dir) do
        assertEquals(fs.delete(e, _ => (), never), DeleteResult(0, 1, Some(s"Changed since it was listed: ${e.path}")))
      assert(os.exists(root / "current" / "release" / "app.jar"))
      assert(os.exists(root / "a.txt") && os.exists(root / "dir" / "new"))
      os.remove(root / "a.txt")
      assertEquals(
        fs.delete(plain, _ => (), never),
        DeleteResult(0, 1, Some(s"No such file or directory: ${plain.path}"))
      )

  test("delete refuses an entry the listing could not lstat, whatever its name holds now"):
    withTempDir: root =>
      // list gives a name that vanished before its lstat as an unreadable Other, without an id
      val vanished = Entry("late.txt", root, EntryKind.Other, 0L, readable = false, None)
      file(root / "late.txt", 10)
      assertEquals(
        fs.delete(vanished, _ => (), never),
        DeleteResult(0, 1, Some(s"Changed since it was listed: ${vanished.path}"))
      )
      assert(os.exists(root / "late.txt"))

  test("a partial failure is counted with the first error and the delete goes on"):
    assumeNotRoot()
    withTempDir: root =>
      val victim = root / "victim"
      file(victim / "ok.txt", 10)
      file(victim / "ro" / "a.txt", 10)
      file(victim / "ro" / "b.txt", 10)
      file(victim / "z.txt", 10)
      perms(victim / "ro", "r-xr-xr-x")
      assertEquals(
        delete(victim / "ro" / "a.txt", _ => (), never),
        DeleteResult(0, 1, Some(s"Permission denied: ${victim / "ro" / "a.txt"}"))
      )
      val result = delete(victim, _ => (), never)
      // ok.txt and z.txt go; a.txt and b.txt can't, so neither can ro and victim
      assertEquals((result.deleted, result.failed), (2, 4))
      assert(result.firstError.exists(_.startsWith(s"Permission denied: ${victim / "ro"}/")), result)
      assertEquals(os.list(victim).map(_.last), IndexedSeq("ro"))
      assertEquals(os.list(victim / "ro").map(_.last).sorted, IndexedSeq("a.txt", "b.txt"))

  test("delete of a directory that can't be listed reports why"):
    assumeNotRoot()
    withTempDir: root =>
      file(root / "locked" / "inside", 10)
      os.makeDir(root / "empty-locked")
      perms(root / "locked", "---------")
      perms(root / "empty-locked", "---------")
      assertEquals(
        delete(root / "locked", _ => (), never),
        DeleteResult(0, 1, Some(s"Permission denied: ${root / "locked"}"))
      )
      // an empty directory goes even without read permission
      assertEquals(delete(root / "empty-locked", _ => (), never), DeleteResult(1, 0, None))

  test("delete stops once cancelled"):
    withTempDir: root =>
      (1 to 5).foreach(i => file(root / "victim" / s"f$i", 10))
      assertEquals(delete(root / "victim", _ => (), () => true), DeleteResult(0, 0, None))
      assertEquals(os.list(root / "victim").size, 5)
      var handled = 0
      assertEquals(delete(root / "victim", handled = _, () => handled >= 2), DeleteResult(2, 0, None))
      assertEquals(os.list(root / "victim").size, 3)

  test("walk and delete of a very deep tree keep only a few directory descriptors open"):
    withTempDir: root =>
      // 200 levels: a walk or delete that keeps a descriptor open per level would hold about 200
      val deepest = (1 to 200).foldLeft(root / "victim")((p, _) => p / "d")
      file(deepest / "f", 10)
      def openFds(): Int = os.list(os.root / "proc" / "self" / "fd").size
      val before = openFds()
      var most = before
      val seen = mutable.ListBuffer.empty[os.Path]
      val stats = fs.walk(root / "victim", never, (p, _) => seen += p, _ => most = most.max(openFds()))
      assertEquals((stats.items, stats.unreadable), (201L, 0L))
      assertEquals(seen.map(_.segmentCount - root.segmentCount - 1).toList, (200 to 1 by -1).toList)
      assert(most - before < 50, s"${most - before} descriptors open during the walk")
      most = before
      assertEquals(delete(root / "victim", _ => most = most.max(openFds()), never), DeleteResult(202, 0, None))
      assert(!os.exists(root / "victim"))
      assert(most - before < 50, s"${most - before} descriptors open during the delete")
      assertEquals(openFds(), before)

  test("a deep delete doesn't come back up into a directory that was moved away meanwhile"):
    withTempDir: root =>
      val victim = root / "victim"
      def level(n: Int) = (1 to n).foldLeft(victim)((p, _) => p / "d")
      file(level(100) / "f", 10)
      // once the deepest file is gone, level 5 moves out; its descriptor has long been closed by then
      val result = delete(victim, n => if n == 1 then os.move(level(5), root / "moved"), never)
      // levels 100 to 6 go, and 5 and everything above it fail: 5 is no longer where the delete reopens it
      assertEquals(result, DeleteResult(96, 6, Some(s"Changed during the delete: ${level(5)}")))
      assertEquals(os.list(root / "moved").toList, Nil)
      assertEquals(os.walk(victim).toList, (1 to 4).map(level).toList)

  test("free space is known for an existing directory, not for a missing one"):
    withTempDir: root =>
      assert(fs.freeSpace(root).exists(_ >= 0L), fs.freeSpace(root))
      assertEquals(fs.freeSpace(root / "nope"), None)
