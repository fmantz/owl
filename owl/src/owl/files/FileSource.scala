// Created by Claude Code
// Checked by Florian Mantz
package owl.files

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{
  AccessDeniedException,
  DirectoryNotEmptyException,
  FileSystemException,
  NoSuchFileException,
  NotDirectoryException
}

import scala.collection.mutable
import scala.util.matching.Regex

import owl.sys.Posix

/** The file system as the Files feature sees it. Nothing here follows a symlink, except on the way to the directory
  * that is listed (where an expected one is not left for another, see [[list]]) or that a deleted entry is in, and that
  * [[mountsBelow]] resolves the path it is asked about, to look it up in the mount table; and nothing throws.
  */
trait FileSource:
  /** The entries of `dir`, in no particular order. An entry that can't be read is flagged with `readable = false`; only
    * a `dir` that can't be listed gives a Left, with a readable message. `progress` gets the number of entries read so
    * far after each one, so listing a huge directory can show that it moves. Stops early, with the entries read so far,
    * once `cancelled` returns true. With an `expected` id, e.g. the [[Entry.id]] of a listed directory, `dir` must
    * still lead to that directory: if it reaches another one now, e.g. through a symlink swapped in for it, that gives
    * a Left. `opened` gets the id of the directory listed, so that listing it again can expect it.
    */
  def list(
      dir: os.Path,
      cancelled: () => Boolean = () => false,
      progress: Int => Unit = _ => (),
      expected: Option[FileId] = None,
      opened: FileId => Unit = _ => ()
  ): Either[String, Vector[Entry]]

  /** The recursive size of `dir` (see [[DirStats]]): every entry below it is counted with its lstat size. A mount point
    * below `dir` (a directory on another file system or another mount, like a bind mount) counts with its own size, but
    * what is in it doesn't, just as [[delete]] leaves it alone. Stops early, with partial counts, once `cancelled`
    * returns true. `onSubdir` gets the stats of each directory below `dir` as soon as that one is complete, so the
    * deepest come first. `progress` gets the number of entries counted so far after each one, so a long walk can show
    * that it moves. A directory below `dir` whose stats `known` gives, e.g. from the size cache, is not entered: those
    * stats count for it, its items go into `progress` at once, and `onSubdir` does not get it. Neither `onSubdir` nor
    * `known` gets a directory whose path is longer than PATH_MAX, as no path can reach it.
    */
  def walk(
      dir: os.Path,
      cancelled: () => Boolean,
      onSubdir: (os.Path, DirStats) => Unit = (_, _) => (),
      progress: Long => Unit = _ => (),
      known: os.Path => Option[DirStats] = _ => None
  ): DirStats

  /** What the directory `dir` adds itself to the stats of its `entries`, as listed: its own lstat size, and as
    * unreadable the entries whose metadata could not be read. With the stats of its directory entries, that gives the
    * [[walk]] of `dir` without walking it again. None if `dir` can't be read or one of its directory entries is a mount
    * point, whose own walk counts what the walk of `dir` would not.
    */
  def ownStats(dir: os.Path, entries: Seq[Entry]): Option[DirStats]

  /** Deletes the listed `entry`, bottom-up, so a directory goes after everything in it; a symlink is removed itself,
    * never its target. If its path holds something else now than the listing saw (another kind, or another file by
    * [[Entry.id]]), nothing is deleted and it counts as failed. The delete stays on the file system of the entry: a
    * mount point, be it the entry or one below it, is not emptied but counts as failed, and so does a directory if that
    * can't be told. It walks with directory descriptors, so a directory replaced by a symlink meanwhile can't lead it
    * elsewhere. A failure doesn't stop the delete: it goes on with the next entry, and the entry and the directories
    * above it count as failed. `progress` gets the number of entries handled so far (deleted or failed) after each one.
    * Stops once `cancelled` returns true.
    */
  def delete(entry: Entry, progress: Int => Unit, cancelled: () => Boolean): DeleteResult

  /** The space available to unprivileged users on the file system of `dir`, if it can be read. */
  def freeSpace(dir: os.Path): Option[Long]

  /** The mount points at or below `dir`, however its path is spelled, which `rm -rf` would empty, while [[delete]]
    * leaves them alone. `dir` counts as well if it is one itself.
    */
  def mountsBelow(dir: os.Path): BelowDir

object FileSource:
  /** A readable message for a file system error, e.g. `Permission denied: /root`. */
  def describe(e: Throwable): String = e match
    case e: AccessDeniedException                           => s"Permission denied: ${e.getFile}"
    case e: NoSuchFileException                             => s"No such file or directory: ${e.getFile}"
    case e: NotDirectoryException                           => s"Not a directory: ${e.getFile}"
    case e: DirectoryNotEmptyException                      => s"Directory not empty: ${e.getFile}"
    case e: FileSystemException if e.getReason != null      => s"${e.getReason}: ${e.getFile}"
    case e if e.getMessage != null && e.getMessage.nonEmpty => e.getMessage
    case e                                                  => e.toString

/** The real file system, through POSIX calls. */
object OsFileSource extends FileSource:
  def list(
      dir: os.Path,
      cancelled: () => Boolean,
      progress: Int => Unit,
      expected: Option[FileId],
      opened: FileId => Unit
  ): Either[String, Vector[Entry]] =
    // like the walk, it goes by a descriptor of `dir`, so each entry costs a single lstat of its name
    Posix.openDir(dir.toString) match
      case Left(err) => Left(s"$err: $dir")
      case Right(fd) =>
        try
          Posix.statFd(fd).map(st => FileId(st.dev, st.ino)) match
            case Left(err)                             => Left(s"$err: $dir")
            case Right(id) if expected.exists(_ != id) => Left(s"Changed since it was listed: $dir")
            case Right(id)                             =>
              opened(id)
              // each name is read in turn as it comes, so the names of a huge directory are never all held at once,
              // and progress and cancellation work from its first entry on
              val entries = Vector.newBuilder[Entry]
              var read = 0
              Posix
                .eachName(fd) { name =>
                  !cancelled() && {
                    entries += entry(fd, dir, name)
                    read += 1
                    progress(read)
                    true
                  }
                }
                .left
                .map(err => s"$err: $dir")
                .map(_ => entries.result())
        finally Posix.close(fd)

  def walk(
      dir: os.Path,
      cancelled: () => Boolean,
      onSubdir: (os.Path, DirStats) => Unit,
      progress: Long => Unit,
      known: os.Path => Option[DirStats]
  ): DirStats =
    Posix.statAt(Posix.AtCwd, dir.toString) match
      case Left(_)               => DirStats(0L, 0L, 1L)
      case Right(st) if st.isDir =>
        var counted = 0L
        walkDir(
          Posix.AtCwd,
          dir.toString,
          dir,
          st,
          Mounts(st.dev, Posix.mountIdAt(Posix.AtCwd, dir.toString), walkTable()),
          cancelled,
          onSubdir,
          known,
          n => { counted += n; progress(counted) }
        )
      case Right(st) => DirStats(st.size, 0L, 0L)

  def ownStats(dir: os.Path, entries: Seq[Entry]): Option[DirStats] =
    // the entries come with the device and inode their listing saw, so only a directory is looked at again, for its
    // mount; one that is gone since the listing is no mount point
    Posix
      .statAt(Posix.AtCwd, dir.toString)
      .toOption
      .filter(_.isDir)
      .filter: st =>
        val mounts = Mounts(st.dev, Posix.mountIdAt(Posix.AtCwd, dir.toString))
        entries.forall: e =>
          !e.isDir || e.id.exists(id => !mounts.isMountPoint(Posix.AtCwd, e.path.toString, e.path.toString, id.dev))
      .map: st =>
        // list gives an entry it could not lstat as an unreadable Other of size 0, without an id
        val lost = entries.count(e => e.kind == EntryKind.Other && !e.readable && e.id.isEmpty)
        DirStats(st.size, 0L, lost.toLong)

  def delete(entry: Entry, progress: Int => Unit, cancelled: () => Boolean): DeleteResult =
    val deletion = Deletion(progress, cancelled)
    deletion.remove(entry)
    deletion.result

  def freeSpace(dir: os.Path): Option[Long] = Posix.freeSpace(dir.toString)

  def mountsBelow(dir: os.Path): BelowDir =
    BelowDir.of(
      for
        table <- mountTable(os.read.lines(MountInfo))
        real <- Posix.realPath(dir.toString).left.map(MountLookupError.PathUnresolved(_))
      yield below(table, real)
    )

  /** Those of the mount `points` at or below the directory `dir`. */
  private[files] def below(points: Set[String], dir: String): Set[String] =
    val prefix = if dir.endsWith("/") then dir else dir + "/"
    points.filter(p => p == dir || p.startsWith(prefix))

  /** Tells the mount points below a directory on the device `dev` and the mount `mount`, which a walk or a delete
    * doesn't enter: a directory on another device, or on another mount of the same one, like a bind mount. Without
    * mount ids (before Linux 5.8) the mount points are the ones `table` lists, read when first needed.
    */
  private[files] final class Mounts(
      dev: Long,
      mount: Option[Long],
      table: => Either[MountLookupError, Set[String]] = mountTable(os.read.lines(MountInfo)),
      spelled: String => Either[MountLookupError, String] = Right(_)
  ):
    private lazy val points = table

    /** These mounts for paths that start with `dir`, which may go through a symlink, while the table has real paths. */
    def through(dir: String): Mounts =
      lazy val real = Posix.realPath(dir).left.map(MountLookupError.PathUnresolved(_))
      Mounts(dev, mount, points, path => real.map(_.stripSuffix("/") + path.stripPrefix(dir.stripSuffix("/"))))

    /** Whether the directory `name` in the open directory `at`, whose full path is `path`, on the device `dirDev`, is a
      * mount point, or Left if that can't be told. One whose mount can't be read (it is gone) is not.
      */
    def lookup(at: Int, name: String, path: => String, dirDev: Long): Either[MountLookupError, Boolean] =
      if dirDev != dev then Right(true)
      else
        mount.fold(points.flatMap(p => spelled(path).map(p.contains)))(id =>
          Right(Posix.mountIdAt(at, name).exists(_ != id))
        )

    /** [[lookup]] for what only counts: a directory is no mount point if that can't be told. */
    def isMountPoint(at: Int, name: String, path: => String, dirDev: Long): Boolean =
      lookup(at, name, path, dirDev).getOrElse(false)

  /** The mount table that walks share, so sizing many directories reads it once a second, not once each. */
  private val walkTable = RecentTable(() => mountTable(os.read.lines(MountInfo)), () => System.nanoTime(), 1000000000L)

  /** The table that `read` gives, read again once it is more than `maxAge` nanoseconds old on the `clock`. Only for
    * what counts sizes: a mount made meanwhile just has its contents counted, while a delete must read the table fresh,
    * not to empty a mount.
    */
  private[files] final class RecentTable(
      read: () => Either[MountLookupError, Set[String]],
      clock: () => Long,
      maxAge: Long
  ):
    private var last: Option[(Long, Either[MountLookupError, Set[String]])] = None

    def apply(): Either[MountLookupError, Set[String]] = synchronized:
      val now = clock()
      last match
        case Some((at, table)) if now - at < maxAge => table
        case _                                      =>
          val table = read()
          last = Some((now, table))
          table

  /** The file with the mount table of this process. */
  private val MountInfo: os.Path = os.root / "proc" / "self" / "mountinfo"

  /** The mount points in the mount table that `read` reads. One that lists nothing is no answer, as there is always a
    * root.
    */
  private[files] def mountTable(read: => Seq[String]): Either[MountLookupError, Set[String]] =
    scala.util.Try(read).toOption.map(parseMountPoints) match
      case None                 => Left(MountLookupError.TableUnreadable)
      case Some(p) if p.isEmpty => Left(MountLookupError.TableEmpty)
      case Some(p)              => Right(p)

  private val OctalEscape = """\\([0-7]{3})""".r

  /** The mount points in the `lines` of a `/proc/<pid>/mountinfo`: the fifth field of each, in which a space, tab,
    * newline or backslash is escaped as `\ooo`.
    */
  private[files] def parseMountPoints(lines: Seq[String]): Set[String] =
    def unescape(field: String) = OctalEscape.replaceAllIn(
      field,
      m => Regex.quoteReplacement(Integer.parseInt(m.group(1), 8).toChar.toString)
    )
    lines.flatMap(_.split(' ').lift(4)).map(unescape).toSet

  /** The entry `name` of the directory `dir`, open as `fd`, from a single lstat of it. */
  private def entry(fd: Int, dir: os.Path, name: String): Entry =
    Posix.statAt(fd, name) match
      case Left(_)   => Entry(name, dir, EntryKind.Other, 0L, readable = false, None)
      case Right(st) =>
        val id = Some(FileId(st.dev, st.ino))
        def make(kind: EntryKind, readable: Boolean, target: Option[String] = None) =
          Entry(name, dir, kind, st.size, readable, target, id)
        if st.isDir then make(EntryKind.Dir, Posix.canReadAt(fd, name, search = true))
        else if st.isFile then make(EntryKind.File, Posix.canReadAt(fd, name, search = false))
        else if st.isSymlink then make(EntryKind.Symlink, readable = true, Posix.readLinkAt(fd, name, st.size))
        else make(EntryKind.Other, Posix.canReadAt(fd, name, search = false))

  /** The stats of the directory `name` in the open directory `at`, whose lstat is `st` and whose full path is `dir`;
    * `counted` gets each entry below it, as 1, and the items below a directory taken from `known` at once. Like
    * [[Deletion]] it goes by directory descriptors, so each lstat resolves a single name, and only a directory below it
    * gets an `os.Path`, as long as that fits in [[PathMax]]; and like it, it keeps the directories it is in as
    * [[Levels]], so the depth of the tree costs neither descriptors nor call stack, nor more than its names. A
    * directory below it that `mounts` tells is a mount point is not entered, nor is one whose stats `known` gives.
    */
  private def walkDir(
      at: Int,
      name: String,
      dir: os.Path,
      st: Posix.FileStat,
      mounts: Mounts,
      cancelled: () => Boolean,
      onSubdir: (os.Path, DirStats) => Unit,
      known: os.Path => Option[DirStats],
      counted: Long => Unit
  ): DirStats =
    var result = DirStats(st.size, 0L, 0L)
    val levels = Levels[Sizes](dir.toString)
    // a directory is complete: it goes into the one above, or it is the result
    def finished(sizes: Sizes): Unit =
      if levels.isEmpty then result = sizes.stats
      else
        if !cancelled() then sizes.path.foreach(onSubdir(_, sizes.stats))
        levels.top.state.add(sizes.stats)
    def enter(at: Int, name: String, path: Option[os.Path], st: Posix.FileStat): Unit =
      Posix.openDirAt(at, name, st) match
        case Left(_)   => finished(Sizes(path, st.size, 1L))
        case Right(fd) =>
          val listed = Posix.listDir(fd, cancelled)
          levels.push(Level(fd, name, st, listed, Sizes(path, st.size, if listed.isLeft then 1L else 0L)))
    try
      enter(at, name, Some(dir), st)
      while !levels.isEmpty && !cancelled() do
        val top = levels.top
        val sizes = top.state
        if top.hasNext then
          val child = top.nextName()
          sizes.items += 1
          counted(1L)
          Posix.statAt(top.fd, child) match
            case Left(_) => sizes.unreadable += 1
            case Right(cst) if cst.isDir && !mounts.isMountPoint(top.fd, child, levels.pathOf(child), cst.dev) =>
              val path = sizes.path.map(_ / child).filter(_.toString.getBytes(UTF_8).length < PathMax)
              path.flatMap(known) match
                case Some(stats) =>
                  sizes.add(stats)
                  counted(stats.items)
                case None => enter(top.fd, child, path, cst)
            case Right(cst) => sizes.bytes += cst.size
        else
          val lost = levels.pop().isLeft
          finished(sizes)
          if lost then
            // the directories above can't be reached again: what is left in them counts as unreadable
            levels.top.state.unreadable += 1
            while !levels.isEmpty do finished(levels.abandon().state)
      // cancelled: what was counted so far goes up to the top
      while !levels.isEmpty do finished(levels.abandon().state)
      result
    finally levels.close()

  /** The counts of one directory of a [[walkDir]] so far, and its path, unless that is too long for [[PathMax]]. */
  private final class Sizes(val path: Option[os.Path], var bytes: Long, var unreadable: Long):
    var items = 0L
    def stats: DirStats = DirStats(bytes, items, unreadable)
    def add(s: DirStats): Unit =
      bytes += s.bytes
      items += s.items
      unreadable += s.unreadable

  /** PATH_MAX on Linux: a path this long, with its terminating NUL, can't be opened. */
  private val PathMax = 4096

  /** How many directory descriptors a walk or a delete keeps open at most, however deep the tree is. */
  private val MaxOpenDirs = 32

  /** A directory a walk or a delete is in: its descriptor while that is open (else -1), its `name` in the directory
    * above, its lstat, its listing, how many of its names are done, and what the walk keeps for it.
    */
  private final class Level[A](
      var fd: Int,
      val name: String,
      val st: Posix.FileStat,
      val listed: Either[String, Vector[String]],
      val state: A
  ):
    private val names = listed.getOrElse(Vector.empty)
    private var next = 0
    def hasNext: Boolean = next < names.length
    def nextName(): String =
      next += 1
      names(next - 1)

  /** The directories from the top of a depth-first walk down to the one it is in. They are kept on the heap, not on the
    * call stack, and only the [[MaxOpenDirs]] deepest stay open, so a deep tree can't overflow the stack or run the
    * process out of descriptors. When the walk comes back up to a directory whose descriptor was closed, it reopens it
    * as `..` of the one it leaves, checked against its lstat, so it is still the very same directory. Each keeps only
    * its name, so a deep tree costs no more than its names; `root` is the full path of the top directory.
    */
  private final class Levels[A](root: String):
    private val levels = mutable.ArrayBuffer.empty[Level[A]]

    def isEmpty: Boolean = levels.isEmpty

    /** The full path of `name` in the directory the walk is in, or `root` if it is in none, as then `name` is the top
      * directory. It is as long as the tree is deep, so it is built only when it is needed.
      */
    def pathOf(name: String): String =
      if levels.isEmpty then root
      else
        val path = StringBuilder(root.stripSuffix("/"))
        levels.iterator.drop(1).foreach(level => path.append('/').append(level.name))
        path.append('/').append(name).result()

    /** The directory the walk is in; its descriptor is open. */
    def top: Level[A] = levels.last

    /** Goes down into `level`, whose descriptor is open, closing one further up if too many are open. */
    def push(level: Level[A]): Unit =
      levels += level
      if levels.length > MaxOpenDirs then shut(levels(levels.length - MaxOpenDirs - 1))

    /** Leaves the top directory, closing it, for the one above, which is reopened if needed. Left if that fails. */
    def pop(): Either[String, Unit] =
      val done = levels.remove(levels.length - 1)
      val reopened =
        if levels.isEmpty || levels.last.fd >= 0 then Right(())
        else Posix.openDirAt(done.fd, "..", levels.last.st).map(levels.last.fd = _)
      shut(done)
      reopened

    /** Leaves the top directory, closing it, without going back into the one above. */
    def abandon(): Level[A] =
      val done = levels.remove(levels.length - 1)
      shut(done)
      done

    /** Closes the descriptors still open. */
    def close(): Unit = levels.foreach(shut)

    private def shut(level: Level[A]): Unit =
      if level.fd >= 0 then
        Posix.close(level.fd)
        level.fd = -1

  /** The state of one [[delete]]. `mountsOf` gives the [[Mounts]] for a device and a mount. */
  private[files] final class Deletion(
      progress: Int => Unit,
      cancelled: () => Boolean,
      mountsOf: (Long, Option[Long]) => Mounts = Mounts(_, _)
  ):
    private var deleted = 0
    private var failed = 0
    private var firstError: Option[String] = None

    def result: DeleteResult = DeleteResult(deleted, failed, firstError)

    /** Removes the selected `entry`, a directory after everything in it, and counts the outcome. It goes by a
      * descriptor of the directory it is in, opened like the listing did, so through a symlink too, and what is checked
      * against the listing is what gets removed. An entry listed without an id was never seen by the listing, so
      * whatever its name holds now is refused. Whether it is a mount point itself shows against that directory, as it
      * is where its own mount starts.
      */
    def remove(entry: Entry): Unit =
      val path = entry.path.toString
      val parent = entry.dir.toString
      Posix.openDir(parent) match
        case Left(err) => fail(s"$err: $parent")
        case Right(fd) =>
          try
            val stats =
              for
                parentSt <- Posix.statAt(fd, ".")
                st <- Posix.statAt(fd, entry.name)
              yield (parentSt, st)
            stats match
              case Left(err) => fail(s"$err: $path")
              case Right((_, st)) if st.isDir != entry.isDir || !entry.id.contains(FileId(st.dev, st.ino)) =>
                fail(s"Changed since it was listed: $path")
              case Right((parentSt, st)) =>
                val around = mountsOf(parentSt.dev, Posix.mountIdAt(fd, ".")).through(parent)
                val refused = if st.isDir then refusal(fd, entry.name, path, st, around) else None
                refused match
                  case Some(err) => fail(err)
                  case None      =>
                    val mounts = mountsOf(st.dev, Posix.mountIdAt(fd, entry.name)).through(parent)
                    remove(fd, entry.name, path, Some(st), mounts)
          finally Posix.close(fd)

    /** Counts a failure; only the first one's message is built, as a message may need a long path. */
    private def fail(err: => String): Unit =
      failed += 1
      if firstError.isEmpty then firstError = Some(err)
      progress(deleted + failed)

    /** Counts the `outcome` of removing what is at `path`. */
    private def count(outcome: Either[String, Unit], path: => String): Unit = outcome match
      case Right(()) =>
        deleted += 1
        progress(deleted + failed)
      case Left(err) => fail(s"$err: $path")

    /** Why the directory `name` in the open directory `at`, whose lstat is `st`, must not be entered, if so: `mounts`
      * tells it is a mount point, or can't tell, as emptying a mount can't be undone.
      */
    private def refusal(at: Int, name: String, path: => String, st: Posix.FileStat, mounts: Mounts): Option[String] =
      mounts.lookup(at, name, path, st.dev) match
        case Right(false) => None
        case Right(true)  => Some(s"Is a mount point: $path")
        case Left(error)  => Some(s"Can't tell if it is a mount point, as ${error.message}: $path")

    /** Removes `name` in the open directory `at`, whose lstat is `st`, and counts the outcome; `path` is its full path,
      * for messages. A directory with a [[refusal]] is left alone and counts as failed.
      */
    private def remove(at: Int, name: String, path: => String, st: Option[Posix.FileStat], mounts: Mounts): Unit =
      if !cancelled() then
        st match
          case Some(st) if st.isDir =>
            refusal(at, name, path, st, mounts).fold(removeDir(at, name, path, st, mounts))(fail(_))
          case _ => count(Posix.removeAt(at, name, isDir = false), path)

    /** Removes the directory `name` in `at`, whose lstat is `st`, after everything in it, going by descriptors. It
      * keeps the directories it is in as [[Levels]], so the depth of the tree costs neither descriptors nor call stack,
      * nor more than its names: the path of one is built only for a message or a lookup in the mount table. A directory
      * that can't be listed fails with the reason why.
      */
    private def removeDir(at: Int, name: String, path: String, st: Posix.FileStat, mounts: Mounts): Unit =
      val levels = Levels[Unit](path)
      def enter(at: Int, name: String, path: => String, st: Posix.FileStat): Unit =
        Posix.openDirAt(at, name, st) match
          case Left(err) => count(Posix.removeAt(at, name, isDir = true).left.map(_ => err), path)
          case Right(fd) => levels.push(Level(fd, name, st, Posix.listDir(fd, cancelled), ()))
      try
        enter(at, name, path, st)
        while !levels.isEmpty && !cancelled() do
          val top = levels.top
          if top.hasNext then
            val child = top.nextName()
            def childPath = levels.pathOf(child)
            Posix.statAt(top.fd, child).toOption match
              case Some(cst) if cst.isDir && refusal(top.fd, child, childPath, cst, mounts).isEmpty =>
                enter(top.fd, child, childPath, cst)
              case cst => remove(top.fd, child, childPath, cst, mounts)
          else
            levels.pop() match
              case Right(()) =>
                val in = if levels.isEmpty then at else levels.top.fd
                // a directory that couldn't be listed fails for that reason
                val removed = Posix.removeAt(in, top.name, isDir = true).left.map(err => top.listed.swap.getOrElse(err))
                count(removed, levels.pathOf(top.name))
              case Left(err) =>
                // the directories above can't be reached again, so they stay
                fail(s"$err: ${levels.pathOf(top.name)}")
                while !levels.isEmpty do
                  val done = levels.abandon()
                  fail(s"$err: ${levels.pathOf(done.name)}")
      finally levels.close()
