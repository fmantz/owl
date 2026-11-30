// Created by Claude Code
// Checked by Florian Mantz
package owl.files

import scala.collection.{Searching, mutable}

import owl.ui.StatusLevel
import owl.util.{Text, Units}

/** One line of the file list: `..` (no `entry`) or an entry. `name`, `size` and `percent` are display texts, already
  * sanitized; `size` is the pending mark and `percent` is empty while the size of a directory is `pending`. `fraction`
  * (0–1) is the length of the bar. `scripted` is true if the entry's `rm` command is in the delete script; its name
  * then starts with [[FilesLogic.ScriptMark]].
  */
final case class Row(
    entry: Option[Entry],
    name: String,
    size: String,
    percent: String,
    fraction: Double,
    pending: Boolean,
    scripted: Boolean = false
):
  def isParent: Boolean = entry.isEmpty
  def isDir: Boolean = entry.forall(_.isDir)
  def readable: Boolean = entry.forall(_.readable)

/** The totals of a listing: the size of its entries and their number plus the items below them (see
  * [[FilesLogic.total]] and [[FilesLogic.itemCount]]).
  */
final case class Totals(bytes: Long, items: Long)

/** The entries of a directory in the order of [[FilesLogic.sortBySize]] with the size cache `sortedWith`, with what the
  * list needs to know about them: their `totals`, the directories whose size is `pending`, in the order of the entries
  * and as a set, what the directory adds itself to the stats of its entries (`own`, see [[FileSource.ownStats]]), and
  * `stats`, its own stats, once all its entries are sized and `own` is known. `id` is the directory the listing opened,
  * if it could tell. The list job works all this out, as it takes passes over the entries and the UI thread only has to
  * show the result.
  */
final case class Listing(
    entries: Vector[Entry],
    sortedWith: Map[os.Path, DirStats],
    totals: Totals,
    pending: Vector[os.Path],
    pendingSet: Set[os.Path],
    own: Option[DirStats],
    stats: Option[DirStats],
    id: Option[FileId] = None
):
  /** This listing with the size cache `sizes`: the same unless the cache changed since the listing was made. */
  def withSizes(sizes: Map[os.Path, DirStats]): Listing =
    if sizes eq sortedWith then this
    else
      val (sorted, totals) = FilesLogic.resized(entries, this.totals, sortedWith, sizes)
      Listing.of(sorted, sizes, own, totals, id)

object Listing:
  /** The listing of `entries` of the directory `id`, which are in the order of [[FilesLogic.sortBySize]] with `sizes`.
    */
  def of(
      entries: Vector[Entry],
      sizes: Map[os.Path, DirStats],
      own: Option[DirStats],
      id: Option[FileId] = None
  ): Listing =
    of(entries, sizes, own, FilesLogic.totals(entries, sizes), id)

  private def of(
      entries: Vector[Entry],
      sizes: Map[os.Path, DirStats],
      own: Option[DirStats],
      totals: Totals,
      id: Option[FileId]
  ): Listing =
    val pending = FilesLogic.pending(entries, sizes)
    val stats = own.filter(_ => pending.isEmpty).map(FilesLogic.dirStats(_, entries, sizes))
    Listing(entries, sizes, totals, pending, pending.toSet, own, stats, id)

/** The pure logic of the Files feature: sizes, sorting, the rows of the list and the delete texts. A directory's size
  * comes from the size cache `sizes` (its recursive [[DirStats]]); until it is there, the directory is pending.
  */
object FilesLogic:
  val ParentName = ".."

  /** Names in alphabetical order, ignoring case first. */
  val ByName: Ordering[Entry] = (a, b) => compareNames(a.name, b.name)

  /** The size shown for `e`: the recursive size for a directory, None while it is pending; the lstat size otherwise. */
  def sizeOf(e: Entry, sizes: Map[os.Path, DirStats]): Option[Long] =
    if e.isDir then sizes.get(e.path).map(_.bytes) else Some(e.size)

  /** `entries` largest first, equal sizes by name; the pending directories come last, by name. */
  def sortBySize(entries: Seq[Entry], sizes: Map[os.Path, DirStats]): Vector[Entry] =
    val keyed = entries.iterator.map(e => (key(e, sizes), e)).toArray
    keyed.sortInPlaceBy(_._1)(using BySizeKey)
    keyed.iterator.map(_._2).toVector

  /** `entries` in the order of [[sortBySize]] again after the size of the entry at `path` changed from `before` to
    * `after`, the only change between the two: the entry moves to its new place, both found by binary search, and the
    * others keep their order. If `entries` were not in that order with `before`, they are sorted again.
    */
  def resorted(
      entries: Vector[Entry],
      path: os.Path,
      before: Map[os.Path, DirStats],
      after: Map[os.Path, DirStats]
  ): Vector[Entry] =
    keys(entries, before).search(dirKey(path, before))(using BySizeKey) match
      case Searching.Found(i) if entries(i).path == path =>
        val e = entries(i)
        val rest = entries.take(i) ++ entries.drop(i + 1)
        val j = keys(rest, after).search(key(e, after))(using BySizeKey).insertionPoint
        (rest.take(j) :+ e) ++ rest.drop(j)
      case _ => sortBySize(entries, after)

  /** `entries` and their totals `t` with `before`, in the order of [[sortBySize]], again after the sizes changed to
    * `after`: the entries whose stats changed are taken out, sorted and merged into the others, which keep their order,
    * and their old stats in the totals are replaced by the new ones. For k changed entries that is one pass over the
    * entries and a sort of the k, not of all. If the others were not in that order, all are sorted and summed up again.
    */
  def resized(
      entries: Vector[Entry],
      t: Totals,
      before: Map[os.Path, DirStats],
      after: Map[os.Path, DirStats]
  ): (Vector[Entry], Totals) =
    val changed = Vector.newBuilder[Entry]
    val kept = Vector.newBuilder[Entry]
    val keptSizes = mutable.ArrayBuilder.ofLong()
    var bytes = t.bytes
    var items = t.items
    var inOrder = true
    var lastSize = 0L
    var lastName = ""
    for e <- entries do
      val old = if e.isDir then before.get(e.path) else None
      val now = if e.isDir then after.get(e.path) else None
      if old != now then
        changed += e
        bytes += now.fold(0L)(_.bytes) - old.fold(0L)(_.bytes)
        items += now.fold(0L)(_.items) - old.fold(0L)(_.items)
      else
        val size = sizeKey(e, after)
        if keptSizes.length > 0 && compareKeys(lastSize, lastName, size, e.name) > 0 then inOrder = false
        kept += e
        keptSizes += size
        lastSize = size
        lastName = e.name
    if !inOrder then (sortBySize(entries, after), totals(entries, after))
    else (merged(sortBySize(changed.result(), after), kept.result(), keptSizes.result(), after), Totals(bytes, items))

  /** `a` and `b`, both in the order of [[sortBySize]] with `sizes`, merged into one list in that order; `bSizes` are
    * the sort sizes of `b` (see [[sizeKey]]).
    */
  private def merged(
      a: Vector[Entry],
      b: Vector[Entry],
      bSizes: Array[Long],
      sizes: Map[os.Path, DirStats]
  ): Vector[Entry] =
    val aSizes = a.iterator.map(sizeKey(_, sizes)).toArray
    val out = Vector.newBuilder[Entry]
    out.sizeHint(a.size + b.size)
    var i = 0
    var j = 0
    while i < a.size || j < b.size do
      if j == b.size || i < a.size && compareKeys(aSizes(i), a(i).name, bSizes(j), b(j).name) < 0 then
        out += a(i)
        i += 1
      else
        out += b(j)
        j += 1
    out.result()

  /** The index of `e` in `entries`, found by binary search; `entries` must be in the order of [[sortBySize]]. */
  def indexOf(entries: Vector[Entry], e: Entry, sizes: Map[os.Path, DirStats]): Option[Int] =
    indexOfKey(entries, key(e, sizes), e.path, sizes)

  /** The index of the directory at `path` in `entries`, found by binary search; `entries` must be in the order of
    * [[sortBySize]].
    */
  def indexOfDir(entries: Vector[Entry], path: os.Path, sizes: Map[os.Path, DirStats]): Option[Int] =
    indexOfKey(entries, dirKey(path, sizes), path, sizes)

  private def indexOfKey(
      entries: Vector[Entry],
      k: SortKey,
      path: os.Path,
      sizes: Map[os.Path, DirStats]
  ): Option[Int] =
    keys(entries, sizes).search(k)(using BySizeKey) match
      case Searching.Found(i) if entries(i).path == path => Some(i)
      case _                                             => None

  /** The paths of the directories in `entries` whose size is pending, in the order of `entries`. */
  def pending(entries: Seq[Entry], sizes: Map[os.Path, DirStats]): Vector[os.Path] =
    entries.iterator.filter(e => e.isDir && !sizes.contains(e.path)).map(_.path).toVector

  /** The total size of `entries`, without the pending directories. */
  def total(entries: Seq[Entry], sizes: Map[os.Path, DirStats]): Long = entries.iterator.flatMap(sizeOf(_, sizes)).sum

  /** The number of `entries` plus the items below the directories whose size is known. */
  def itemCount(entries: Seq[Entry], sizes: Map[os.Path, DirStats]): Long =
    entries.size + entries.iterator.filter(_.isDir).flatMap(e => sizes.get(e.path)).map(_.items).sum

  /** The totals of `entries` with `sizes`. */
  def totals(entries: Seq[Entry], sizes: Map[os.Path, DirStats]): Totals =
    Totals(total(entries, sizes), itemCount(entries, sizes))

  /** The stats of the directory whose entries are `entries` and which adds `own` itself (see [[FileSource.ownStats]]),
    * from the sizes of its directory entries in `sizes`: what a walk of it would give.
    */
  def dirStats(own: DirStats, entries: Seq[Entry], sizes: Map[os.Path, DirStats]): DirStats =
    val Totals(bytes, items) = totals(entries, sizes)
    val unreadable = entries.iterator.filter(_.isDir).flatMap(e => sizes.get(e.path)).map(_.unreadable).sum
    DirStats(own.bytes + bytes, own.items + items, own.unreadable + unreadable)

  /** `t`, the totals of `entries` with `before`, after the size of the entry at `path` changed to the one in `after`,
    * the only change to the sizes of `entries`: the entry is found by binary search, as in [[resorted]], and its old
    * size replaced by the new one. If `entries` were not in the order of [[sortBySize]] with `before`, they are summed
    * up again.
    */
  def retotaled(
      t: Totals,
      entries: Vector[Entry],
      path: os.Path,
      before: Map[os.Path, DirStats],
      after: Map[os.Path, DirStats]
  ): Totals =
    keys(entries, before).search(dirKey(path, before))(using BySizeKey) match
      case Searching.Found(i) if entries(i).path == path =>
        if !entries(i).isDir then t
        else
          val (old, now) = (before.get(path), after.get(path))
          Totals(
            t.bytes - old.fold(0L)(_.bytes) + now.fold(0L)(_.bytes),
            t.items - old.fold(0L)(_.items) + now.fold(0L)(_.items)
          )
      case _ => totals(entries, after)

  /** `size` as a percentage (0–100) of `total`; 0 if the total is 0. */
  def percentOf(size: Long, total: Long): Double = if total <= 0 then 0.0 else size.toDouble * 100 / total

  /** The mark before the name of an entry whose `rm` command is in the delete script. */
  val ScriptMark: String = "×"

  /** The name of `e` as the list shows it: `name/` for a directory, `name → target` for a symlink, and ` !` at the end
    * if it is unreadable. With `scripted`, for an entry in the delete script, it starts with [[ScriptMark]]: `× name/`.
    */
  def displayName(e: Entry, scripted: Boolean = false): String =
    val name = Text.sanitize(e.name)
    val shown = e.kind match
      case EntryKind.Dir     => name + "/"
      case EntryKind.Symlink => e.linkTarget.fold(name + " →")(t => s"$name → ${Text.sanitize(t)}")
      case _                 => name
    val marked = if scripted then s"$ScriptMark $shown" else shown
    if e.readable then marked else marked + " !"

  /** The `..` row. */
  val ParentRow: Row = Row(None, ParentName, "", "", 0.0, pending = false)

  /** The row of `e` in a list of `total` bytes. The size column of a pending directory shows `pendingMark`, e.g. a
    * spinner frame. `scripted` marks an entry whose `rm` command is in the delete script.
    */
  def row(
      e: Entry,
      sizes: Map[os.Path, DirStats],
      total: Long,
      pendingMark: String = Text.Ellipsis,
      scripted: Boolean = false
  ): Row =
    val name = displayName(e, scripted)
    sizeOf(e, sizes) match
      case Some(size) =>
        val p = percentOf(size, total)
        Row(Some(e), name, Units.bytes(size), Units.percent(p), p / 100, pending = false, scripted)
      case None => Row(Some(e), name, pendingMark, "", 0.0, pending = true, scripted)

  /** The question of the delete dialog, e.g. `Delete "build/" (1 284 items, 412.3 MiB)?` for a directory with `stats`
    * or `Delete "a.txt" (file, 12.0 KiB)?`.
    */
  def deletePrompt(entry: Entry, stats: Option[DirStats]): String =
    s"Delete ${quoted(entry)} (${details(entry, stats)})?"

  /** What `entry` is and how big: `file, 2.1 GiB`, `symlink, 13 B` or `special file, 0 B`, and for a directory
    * `1 284 items, 412.3 MiB` with `stats`, else `directory`. `dirNoun` puts `directory, ` before the item count.
    */
  private[files] def details(entry: Entry, stats: Option[DirStats], dirNoun: Boolean = false): String =
    def about(kind: String) = s"$kind, ${Units.bytes(entry.size)}"
    entry.kind match
      case EntryKind.Dir =>
        val noun = if dirNoun then "directory, " else ""
        stats.fold("directory")(s => s"$noun${items(s.items)}, ${Units.bytes(s.bytes)}")
      case EntryKind.File    => about("file")
      case EntryKind.Symlink => about("symlink")
      case EntryKind.Other   => about("special file")

  /** The status note after the delete of `entry` ended with `result`: success, the error if nothing could be deleted,
    * or how many entries could not be deleted, each failure with the first error as details.
    */
  def deleteNote(entry: Entry, result: DeleteResult): Note =
    if result.failed == 0 then Note(StatusLevel.Ok, s"Deleted ${quoted(entry)}")
    else if result.deleted == 0 && result.failed == 1 then
      Note(StatusLevel.Error, s"Could not delete ${quoted(entry)}", result.firstError.map(NoteDetail.Cut(_)))
    else
      Note(
        StatusLevel.Warn,
        s"${entries(result.failed)} could not be deleted",
        result.firstError.map(NoteDetail.Cut(_))
      )

  /** The status note after the `rm` command of an entry went into the delete script `file`, which now holds `count`
    * commands: `Added to the delete script (3 entries)`, then the full path, with `home` shown as `~`.
    */
  def addedNote(file: os.Path, count: Int, home: Option[os.Path]): Note =
    wrappedNote(StatusLevel.Ok, s"Added to the delete script (${entries(count)})", shownPath(file, home))

  /** The status note after `d` on an entry whose `rm` command is in the delete script `file` already. */
  def alreadyNote(file: os.Path, home: Option[os.Path]): Note =
    wrappedNote(StatusLevel.Info, "Already in the delete script", shownPath(file, home))

  /** The status note after `d` on an entry that got only a comment, no command, in the delete script `file`, for
    * `reason`.
    */
  def skippedNote(file: os.Path, reason: SkipReason, home: Option[os.Path]): Note =
    val why = reason match
      case SkipReason.InvalidName        => "the name is not valid UTF-8"
      case SkipReason.MountsBelow(count) => s"${mountPoints(count)} at or below it"
      case SkipReason.MountsUnknown(e)   => e.message
    wrappedNote(StatusLevel.Warn, s"Not added: $why", shownPath(file, home))

  /** The status note after `d` found the delete script `file` gone: the marks went with it, and `d` starts it again. */
  def scriptGoneNote(file: os.Path, home: Option[os.Path]): Note =
    wrappedNote(StatusLevel.Warn, "The delete script is gone: d starts a new one", shownPath(file, home))

  /** The status note once a write left a cut-off line in the delete script `file`, and on each `d` after that. */
  def scriptDamagedNote(file: os.Path, home: Option[os.Path]): Note =
    wrappedNote(StatusLevel.Error, "The script has a cut-off line: don't run it", shownPath(file, home))

  /** The status note when the `rm` command of an entry could not be written to the delete script. */
  def scriptFailedNote(error: String): Note =
    wrappedNote(StatusLevel.Error, "Not added to the delete script", error)

  private def wrappedNote(level: StatusLevel, text: String, detail: String): Note =
    Note(level, text, Some(NoteDetail.Wrapped(detail)))

  /** `1 mount point` or `1 284 mount points`. */
  private[files] def mountPoints(n: Long): String =
    if n == 1 then "1 mount point" else s"${Units.grouped(n)} mount points"

  /** `path`, sanitized, with `home` written as `~`: `~/project/delete_files_….sh`. */
  def shownPath(path: os.Path, home: Option[os.Path]): String =
    val shown = home.filter(h => h.segmentCount > 0 && path.startsWith(h) && path != h) match
      case Some(h) => "~/" + path.relativeTo(h).toString
      case None    => path.toString
    Text.sanitize(shown)

  /** The sanitized name of `entry` in quotes, with a `/` for a directory: `"build/"`. */
  private def quoted(entry: Entry): String =
    val name = Text.sanitize(entry.name)
    if entry.isDir then s""""$name/"""" else s""""$name""""

  /** `sizes` without the stale entries once `path` changed: `path` itself, everything below it, and the directories
    * above it, whose totals include it. The paths are compared as text, as this goes over the whole cache.
    */
  def invalidate(sizes: Map[os.Path, DirStats], path: os.Path): Map[os.Path, DirStats] =
    val target = text(path)
    sizes.filterNot: (p, _) =>
      val s = text(p)
      s == target || within(s, target) || within(target, s)

  /** `sizes` once it holds more than `limit` directories: cut down to the ones next to `dir` (`dir`, its parent and its
    * entries, which the list needs) and at most half the room these leave, the nearest to `dir` first, a whole distance
    * at a time. The distance is the number of steps from `dir` up and down the tree. Keeping only half the room means
    * that the next prune comes after that many new sizes at the earliest, not on each one: as the cache holds sizes
    * besides those of the entries (see [[FilesFeature.MaxCachedSizes]]), that is many.
    */
  def bounded(sizes: Map[os.Path, DirStats], dir: os.Path, limit: Int): Map[os.Path, DirStats] =
    if sizes.size <= limit then sizes
    else
      val target = text(dir)
      val distances = sizes.keysIterator.map(p => distance(text(p), target)).toArray
      val counts = distances.groupMapReduce(identity)(_ => 1)(_ + _).toVector.sortBy(_._1)
      val (near, far) = counts.span(_._1 <= 1)
      val room = (limit - near.map(_._2).sum) / 2
      val fits = far.iterator.scanLeft(0)(_ + _._2).drop(1).takeWhile(_ <= room).size
      val farthest = far.take(fits).lastOption.fold(1)(_._1)
      sizes.iterator.zip(distances).collect { case (kept, d) if d <= farthest => kept }.toMap

  /** `path` as text, with the root as the empty text, so that `/` after it starts each segment. */
  private def text(path: os.Path): String =
    val s = path.toString
    if s == "/" then "" else s

  /** True if the path `a` is below the path `b`, both as [[text]]. */
  private def within(a: String, b: String): Boolean =
    a.length > b.length && a.charAt(b.length) == '/' && a.startsWith(b)

  /** The number of steps between the paths `a` and `b`, both as [[text]], in the directory tree: the segments of each
    * after the ones they share.
    */
  private def distance(a: String, b: String): Int =
    val n = a.length.min(b.length)
    var i = 0
    while i < n && a.charAt(i) == b.charAt(i) do i += 1
    def ends(s: String) = i == s.length || s.charAt(i) == '/'
    val shared = if ends(a) && ends(b) then i else a.lastIndexOf('/', i - 1).max(0)
    slashes(a, shared) + slashes(b, shared)

  /** The number of `/` in `s` from index `from` on. */
  private def slashes(s: String, from: Int): Int =
    var count = 0
    var i = from
    while i < s.length do
      if s.charAt(i) == '/' then count += 1
      i += 1
    count

  /** The sort key of an entry: its size, or [[Pending]] while it is pending, and its name. */
  private final case class SortKey(size: Long, name: String)

  /** The sort size of a pending directory, below every real size, so that it comes last. */
  private val Pending = Long.MinValue

  /** The sort size of `e`: [[sizeOf]], or [[Pending]]. */
  private def sizeKey(e: Entry, sizes: Map[os.Path, DirStats]): Long =
    if e.isDir then sizes.get(e.path).fold(Pending)(_.bytes) else e.size

  private def key(e: Entry, sizes: Map[os.Path, DirStats]): SortKey = SortKey(sizeKey(e, sizes), e.name)

  /** The sort key the directory at `path` has with `sizes`. */
  private def dirKey(path: os.Path, sizes: Map[os.Path, DirStats]): SortKey =
    SortKey(sizes.get(path).fold(Pending)(_.bytes), path.last)

  private def keys(entries: Vector[Entry], sizes: Map[os.Path, DirStats]): collection.IndexedSeqView[SortKey] =
    entries.view.map(key(_, sizes))

  /** The order of [[sortBySize]] on sort keys: the known sizes largest first, equal sizes by name, then the pending
    * entries by name.
    */
  private val BySizeKey: Ordering[SortKey] = (a, b) => compareKeys(a.size, a.name, b.size, b.name)

  private def compareKeys(size: Long, name: String, otherSize: Long, otherName: String): Int =
    if size != otherSize then java.lang.Long.compare(otherSize, size) else compareNames(name, otherName)

  private def compareNames(a: String, b: String): Int =
    val c = a.compareToIgnoreCase(b)
    if c != 0 then c else a.compareTo(b)

  private def items(n: Long): String = if n == 1 then "1 item" else s"${Units.grouped(n)} items"

  private def entries(n: Long): String = if n == 1 then "1 entry" else s"${Units.grouped(n)} entries"
