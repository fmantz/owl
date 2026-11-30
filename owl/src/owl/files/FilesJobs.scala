// Created by Claude Code
// Checked by Florian Mantz
package owl.files

import owl.app.{FeatureMsg, JobContext}

/** The messages of the Files jobs. */
enum FilesMsg extends FeatureMsg:
  /** The `listing` of `dir` and the free space of its file system. */
  case Listed(dir: os.Path, listing: Listing, freeSpace: Option[Long])

  case ListFailed(dir: os.Path, error: String)

  /** The list job has read `entries` entries of `dir` so far and is still reading it. */
  case ListProgress(dir: os.Path, entries: Int)

  /** The sizes of the directories that finished since the last one, and of the directories below them that finished
    * (see [[FilesJobs.NestedDepth]] and [[FilesJobs.KeptItems]]), for the size cache.
    */
  case SizeComputed(sizes: Map[os.Path, DirStats], nested: Map[os.Path, DirStats])

  /** The size job has counted `items` entries in `path` so far and is still walking it. */
  case SizingProgress(path: os.Path, items: Long)

  /** Every directory of a size job for `dir` has its size. */
  case SizingDone(dir: os.Path)

  /** `handled` entries of the delete of `path` are done so far (deleted or failed). */
  case DeleteProgress(path: os.Path, handled: Int)

  case Deleted(path: os.Path, result: DeleteResult)

  /** The `rm` command for `path` is in the delete script `file`. */
  case ScriptAdded(path: os.Path, file: os.Path)

  /** The delete script `file` got only a comment for `path`, no `rm` command, for `reason`. */
  case ScriptSkipped(path: os.Path, file: os.Path, reason: SkipReason)

  /** The `rm` command for `path` could not be written to the delete script. */
  case ScriptFailed(path: os.Path, error: ScriptError)

  /** A `d` that writes nothing found the delete script `file` still there. */
  case ScriptThere(file: os.Path)

/** The background jobs of the Files feature. All file system access happens inside them. */
object FilesJobs:
  /** How many levels of directories below a sized directory go into [[FilesMsg.SizeComputed]] too, so opening one of
    * them needs no new walk.
    */
  val NestedDepth = 2

  /** A directory deeper below a sized directory than [[NestedDepth]] goes into [[FilesMsg.SizeComputed]] too if it has
    * at least this many items, so that a walk cancelled further down keeps it.
    */
  val KeptItems = 10_000L

  /** While a size job walks a directory, it reports how far it got at most once per `SizingInterval` nanoseconds; the
    * sizes of the directories it finished it sends together, at most once per `SizingInterval` too. A listing and a
    * delete report their progress at most once per `SizingInterval` as well.
    */
  val SizingInterval: Long = 200_000_000L

  /** The nanoseconds a size job waits per entry of the list between two batches of sizes (see [[batchInterval]]). */
  val BatchTimePerEntry: Long = 4_000L

  /** How long, in nanoseconds, a size job for a list of `entries` entries collects sizes before it sends them: at least
    * [[SizingInterval]], and longer for a long list. A batch can make the UI thread go over the whole list, so the time
    * between batches grows with the list to keep that a small share of the UI thread's time: 100,000 entries get a
    * batch every 400 ms, 1,000,000 entries one every 4 s.
    */
  def batchInterval(entries: Int): Long = SizingInterval.max(entries * BatchTimePerEntry)

  /** Lists `dir`: emits [[FilesMsg.Listed]], with the entries sorted by their sizes in the size cache `sizes`, or
    * [[FilesMsg.ListFailed]]. Working out the [[Listing]] here keeps it off the UI thread. While it reads the entries,
    * it emits a [[FilesMsg.ListProgress]] every [[SizingInterval]] on the nanosecond `clock`. With an `expected` id,
    * `dir` must still be that directory (see [[FileSource.list]]). Once cancelled it stops and emits nothing more.
    */
  def listJob(
      fs: FileSource,
      dir: os.Path,
      sizes: Map[os.Path, DirStats] = Map.empty,
      expected: Option[FileId] = None,
      clock: () => Long = () => System.nanoTime()
  ): JobContext => Unit = ctx =>
    var id = Option.empty[FileId]
    var reported = clock()
    def progress(read: Int): Unit =
      val now = clock()
      if now - reported >= SizingInterval && !ctx.isCancelled then
        reported = now
        ctx.emit(FilesMsg.ListProgress(dir, read))
    fs.list(dir, () => ctx.isCancelled, progress, expected, opened => id = Some(opened)) match
      case _ if ctx.isCancelled => ()
      case Right(entries)       =>
        val sorted = FilesLogic.sortBySize(entries, sizes)
        if !ctx.isCancelled then
          val listing = Listing.of(sorted, sizes, fs.ownStats(dir, entries), id)
          ctx.emit(FilesMsg.Listed(dir, listing, fs.freeSpace(dir)))
      case Left(error) => ctx.emit(FilesMsg.ListFailed(dir, error))

  /** Sizes the directories `children` of `dir` one after the other: emits the sizes of the finished ones in a
    * [[FilesMsg.SizeComputed]] at most every `interval` (see [[batchInterval]]) on the nanosecond `clock`, the rest at
    * the end, then [[FilesMsg.SizingDone]]. Batching them lets the list re-sort a few times per second at most, not
    * once per directory. While one is walked, it emits a [[FilesMsg.SizingProgress]] every [[SizingInterval]], after
    * the finished sizes that are due, which include the directories below it that finished so far. The walks don't
    * enter the directories whose sizes the size cache `sizes` has, so a job started again after a cancelled one goes on
    * where that one got to. Once cancelled it stops and emits nothing more.
    */
  def sizeJob(
      fs: FileSource,
      dir: os.Path,
      children: Seq[os.Path],
      sizes: Map[os.Path, DirStats] = Map.empty,
      interval: Long = SizingInterval,
      clock: () => Long = () => System.nanoTime()
  ): JobContext => Unit = ctx =>
    val sized = Map.newBuilder[os.Path, DirStats]
    val nested = Map.newBuilder[os.Path, DirStats]
    var unsent = false
    var sent = clock()
    def send(now: Long): Unit =
      if unsent && !ctx.isCancelled then ctx.emit(FilesMsg.SizeComputed(sized.result(), nested.result()))
      sized.clear()
      nested.clear()
      unsent = false
      sent = now
    val todo = children.iterator
    while !ctx.isCancelled && todo.hasNext do
      val child = todo.next()
      val depth = child.segmentCount
      var reported = clock()
      def progress(items: Long): Unit =
        val now = clock()
        if now - reported >= SizingInterval && !ctx.isCancelled then
          reported = now
          if unsent && now - sent >= interval then send(now)
          ctx.emit(FilesMsg.SizingProgress(child, items))
      def finished(path: os.Path, stats: DirStats): Unit =
        if path.segmentCount - depth <= NestedDepth || stats.items >= KeptItems then
          nested += path -> stats
          unsent = true
      val stats = fs.walk(child, () => ctx.isCancelled, finished, progress, sizes.get)
      if !ctx.isCancelled then
        sized += child -> stats
        unsent = true
        val now = clock()
        if now - sent >= interval then send(now)
    send(sent)
    if !ctx.isCancelled then ctx.emit(FilesMsg.SizingDone(dir))

  /** Deletes `entry` recursively: emits [[FilesMsg.DeleteProgress]] after the first entry and then at most every
    * [[SizingInterval]] on the nanosecond `clock`, so a huge tree does not flood the UI, and [[FilesMsg.Deleted]] with
    * the result at the end.
    */
  def deleteJob(fs: FileSource, entry: Entry, clock: () => Long = () => System.nanoTime()): JobContext => Unit = ctx =>
    var reported = 0L
    def progress(handled: Int): Unit =
      val now = clock()
      if handled == 1 || now - reported >= SizingInterval then
        reported = now
        ctx.emit(FilesMsg.DeleteProgress(entry.path, handled))
    val result = fs.delete(entry, progress, () => ctx.isCancelled)
    ctx.emit(FilesMsg.Deleted(entry.path, result))

  /** Writes the `rm` command for `entry`, whose stats are `stats` if it is a directory, to `target`, the session's
    * delete script of `config`. Emits [[FilesMsg.ScriptAdded]], [[FilesMsg.ScriptSkipped]] if only a comment could be
    * written for `entry`, or [[FilesMsg.ScriptFailed]]. It deletes nothing.
    */
  def scriptJob(
      fs: FileSource,
      config: DeleteScript.Config,
      target: ScriptTarget,
      entry: Entry,
      stats: Option[DirStats]
  ): JobContext => Unit = ctx =>
    val lines = scriptLines(fs, config, entry, stats)
    ctx.emit(scriptMsg(entry.path, lines, writeLines(config, target, lines)))

  /** Writes nothing, and only looks whether the delete script `file` of `config` is there, for a `d` on the entry at
    * `path`: emits [[FilesMsg.ScriptThere]], or [[FilesMsg.ScriptFailed]] with [[ScriptError.Missing]] if it is gone.
    */
  def scriptCheckJob(config: DeleteScript.Config, path: os.Path, file: os.Path): JobContext => Unit = ctx =>
    ctx.emit(
      if config.sink.missing(file) then FilesMsg.ScriptFailed(path, ScriptError.Missing(file))
      else FilesMsg.ScriptThere(file)
    )

  /** The lines of `entry`. Mount points at or below a directory come from `fs`, asked anew each time, as they change.
    */
  private def scriptLines(
      fs: FileSource,
      config: DeleteScript.Config,
      entry: Entry,
      stats: Option[DirStats]
  ): ScriptLines =
    val below = if entry.isDir then fs.mountsBelow(entry.path) else BelowDir.NoMounts
    DeleteScript.entry(entry, stats, config.now(), below)

  /** Writes `lines` to `target`, but no second comment for the same entry, and gives the script's path. Without a
    * write, it looks whether the script is still there.
    */
  private def writeLines(
      config: DeleteScript.Config,
      target: ScriptTarget,
      lines: ScriptLines
  ): Either[ScriptError, os.Path] = (lines, target) match
    case (ScriptLines.CommentOnly(_, _), ScriptTarget.AlreadyCommented(file)) =>
      if config.sink.missing(file) then Left(ScriptError.Missing(file)) else Right(file)
    case _ =>
      DeleteScript.add(config.sink, config.startDir, config.home.toList, config.start, target.script, lines.text)

  private def scriptMsg(path: os.Path, lines: ScriptLines, written: Either[ScriptError, os.Path]): FilesMsg =
    written match
      case Left(error) => FilesMsg.ScriptFailed(path, error)
      case Right(file) =>
        lines match
          case ScriptLines.Command(_)             => FilesMsg.ScriptAdded(path, file)
          case ScriptLines.CommentOnly(_, reason) => FilesMsg.ScriptSkipped(path, file, reason)
