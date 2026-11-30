// Created by Claude Code
// Checked by Florian Mantz
package owl.files

import scala.util.control.NonFatal

import owl.app.{Binding, Cmd, FeatureId, FeatureModule, FeatureMsg, JobContext, JobFailed, UiContext, Update, WallClock}
import owl.ui.{Key, Rect, Role, ScreenBuffer, Span, StatusLevel, Theme}
import owl.ui.widgets.{Align, Bar, Column, ColumnWidth, ConfirmDialog, LineFit, Spinner, StatusLine, StatusView, Table}
import owl.util.{Text, Units}

/** Feature 1, the disk usage browser (spec §2): the entries of a directory, largest first, with the directory sizes
  * computed in the background, MC-style navigation, deletion after a confirmation, and the session's delete script,
  * which collects `rm` commands to run later. All file system access goes through `fs` and the sink of `scriptConfig`,
  * in jobs. Browsing starts in `start`; `startNote` is shown in the status area from the start, e.g. why `--path` could
  * not be used. `scriptConfig` says where the delete script goes; without it, `d` writes nothing and says so.
  */
final class FilesFeature(
    fs: FileSource,
    start: os.Path,
    startNote: Option[Note] = None,
    private[owl] val scriptConfig: Option[DeleteScript.Config] = None
) extends FeatureModule[FilesState]:
  import FilesFeature.*

  val id: FeatureId = FeatureId.Files

  def init: Update[FilesState] = load(FilesState(start, note = startNote), start, None)

  def context(s: FilesState): UiContext = if s.confirm.isDefined then UiContext.Dialog else UiContext.List

  def bindings(s: FilesState): List[Binding[FilesState]] =
    if s.confirm.isDefined then dialogBindings else listBindings(s)

  def onMsg(s: FilesState, m: FeatureMsg): Update[FilesState] = m match
    case FilesMsg.Listed(dir, listing, free) if s.loading.contains(dir) => listed(s, dir, listing, free)
    case FilesMsg.ListFailed(dir, error) if s.loading.contains(dir)     =>
      val failed = s.copy(loading = None, note = Some(Note(StatusLevel.Error, error)))
      if dir == s.dir then
        val empty = failed.listing(Vector.empty, s.sizes).copy(pending = Set.empty, own = None)
        (empty.withCursor(empty.cursor), List(Cmd.Cancel(SizeJob)))
      else resumeSizing(failed)
    case FilesMsg.ListProgress(dir, read) if s.loading.contains(dir) => (s.copy(read = read), Nil)
    case FilesMsg.SizeComputed(sized, nested)                        =>
      val sizes = FilesLogic.bounded(s.sizes ++ nested ++ sized, s.dir, MaxCachedSizes + s.entries.size)
      val counted = s.counted.filterNot((p, _) => sized.contains(p))
      (resorted(s, sized.keySet, sizes).copy(pending = s.pending -- sized.keySet, counted = counted), Nil)
    case FilesMsg.SizingProgress(path, items) if s.pending.contains(path) =>
      (s.copy(counted = Some(path -> items)), Nil)
    case FilesMsg.SizingDone(dir) if dir == s.dir => (withOwnStats(s.copy(pending = Set.empty, counted = None)), Nil)
    case FilesMsg.DeleteProgress(path, handled)   =>
      (s.copy(deleting = s.deleting.map(d => if d.entry.path == path then d.copy(handled = handled) else d)), Nil)
    case FilesMsg.Deleted(path, result) =>
      val entry = s.deleting.map(_.entry).filter(_.path == path)
      val note = entry.fold(Note(StatusLevel.Info, s"Delete of $path done"))(FilesLogic.deleteNote(_, result))
      refreshAfterDelete(s, path, note)
    case FilesMsg.ScriptAdded(path, file) =>
      val next = s.script.added(file, path)
      (s.copy(script = next, note = Some(FilesLogic.addedNote(file, next.paths.size, home))), Nil)
    case FilesMsg.ScriptSkipped(path, file, reason) =>
      (s.copy(script = s.script.skipped(file, path), note = Some(FilesLogic.skippedNote(file, reason, home))), Nil)
    case FilesMsg.ScriptThere(file) =>
      val note = s.script.file match
        case ScriptFile.Damaged(_, _) => FilesLogic.scriptDamagedNote(file, home)
        case _                        => FilesLogic.alreadyNote(file, home)
      (s.copy(script = s.script.copy(adding = None), note = Some(note)), Nil)
    case FilesMsg.ScriptFailed(_, ScriptError.Missing(file)) =>
      (s.copy(script = ScriptState(), note = Some(FilesLogic.scriptGoneNote(file, home))), Nil)
    case FilesMsg.ScriptFailed(_, ScriptError.Damaged(file, _)) =>
      (s.copy(script = s.script.markedDamaged(file), note = Some(FilesLogic.scriptDamagedNote(file, home))), Nil)
    case FilesMsg.ScriptFailed(_, error) => scriptFailed(s, error.message)
    case JobFailed(key, message)         => failed(s, key, message)
    case _                               => (s, Nil)

  override def onTick(s: FilesState, now: WallClock, active: Boolean): Update[FilesState] =
    (s.copy(tick = s.tick + 1), Nil)

  override def onResize(s: FilesState, area: Rect): FilesState =
    val resized = s.copy(viewHeight = (area.h - 1).max(1))
    resized.withCursor(resized.cursor)

  /** The list as a table (name, size, percentage, bar), and the confirm dialog over it while it is open. */
  def render(s: FilesState, buf: ScreenBuffer, area: Rect): Unit =
    val barWidth = Table.widths(Columns, area.w).last
    Table.draw(buf, area, Columns, s.rowCount, s.cursor)(i => tableRow(s, s.row(i), barWidth))
    s.confirm.foreach(_.dialog.draw(buf, area))

  /** The path, the total size and item count, the free space, the latest note and the progress of a delete or of the
    * sizing.
    */
  def status(s: FilesState): StatusView =
    val Totals(total, items) = s.totals
    // a wrapped note may take the rows of the free space, then of the total, and at last of the directory
    def spare(priority: Int) = Option.when(s.note.exists(_.wraps))(priority)
    val summary = Vector(
      StatusLine(Vector(Span(s.dir.toString, Role.Heading)), LineFit.CutStart(spare(2))),
      StatusLine(
        Vector(
          Span(s"Total: ${Units.bytes(total)} · ${Units.grouped(items)} ${if items == 1 then "item" else "items"}")
        ),
        LineFit.Cut(spare(1))
      ),
      StatusLine(Vector(Span(s"Free: ${s.freeSpace.fold("unknown")(Units.bytes)}")), LineFit.Cut(spare(0)))
    )
    val reading = s.loading.toVector.map: _ =>
      val read = if s.read > 0 then s" · ${Units.grouped(s.read)} entries" else ""
      StatusLine.of(Span(s"${Spinner.frame(s.tick)} Reading the directory…$read"))
    val sizing = s.counted.toVector.collect:
      case (path, items) if s.pending.contains(path) =>
        val name = Text.sanitize(path.last)
        StatusLine.of(Span(s"${Spinner.frame(s.tick)} Sizing $name/ · ${Units.grouped(items)} items"))
    StatusView(summary ++ s.note.toVector.flatMap(noteLines) ++ reading ++ sizing, progress(s))

  def help: Seq[(String, String)] = Binding.helpRows(listBindings(FilesState(start)) ++ dialogBindings)

  private val navigation: List[Binding[FilesState]] = Binding.navigation(move)

  private def listBindings(s: FilesState): List[Binding[FilesState]] =
    List(
      Binding[FilesState](
        List(Key.Enter),
        "Enter",
        "Open",
        "",
        "Open the directory (on .. go to the parent)",
        enabled = s.onParent || s.selected.exists(_.isDir)
      )(open),
      Binding[FilesState](
        List(Key.Backspace, Key.Left),
        "Bksp/←",
        "Up",
        "",
        "Go to the parent directory",
        enabled = s.hasParent
      )(up),
      Binding[FilesState](
        List(Key.Ch('D')),
        "D",
        "Delete",
        "Del",
        "Delete the selected file or directory now, after a confirmation",
        enabled = s.canDelete
      )(askDelete),
      Binding[FilesState](
        List(Key.Ch('d')),
        "d",
        "Script",
        "Scr",
        "Add an rm command for the selected entry to the session's delete script, deleting nothing",
        enabled = s.canScript
      )(addToScript),
      Binding[FilesState](
        List(Key.Ch('r')),
        "r",
        "Rescan",
        "Scan",
        "Rescan the current directory and compute its sizes again"
      )(rescan)
    ) ++ navigation

  private val dialogBindings: List[Binding[FilesState]] = List(
    Binding[FilesState](List(Key.Ch('o')), "o", "OK", "", "Delete confirmation: delete the entry")(deleteConfirmed),
    Binding[FilesState](List(Key.Ch('c'), Key.Esc), "c", "Cancel", "", "Delete confirmation: keep the entry")(s =>
      (s.copy(confirm = None), Nil)
    )
  )

  private def move(s: FilesState, k: Key): Update[FilesState] =
    val (c, n, h) = (s.cursor, s.rowCount, s.viewHeight)
    val moved = k match
      case Key.Up       => c.up
      case Key.Down     => c.down(n)
      case Key.PageUp   => c.pageUp(h)
      case Key.PageDown => c.pageDown(h, n)
      case Key.Home     => c.home
      case _            => c.end(n)
    (s.withCursor(moved), Nil)

  /** Starts listing `dir`, which [[listed]] then shows, and stops the size job until then, so that the size cache stays
    * the one the list job sorts with and [[listed]] need not go over the entries again. [[listed]] starts the next size
    * job; if the listing fails, [[resumeSizing]] starts the stopped one again. With an `expected` id, the listing fails
    * unless `dir` is still that directory.
    */
  private def load(s: FilesState, dir: os.Path, expected: Option[FileId]): Update[FilesState] =
    (
      s.copy(loading = Some(dir), loadingId = expected, read = 0, pending = Set.empty, counted = None),
      List(Cmd.Cancel(SizeJob), Cmd.Start(ListJob, FilesJobs.listJob(fs, dir, s.sizes, expected)))
    )

  private def open(s: FilesState): Update[FilesState] =
    if s.onParent then up(s)
    else
      s.selected match
        case Some(e) if e.isDir => go(s, e.path, e.id)
        case _                  => (s, Nil)

  private def up(s: FilesState): Update[FilesState] =
    if s.hasParent then go(s, s.dir / os.up, None) else (s, Nil)

  /** Goes to `dir`, unless it is being listed already: a held Enter or Backspace must not start the listing over with
    * each key repeat, while the selection stays where it was. Only a rescan lists it again.
    */
  private def go(s: FilesState, dir: os.Path, expected: Option[FileId]): Update[FilesState] =
    if s.loading.contains(dir) then (s, Nil) else load(s.copy(note = None), dir, expected)

  private def rescan(s: FilesState): Update[FilesState] =
    load(s.listing(s.entries, FilesLogic.invalidate(s.sizes, s.dir)).copy(note = None), s.dir, s.dirId)

  private def askDelete(s: FilesState): Update[FilesState] =
    s.selected.filter(_ => s.canDelete) match
      case Some(e) =>
        val dialog = ConfirmDialog(FilesLogic.deletePrompt(e, s.sizes.get(e.path)), destructive = true)
        (s.copy(confirm = Some(DeleteConfirm(e, dialog))), Nil)
      case None => (s, Nil)

  private def deleteConfirmed(s: FilesState): Update[FilesState] =
    s.confirm match
      case Some(DeleteConfirm(e, _)) =>
        val total = if e.isDir then s.sizes.get(e.path).fold(0L)(_.items + 1) else 1L
        val next = s.copy(confirm = None, note = None, deleting = Some(Deleting(e, 0, total)))
        (next, List(Cmd.Start(DeleteJob, FilesJobs.deleteJob(fs, e))))
      case None => (s, Nil)

  /** Puts the `rm` command for the selected entry into the delete script, in a job; deletes nothing. An entry that is
    * in the script already is not added again, and nothing goes into a damaged script: the job only looks whether the
    * script is gone. One that got only a comment is looked at again, as what kept its command out may be over, but gets
    * no second comment.
    */
  private def addToScript(s: FilesState): Update[FilesState] =
    s.selected.filter(_ => s.canScript) match
      case None    => (s, Nil)
      case Some(e) =>
        s.script.file match
          case ScriptFile.Damaged(file, _)                                         => startCheckJob(s, e, file)
          case ScriptFile.Intact(file, paths, _) if paths.contains(e.path)         => startCheckJob(s, e, file)
          case ScriptFile.Intact(file, _, commented) if commented.contains(e.path) =>
            startScriptJob(s, e, ScriptTarget.AlreadyCommented(file))
          case ScriptFile.Intact(file, _, _) => startScriptJob(s, e, ScriptTarget.Existing(file))
          case ScriptFile.NotWritten         => startScriptJob(s, e, ScriptTarget.New)

  /** Starts the job that writes the lines of `e` to `target`, if this feature has a delete script. */
  private def startScriptJob(s: FilesState, e: Entry, target: ScriptTarget): Update[FilesState] =
    startJobFor(s, e)(FilesJobs.scriptJob(fs, _, target, e, s.sizes.get(e.path)))

  /** Starts the job that looks whether the delete script `file` is gone, for a `d` on `e` that writes nothing. */
  private def startCheckJob(s: FilesState, e: Entry, file: os.Path): Update[FilesState] =
    startJobFor(s, e)(FilesJobs.scriptCheckJob(_, e.path, file))

  private def startJobFor(s: FilesState, e: Entry)(job: DeleteScript.Config => JobContext => Unit): Update[FilesState] =
    scriptConfig match
      case None         => (s.copy(note = Some(Note(StatusLevel.Error, NoScript))), Nil)
      case Some(config) =>
        (s.copy(script = s.script.copy(adding = Some(e.path))), List(Cmd.Start(ScriptJob, job(config))))

  /** `$HOME`, shown as `~` in the notes. */
  private def home: Option[os.Path] = scriptConfig.flatMap(_.home)

  /** Ends the write to the delete script with `error`. */
  private def scriptFailed(s: FilesState, error: String): Update[FilesState] =
    (s.copy(script = s.script.copy(adding = None), note = Some(FilesLogic.scriptFailedNote(error))), Nil)

  /** Shows the `fromJob` listing of `dir`; if the size cache changed since the list job made it, the entries whose
    * sizes changed move to their places first. After a rescan the same entry stays selected, going up selects the
    * directory we came from, and otherwise the directory gets its cursor back. A delete confirmation for the old
    * directory is closed. Then sizes the directories the cache does not know, or, if there are none, puts the stats of
    * `dir` itself in the cache, so that going up to the parent does not walk it again. Without a change to the cache,
    * which [[load]] keeps from coming in, none of this goes over the entries, however many there are.
    */
  private def listed(s: FilesState, dir: os.Path, fromJob: Listing, free: Option[Long]): Update[FilesState] =
    val listing = fromJob.withSizes(s.sizes)
    val confirm = if dir == s.dir then s.confirm else None
    val shown =
      s.copy(
        dir = dir,
        entries = listing.entries,
        totals = listing.totals,
        loading = None,
        freeSpace = free,
        confirm = confirm,
        own = listing.own,
        dirId = listing.id
      )
    val focused =
      if dir == s.dir then s.selected.flatMap(shown.reselect)
      else if s.dir.startsWith(dir) then shown.reselectDir(dir / s.dir.relativeTo(dir).segments.head)
      else None
    val placed = focused.getOrElse(shown.withCursor(shown.cursor))
    val todo = listing.pending
    val cmd =
      if todo.isEmpty then Cmd.Cancel(SizeJob)
      else Cmd.Start(SizeJob, FilesJobs.sizeJob(fs, dir, todo, s.sizes, FilesJobs.batchInterval(listing.entries.size)))
    val sizes = listing.stats.fold(s.sizes)(s.sizes.updated(dir, _))
    (placed.copy(sizes = sizes, pending = listing.pendingSet, sizing = todo.size, counted = None), List(cmd))

  /** Sizes the directories of the list the cache does not know after a listing failed, as [[load]] stopped the size job
    * for it; the walks go on where the stopped one got to. If there are none, puts the stats of the directory itself in
    * the cache.
    */
  private def resumeSizing(s: FilesState): Update[FilesState] =
    val todo = FilesLogic.pending(s.entries, s.sizes)
    if todo.isEmpty then (withOwnStats(s), Nil)
    else
      val job = FilesJobs.sizeJob(fs, s.dir, todo, s.sizes, FilesJobs.batchInterval(s.entries.size))
      (s.copy(pending = todo.toSet, sizing = todo.size, counted = None), List(Cmd.Start(SizeJob, job)))

  /** `s` with the stats of `dir` itself in the size cache once all its entries are sized, put together from theirs, so
    * that going up to the parent does not walk `dir` again.
    */
  private def withOwnStats(s: FilesState): FilesState =
    s.own.filter(_ => s.loading.isEmpty && FilesLogic.pending(s.entries, s.sizes).isEmpty) match
      case Some(own) => s.copy(sizes = s.sizes.updated(s.dir, FilesLogic.dirStats(own, s.entries, s.sizes)))
      case None      => s

  /** The state with the size cache `sizes`, in which the sizes of the entries at `paths` changed: up to [[MaxMoves]] of
    * them move to their new places one after the other (each move copies the list), more are taken out, sorted and
    * merged back at once (see [[FilesLogic.resized]]). The totals follow, and the same entry stays selected.
    */
  private def resorted(s: FilesState, paths: Set[os.Path], sizes: Map[os.Path, DirStats]): FilesState =
    val sorted =
      if paths.sizeIs > MaxMoves then
        val (entries, totals) = FilesLogic.resized(s.entries, s.totals, s.sizes, sizes)
        s.copy(entries = entries, sizes = sizes, totals = totals)
      else
        paths
          .foldLeft(s)((t, path) => moved(t, path, t.sizes.updatedWith(path)(_ => sizes.get(path))))
          .copy(sizes = sizes)
    s.selected.flatMap(sorted.reselect).getOrElse(sorted.withCursor(sorted.cursor))

  /** `s` with the size cache `sizes`, in which only the size of the entry at `path` changed: that entry moves to its
    * new place and the totals follow.
    */
  private def moved(s: FilesState, path: os.Path, sizes: Map[os.Path, DirStats]): FilesState =
    val entries = FilesLogic.resorted(s.entries, path, s.sizes, sizes)
    val totals = FilesLogic.retotaled(s.totals, s.entries, path, s.sizes, sizes)
    s.copy(entries = entries, sizes = sizes, totals = totals)

  /** Ends the delete of `path` with `note`, drops the sizes it changed and lists the current directory again, or, if
    * another directory is being opened, lists that one again, so that the navigation is not lost.
    */
  private def refreshAfterDelete(s: FilesState, path: os.Path, note: Note): Update[FilesState] =
    val next = s.listing(s.entries, FilesLogic.invalidate(s.sizes, path)).copy(deleting = None, note = Some(note))
    s.loading.fold(load(next, s.dir, s.dirId))(load(next, _, s.loadingId))

  private def failed(s: FilesState, key: String, message: String): Update[FilesState] = key match
    case ListJob =>
      resumeSizing(
        s.copy(loading = None, note = Some(Note(StatusLevel.Error, "Listing failed", Some(NoteDetail.Cut(message)))))
      )
    case SizeJob =>
      (
        s.copy(
          pending = Set.empty,
          note = Some(Note(StatusLevel.Error, "Sizing failed", Some(NoteDetail.Cut(message))))
        ),
        Nil
      )
    case DeleteJob =>
      val path = s.deleting.map(_.entry.path)
      val note = Note(StatusLevel.Error, "Delete failed", Some(NoteDetail.Cut(message)))
      path.fold((s.copy(deleting = None, note = Some(note)), Nil))(refreshAfterDelete(s, _, note))
    case ScriptJob => scriptFailed(s, message)
    case _         => (s.copy(note = Some(Note(StatusLevel.Error, message))), Nil)

  /** The lines of the note `n`: its symbol and text in the colour of its level, and its details. */
  private def noteLines(n: Note): Vector[StatusLine] =
    val symbol = if n.level.symbol.isEmpty then "" else n.level.symbol + " "
    StatusLine.of(Span(symbol + n.text, Theme.status(n.level))) +: n.detail.toVector.map:
      case NoteDetail.Cut(text)     => StatusLine.of(Span(text))
      case NoteDetail.Wrapped(text) => StatusLine(Vector(Span(text)), LineFit.Wrap)

  /** The table row of `row`; a directory being sized shows the spinner as its size, and the name of a readable entry in
    * the delete script, already marked with [[FilesLogic.ScriptMark]], is drawn in [[ScriptRole]].
    */
  private def tableRow(s: FilesState, row: Row, barWidth: Int): Table.Row =
    val nameRole =
      if !row.readable then Role.Disabled
      else if row.scripted then ScriptRole
      else if row.isDir then Role.Heading
      else Role.Normal
    val sizing = row.pending && row.entry.exists(e => s.pending.contains(e.path))
    val bar =
      if row.isParent || row.pending then Nil
      else Table.cell(Bar.text(barWidth, row.fraction), Theme.meter(row.fraction * 100))
    Vector(
      Table.cell(row.name, nameRole),
      Table.cell(if sizing then Spinner.frame(s.tick) else row.size),
      Table.cell(row.percent),
      bar
    )

  private def progress(s: FilesState): Option[(Long, Long, String)] =
    s.deleting match
      case Some(d) => Some((d.handled.toLong, d.total.max(d.handled.toLong), "Deleting"))
      case None    => Option.when(s.pending.nonEmpty)(((s.sizing - s.pending.size).toLong, s.sizing.toLong, "Sizing"))

object FilesFeature:
  /** The job keys. */
  val ListJob: String = "list"
  val SizeJob: String = "size"
  val DeleteJob: String = "delete"
  val ScriptJob: String = "script"

  /** The note after `d` in a Files feature built without a delete script. */
  val NoScript: String = "No delete script in this session"

  /** The role of the name of a readable entry in the delete script. */
  val ScriptRole: Role = Role.StatusWarn

  /** How many directory sizes the cache keeps besides those of the directory shown; past it, the ones farthest from the
    * directory shown are dropped (see [[FilesLogic.bounded]]).
    */
  val MaxCachedSizes = 50000

  /** Up to this many new sizes in one [[FilesMsg.SizeComputed]], the entries move one by one; more are merged back. */
  val MaxMoves = 8

  /** The columns of the list: the name, the size, its percentage and a bar in the rest of the width. */
  private val Columns: Vector[Column] = Vector(
    Column("Name", ColumnWidth.Flex(3)),
    Column("Size", ColumnWidth.Fixed(10), Align.Right),
    Column("%", ColumnWidth.Fixed(4), Align.Right),
    Column("", ColumnWidth.Flex(2))
  )

  /** The start directory for the `--path` value `path`, resolved against `cwd`. If `path` is not a directory, the start
    * is `cwd`, with a note why.
    */
  def startDir(path: Option[String], cwd: os.Path): (os.Path, Option[Note]) =
    path.map(resolve(_, cwd)) match
      case None              => (cwd, None)
      case Some(Right(dir))  => (dir, None)
      case Some(Left(error)) =>
        (
          cwd,
          Some(
            Note(StatusLevel.Error, s"--path: $error", Some(NoteDetail.Cut("Showing the current directory instead")))
          )
        )

  private def resolve(path: String, cwd: os.Path): Either[String, os.Path] =
    try
      val dir = os.Path(path, cwd)
      if os.isDir(dir) then Right(dir)
      else if os.exists(dir, followLinks = false) then Left(s"not a directory: $dir")
      else Left(s"no such directory: $dir")
    catch case NonFatal(_) => Left(s"invalid path: $path")
