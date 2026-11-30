// Created by Claude Code
// Checked by Florian Mantz
package owl.files

import owl.ui.StatusLevel
import owl.ui.widgets.{ConfirmDialog, ListCursor}

/** The details of a [[Note]]. */
enum NoteDetail:
  /** Cut to the width of the status area. */
  case Cut(text: String)

  /** Wrapped to several rows, since all of it matters, e.g. a full path. */
  case Wrapped(text: String)

  def text: String

/** A message in the status area: one line of `level` and optional details below it. */
final case class Note(level: StatusLevel, text: String, detail: Option[NoteDetail] = None):
  /** True if the details may need several rows. */
  def wraps: Boolean = detail.exists:
    case NoteDetail.Wrapped(_) => true
    case NoteDetail.Cut(_)     => false

/** The open delete confirmation for `entry`. */
final case class DeleteConfirm(entry: Entry, dialog: ConfirmDialog)

/** A delete in progress: `handled` of the `total` entries are done (deleted or failed); `total` is 0 if unknown. */
final case class Deleting(entry: Entry, handled: Int, total: Long)

/** The session's delete script. */
enum ScriptFile:
  /** No `d` has created it yet. */
  case NotWritten

  /** The script `file`, the `paths` whose `rm` commands are in it (kept across navigation, so they stay marked in the
    * list), and the `commented` paths that got only a comment.
    */
  case Intact(file: os.Path, paths: Set[os.Path], commented: Set[os.Path] = Set.empty)

  /** The script `file`, with the `paths` as above, in which a write left a cut-off line: nothing may be appended. */
  case Damaged(file: os.Path, paths: Set[os.Path])

/** Where the lines of an entry go. */
enum ScriptTarget:
  /** A script yet to be created. */
  case New

  /** The script `file`. */
  case Existing(file: os.Path)

  /** The script `file`, which holds a comment for the entry already. */
  case AlreadyCommented(file: os.Path)

  /** The script, if it exists. */
  def script: Option[os.Path] = this match
    case New                    => None
    case Existing(file)         => Some(file)
    case AlreadyCommented(file) => Some(file)

/** The state of the session's delete script: the `file`, and `adding`, the path whose `d` is being handled in a job. */
final case class ScriptState(file: ScriptFile = ScriptFile.NotWritten, adding: Option[os.Path] = None):
  /** The paths whose `rm` commands are in the script. */
  def paths: Set[os.Path] = file match
    case ScriptFile.NotWritten       => Set.empty
    case ScriptFile.Intact(_, ps, _) => ps
    case ScriptFile.Damaged(_, ps)   => ps

  /** True if the `rm` command for `path` is in the script, so the entry is marked and not added again. */
  def contains(path: os.Path): Boolean = paths.contains(path)

  /** The state once `script` got the `rm` command for `path`. A damaged script stays that way. */
  def added(script: os.Path, path: os.Path): ScriptState = file match
    case ScriptFile.NotWritten               => ScriptState(ScriptFile.Intact(script, Set(path)))
    case ScriptFile.Intact(_, ps, commented) => ScriptState(ScriptFile.Intact(script, ps + path, commented - path))
    case damaged: ScriptFile.Damaged         => ScriptState(damaged)

  /** The state once `script` got only a comment for `path`. A damaged script stays that way. */
  def skipped(script: os.Path, path: os.Path): ScriptState = file match
    case ScriptFile.NotWritten               => ScriptState(ScriptFile.Intact(script, Set.empty, Set(path)))
    case ScriptFile.Intact(_, ps, commented) => ScriptState(ScriptFile.Intact(script, ps, commented + path))
    case damaged: ScriptFile.Damaged         => ScriptState(damaged)

  /** The state once a write left a cut-off line in `script`. */
  def markedDamaged(script: os.Path): ScriptState = ScriptState(ScriptFile.Damaged(script, paths))

/** The state of the Files feature.
  *
  * `dir` is the directory shown and `entries` its entries in display order, largest first. `sizes` caches the recursive
  * sizes of directories across navigation, up to [[FilesFeature.MaxCachedSizes]] besides those of `dir`, and `cursors`
  * holds the cursor of each directory visited. `pending` holds the directories of `dir` that the running size job has
  * not sized yet, out of the `sizing` it started with, and `counted` the one it is walking with the entries it counted
  * there so far. `loading` is the directory being listed: `dir` itself for a rescan, or the directory to show next;
  * `read` is the number of its entries the listing has read so far. `tick` counts the clock ticks for the spinner and
  * `viewHeight` is the number of list rows on screen. `dirId` is the directory the listing of `dir` opened and
  * `loadingId` the one `loading` is expected to be, if known, so that listing it again can't follow a symlink swapped
  * in for it (see [[FileSource.list]]). `totals` are the totals of `entries` with `sizes`, kept up to date when either
  * changes (see [[listing]]) so that drawing does not sum them up. `own` is what `dir` adds itself to the stats of its
  * entries (see [[FileSource.ownStats]]), so that its own stats go into the cache once all its entries are sized.
  * `script` is the session's delete script.
  */
final case class FilesState(
    dir: os.Path,
    entries: Vector[Entry] = Vector.empty,
    sizes: Map[os.Path, DirStats] = Map.empty,
    cursors: Map[os.Path, ListCursor] = Map.empty,
    pending: Set[os.Path] = Set.empty,
    sizing: Int = 0,
    counted: Option[(os.Path, Long)] = None,
    confirm: Option[DeleteConfirm] = None,
    note: Option[Note] = None,
    deleting: Option[Deleting] = None,
    loading: Option[os.Path] = None,
    read: Int = 0,
    freeSpace: Option[Long] = None,
    tick: Int = 0,
    viewHeight: Int = FilesState.DefaultViewHeight,
    totals: Totals = Totals(0L, 0L),
    own: Option[DirStats] = None,
    script: ScriptState = ScriptState(),
    dirId: Option[FileId] = None,
    loadingId: Option[FileId] = None
):
  /** True below the root, where the list starts with `..`. */
  def hasParent: Boolean = dir.segmentCount > 0

  /** The number of list rows: `..` and the entries. */
  def rowCount: Int = entries.size + parentRows

  /** Row `i` of the list: `..` first below the root, then the entries, marked if they are in the delete script. */
  def row(i: Int): Row =
    if i < parentRows then FilesLogic.ParentRow
    else
      val e = entries(i - parentRows)
      FilesLogic.row(e, sizes, totals.bytes, scripted = script.contains(e.path))

  /** The state with `entries` and the size cache `sizes`, and their totals. */
  def listing(entries: Vector[Entry], sizes: Map[os.Path, DirStats]): FilesState =
    copy(entries = entries, sizes = sizes, totals = FilesLogic.totals(entries, sizes))

  def cursor: ListCursor = cursors.getOrElse(dir, ListCursor())

  /** True if `..` is selected. */
  def onParent: Boolean = hasParent && cursor.selected == 0

  /** The selected entry; None on `..` and in an empty list. */
  def selected: Option[Entry] = entries.lift(cursor.selected - parentRows)

  /** True if the selected entry can be deleted: it is not `..`, it is not a directory whose size is unknown (being
    * sized, dropped by a rescan, or left unsized by a failed size job), so that the confirmation can tell its size and
    * item count, no delete is running, and no other directory is being loaded to replace the list.
    */
  def canDelete: Boolean =
    deleting.isEmpty && loading.forall(_ == dir) && selected.exists(e => !e.isDir || sizes.contains(e.path))

  /** True if the selected entry can go into the delete script: where it could be deleted (see [[canDelete]]), and no
    * other entry is being added.
    */
  def canScript: Boolean = canDelete && script.adding.isEmpty

  /** `c`, fitted to the list and the view, as the cursor of `dir`. */
  def withCursor(c: ListCursor): FilesState = copy(cursors = cursors.updated(dir, c.fit(rowCount, viewHeight)))

  /** The state with the entry at `path` selected, if it is in the list. The names come first, so that the scan does not
    * build the path of every entry.
    */
  def select(path: os.Path): Option[FilesState] =
    val name = path.last
    val i = entries.indexWhere(e => e.name == name && e.path == path)
    Option.when(i >= 0)(selectAt(i))

  /** The state with `e` selected, if it is in the list: found by binary search while `entries` are in the order of
    * [[FilesLogic.sortBySize]] with `sizes`, by a scan otherwise.
    */
  def reselect(e: Entry): Option[FilesState] =
    FilesLogic.indexOf(entries, e, sizes).map(selectAt).orElse(select(e.path))

  /** The state with the directory at `path` selected, if it is in the list, found as in [[reselect]]. */
  def reselectDir(path: os.Path): Option[FilesState] =
    FilesLogic.indexOfDir(entries, path, sizes).map(selectAt).orElse(select(path))

  private def selectAt(i: Int): FilesState = withCursor(cursor.copy(selected = i + parentRows))

  private def parentRows: Int = if hasParent then 1 else 0

object FilesState:
  /** The list height until the first resize tells the real one. */
  val DefaultViewHeight = 10
