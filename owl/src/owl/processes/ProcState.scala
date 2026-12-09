// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import owl.app.FeatureMsg
import owl.ui.{Rect, StatusLevel}
import owl.ui.widgets.{ConfirmDialog, ListCursor, TextInput}

/** The messages of the Processes jobs. */
enum ProcMsg extends FeatureMsg:
  case SnapshotTaken(listing: ProcListing)
  case SnapshotFailed(error: String)

  /** The threads of process `pid`, or why they could not be read. */
  case ThreadsLoaded(pid: Int, threads: Either[String, ThreadPage])

  /** The result of sending the signal of `request`. */
  case Signalled(request: KillRequest, result: Either[String, Unit])

/** A signal to send to process `pid`, named `name`, which started at `startTime` (jiffies after boot). */
final case class KillRequest(pid: Int, startTime: Long, name: String, signal: Int):
  def signalName: String = ProcFeature.signalName(signal)

  /** The question of the confirmation, e.g. `Send SIGTERM to 1234 (nginx)?`. */
  def prompt: String = s"Send $signalName to $pid ($name)?"

/** The open confirmation of `request`. */
final case class KillConfirm(request: KillRequest, dialog: ConfirmDialog)

/** A message in the status area. */
final case class ProcNote(level: StatusLevel, text: String)

/** The detail view of process `pid`: its `name`, `command` and `startTime` as they were when it opened, and its threads
  * once the threads job reported them (`loaded`), or the `error` it reported; `threadsLoading` is true while a threads
  * job runs. The process has `threadCount` threads, of which `threads` holds those from row `threadsFirst`, around the
  * rows on screen. `cursor` scrolls the thread table, and `commandScroll` is the first line of the command line shown
  * while it is too long for its lines.
  */
final case class Detail(
    pid: Int,
    name: String,
    command: String,
    startTime: Long,
    threads: Vector[ThreadInfo] = Vector.empty,
    threadsFirst: Int = 0,
    threadCount: Int = 0,
    loaded: Boolean = false,
    error: Option[String] = None,
    cursor: ListCursor = ListCursor(),
    commandScroll: Int = 0,
    threadsLoading: Boolean = false
):
  /** The detail with the result of a threads job; an error, e.g. because the process ended, clears the threads. */
  def withThreads(result: Either[String, ThreadPage]): Detail = result match
    case Right(page) =>
      copy(
        threads = page.rows,
        threadsFirst = page.first,
        threadCount = page.total,
        loaded = true,
        error = None,
        cursor = cursor.clamp(page.total),
        threadsLoading = false
      )
    case Left(error) =>
      copy(
        threads = Vector.empty,
        threadsFirst = 0,
        threadCount = 0,
        loaded = true,
        error = Some(error),
        cursor = ListCursor(),
        threadsLoading = false
      )

  /** The thread of row `i` of the table, if it is loaded. */
  def threadAt(i: Int): Option[ThreadInfo] = threads.lift(i - threadsFirst)

  /** True if the `height` rows the table shows from `cursor` are loaded. */
  def threadsCover(height: Int): Boolean =
    val shownEnd = (cursor.offset + height).min(threadCount)
    cursor.offset >= threadsFirst && shownEnd <= threadsFirst + threads.size || shownEnd <= cursor.offset

/** The state of the Processes feature.
  *
  * `snapshot` is the latest sample and `previous` the one before, which the CPU figures are deltas against; `all` holds
  * a row for every process of `snapshot`, sorted by `sort`, and `rows` the list as shown: filtered to the processes of
  * `uid` with `ownOnly` and to those matching `search`, in the order of `all`. `cursor` selects in `rows`; with
  * `follow`, set once the user picked a process, the selection follows that process when the list changes.
  * `searchField` is the open search field, `detail` the open detail view and `confirm` the open signal confirmation.
  * `loading` is true while a snapshot job runs; `sinceRefresh` counts the ticks since the last one started, and
  * `wasActive` tells whether the feature was shown at the last tick. `stale` is set when the feature is shown again:
  * `snapshot` was taken before it was hidden, so the next sample is a new baseline, not a delta against it. `area` is
  * the content area, and `tick` counts the ticks for the spinner.
  */
final case class ProcState(
    uid: Int,
    previous: Option[Snapshot] = None,
    snapshot: Option[Snapshot] = None,
    all: Vector[ProcRow] = Vector.empty,
    rows: Vector[ProcRow] = Vector.empty,
    usage: CpuUsage = CpuUsage(0.0, Vector.empty),
    sort: SortKey = SortKey.Cpu,
    ownOnly: Boolean = false,
    search: String = "",
    searchField: Option[TextInput] = None,
    cursor: ListCursor = ListCursor(),
    follow: Boolean = false,
    detail: Option[Detail] = None,
    confirm: Option[KillConfirm] = None,
    note: Option[ProcNote] = None,
    error: Option[String] = None,
    loading: Boolean = false,
    sinceRefresh: Int = 0,
    wasActive: Boolean = false,
    stale: Boolean = false,
    area: Rect = ProcState.DefaultArea,
    tick: Int = 0
):
  def selected: Option[ProcRow] = rows.lift(cursor.selected)

  /** The uid the list is filtered to, if any. */
  def owner: Option[Int] = Option.when(ownOnly)(uid)

  /** The sample the next snapshot's figures are deltas against: none if the last one is `stale`. */
  def baseline: Option[Snapshot] = if stale then None else snapshot

  /** True while the search field is open or a search is set, so the rows will be searched. */
  def searchActive: Boolean = search.nonEmpty || searchField.isDefined

  /** The state with the sample of `taken` as the latest. The job has worked out the rows and the core usage, so this
    * only lists them, unless something changed while it ran: another order sorts the rows once more, and a baseline
    * that went `stale` because the feature was hidden and shown again means working them out again without it.
    * `pageSize` is the size of a memory page in bytes.
    */
  def withSnapshot(taken: ProcListing, pageSize: Long): ProcState =
    val fresh =
      if stale && taken.before.isDefined then
        ProcCalc.listing(None, taken.snapshot, pageSize, sort, withSearchText = false)
      else taken
    copy(
      previous = fresh.before,
      snapshot = Some(fresh.snapshot),
      all = if fresh.sort == sort then fresh.rows else ProcCalc.sort(fresh.rows, sort),
      usage = fresh.usage,
      loading = false,
      error = None,
      stale = false
    ).relisted

  /** The list built again from `all` after a change of the rows, the filter or the search. */
  def relisted: ProcState = listed(ProcCalc.view(all, owner, search))

  /** The state with `shown` as the list. With `follow`, the same process stays selected if it is still listed;
    * otherwise the selection keeps its place, so before the user picked a process it stays on the top row.
    */
  private def listed(shown: Vector[ProcRow]): ProcState =
    val pid = selected.filter(_ => follow).map(_.pid)
    val next = copy(rows = shown)
    val index = pid.map(p => next.rows.indexWhere(_.pid == p)).filter(_ >= 0).getOrElse(cursor.selected)
    next.withCursor(cursor.copy(selected = index))

  /** `c` fitted to the list and the table height. */
  def withCursor(c: ListCursor): ProcState = copy(cursor = c.fit(rows.size, ProcView.bodyHeight(this)))

  /** The state with `key` as the order, of `all` and of the list. */
  def sortedBy(key: SortKey): ProcState = copy(sort = key, all = ProcCalc.sort(all, key)).relisted

  /** The state with `field` as the open search field, whose text is the search. A term that contains the last one only
    * narrows the list, so only the rows shown are searched.
    */
  def searching(field: TextInput): ProcState =
    val next = copy(searchField = Some(field), search = field.value)
    if field.value.toLowerCase.contains(search.toLowerCase) then next.listed(ProcCalc.matching(rows, field.value))
    else next.relisted

object ProcState:
  /** The content area until the first resize tells the real one: that of an 80×24 terminal. */
  val DefaultArea: Rect = Rect(1, 1, 78, 13)
