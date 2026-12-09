// Created by Claude Code
// Checked by Florian Mantz
package owl.processes

import owl.app.{Binding, Cmd, FeatureId, FeatureModule, FeatureMsg, JobContext, JobFailed, MenuRow, UiContext, Update}
import owl.app.WallClock
import owl.sys.Posix
import owl.ui.{Key, Rect, ScreenBuffer, Span, StatusLevel, Theme}
import owl.ui.widgets.{ConfirmDialog, ListCursor, Spinner, StatusLine, StatusView, TextInput}
import owl.util.Units

/** Feature 3, the process monitor (spec §4): a meter per CPU core and for memory and swap, and the processes, by
  * default the busiest first, with a detail view of the command line and the threads, and SIGTERM and SIGKILL after a
  * confirmation.
  *
  * A snapshot of `src` is taken on the first tick the feature is shown, again a tick later so the CPU figures have a
  * delta, and then every [[ProcFeature.RefreshTicks]] ticks while it is shown; the previous snapshot stays in the state
  * for the deltas. Shown again after it was hidden, the feature starts over with a new baseline. `uid` is the user of
  * the own-process filter, `selfPid` the process id of owl itself, `kill(pid, signal, same)` sends a signal if `same()`
  * still holds once the process is pinned (see [[owl.sys.Posix.kill]]), and `pageSize` is the size of a memory page in
  * bytes. All IO runs in jobs.
  */
final class ProcFeature(
    src: ProcSource,
    uid: Int,
    selfPid: Int,
    kill: (Int, Int, () => Boolean) => Either[String, Unit],
    pageSize: Long = 4096L
) extends FeatureModule[ProcState]:
  import ProcFeature.*

  val id: FeatureId = FeatureId.Processes

  /** Nothing is read before the feature is first shown. */
  def init: Update[ProcState] = (ProcState(uid), Nil)

  def context(s: ProcState): UiContext =
    if s.confirm.isDefined then UiContext.Dialog
    else if s.searchField.isDefined then UiContext.TextField
    else if s.detail.isDefined then UiContext.Detail
    else UiContext.List

  def bindings(s: ProcState): List[Binding[ProcState]] = context(s) match
    case UiContext.Dialog    => dialogBindings
    case UiContext.TextField => searchBindings
    case UiContext.Detail    => detailBindings(s)
    case UiContext.List      => listBindings(s)

  /** Keys without a binding edit the open search field, and the list follows each change. */
  override def onKey(s: ProcState, k: Key): Update[ProcState] =
    (s.searchField.fold(s)(f => s.searching(f.handle(k))), Nil)

  def onMsg(s: ProcState, m: FeatureMsg): Update[ProcState] = m match
    case ProcMsg.SnapshotTaken(listing) => (s.withSnapshot(listing, pageSize), Nil)
    case ProcMsg.SnapshotFailed(error)  => (s.copy(loading = false, error = Some(error)), Nil)
    case ProcMsg.ThreadsLoaded(pid, result) if s.detail.exists(_.pid == pid) =>
      loadShownThreads(s.copy(detail = s.detail.map(d => fitThreads(s, d.withThreads(result)))))
    case ProcMsg.Signalled(request, Right(())) =>
      refresh(
        s.copy(note = Some(ProcNote(StatusLevel.Ok, s"Sent ${request.signalName} to ${request.pid} (${request.name})")))
      )
    case ProcMsg.Signalled(request, Left(error)) =>
      (s.copy(note = Some(ProcNote(StatusLevel.Error, s"kill ${request.pid}: $error"))), Nil)
    case JobFailed(SnapshotJob, message) => (s.copy(loading = false, error = Some(message)), Nil)
    case JobFailed(ThreadsJob, message)  =>
      (s.copy(detail = s.detail.map(d => d.withThreads(Left(message)))), Nil)
    case JobFailed(_, message) => (s.copy(note = Some(ProcNote(StatusLevel.Error, message))), Nil)
    case _                     => (s, Nil)

  /** While the feature is shown: a snapshot on the first tick (or the first after it was hidden, as a new baseline,
    * since the last one is too old for the deltas), on the next one if there is no delta yet, and then every
    * [[RefreshTicks]] ticks, unless one is still running; and the shown threads of the detail view on every tick,
    * unless they are still being read.
    */
  override def onTick(s: ProcState, now: WallClock, active: Boolean): Update[ProcState] =
    val ticked = s.copy(tick = s.tick + 1, wasActive = active)
    if !active then (ticked, Nil)
    else
      val shown = if s.wasActive then ticked else ticked.copy(previous = None, stale = true)
      val due = !s.wasActive || s.previous.isEmpty || s.sinceRefresh + 1 >= RefreshTicks
      val (next, snap) =
        if due && !s.loading then refresh(shown)
        else (shown.copy(sinceRefresh = s.sinceRefresh + 1), Nil)
      next.detail match
        case Some(d) if !d.threadsLoading =>
          (next.copy(detail = Some(d.copy(threadsLoading = true))), snap :+ loadThreads(next, d))
        case _ => (next, snap)

  override def onResize(s: ProcState, area: Rect): ProcState =
    val resized = s.copy(area = area).withCursor(s.cursor)
    resized.copy(detail = resized.detail.map(fitThreads(resized, _)))

  /** The list view or the detail view, and the signal confirmation over it while it is open. */
  def render(s: ProcState, buf: ScreenBuffer, area: Rect): Unit =
    val shown = if area == s.area then s else s.copy(area = area)
    shown.detail match
      case Some(d) => ProcView.drawDetail(buf, area, shown, d)
      case None    => ProcView.drawList(buf, shown)
    s.confirm.foreach(_.dialog.draw(buf, area))

  /** The filter and the order, the search, the number of processes, a warning while a snapshot hangs, the latest note
    * and a snapshot error.
    */
  def status(s: ProcState): StatusView =
    val lines = Vector.newBuilder[StatusLine]
    lines += StatusLine.of(Span(s"Filter: ${if s.ownOnly then "own" else "all"} · Sort: ${s.sort.label} ↓"))
    if s.search.nonEmpty || s.searchField.isDefined then lines += StatusLine.of(Span(s"Search: ${s.search}"))
    lines += StatusLine.of(Span(countText(s)))
    if s.loading && s.sinceRefresh >= StuckTicks then
      val age = if s.snapshot.isEmpty then "" else s", the list is ${s.sinceRefresh} s old"
      lines += StatusLine.of(Span(s"! /proc is not answering$age", Theme.status(StatusLevel.Warn)))
    for n <- s.note do
      val symbol = if n.level.symbol.isEmpty then "" else n.level.symbol + " "
      lines += StatusLine.of(Span(symbol + n.text, Theme.status(n.level)))
    for e <- s.error do lines += StatusLine.of(Span(s"✗ $e", Theme.status(StatusLevel.Error)))
    StatusView(lines.result())

  def help: Seq[(String, String)] =
    val sample = ProcState(uid)
    Binding.helpRows(listBindings(sample) ++ searchBindings ++ detailBindings(sample) ++ dialogBindings)

  private def listBindings(s: ProcState): List[Binding[ProcState]] =
    val some = s.selected.isDefined
    List(
      Binding[ProcState](
        List(Key.Ch('f')),
        "f",
        if s.ownOnly then "All" else "Own",
        "",
        "Show only my own processes, or all again"
      )(s => (s.copy(ownOnly = !s.ownOnly).relisted, Nil)),
      Binding[ProcState](List(Key.Ch('/')), "/", "Search", "Find", "Search the names and command lines")(s =>
        (s.copy(searchField = Some(TextInput.of(s.search))).relisted, Nil)
      ),
      Binding[ProcState](
        List(Key.Esc),
        "Esc",
        "Clear",
        "",
        "Clear the search and show all processes again",
        enabled = s.search.nonEmpty
      )(s => (s.copy(search = "").relisted, Nil)),
      Binding[ProcState](List(Key.Ch('c')), "c", "Sort CPU", "CPU", "Sort by CPU%, the busiest first")(s =>
        (s.sortedBy(SortKey.Cpu), Nil)
      ),
      Binding[ProcState](List(Key.Ch('m')), "m", "Sort Mem", "Mem", "Sort by memory (RSS), the largest first")(s =>
        (s.sortedBy(SortKey.Mem), Nil)
      ),
      Binding[ProcState](
        List(Key.Enter),
        "Enter",
        "Detail",
        "Info",
        "Show the command line and the threads of the selected process",
        enabled = some
      )(openDetail)
    ) ++ killBindings(some) ++ Binding.navigation(move)

  /** `[k] TERM` and `[K] KILL`, for the selected process or the one of the detail view. */
  private def killBindings(enabled: Boolean): List[Binding[ProcState]] = List(
    Binding[ProcState](
      List(Key.Ch('k')),
      "k",
      "TERM",
      "",
      "Send SIGTERM to the process, after a confirmation",
      enabled = enabled
    )(askKill(SigTerm)),
    Binding[ProcState](
      List(Key.Ch('K')),
      "K",
      "KILL",
      "",
      "Send SIGKILL to the process, after a confirmation",
      enabled = enabled
    )(askKill(SigKill))
  )

  private val searchBindings: List[Binding[ProcState]] = List(
    Binding[ProcState](List(Key.Enter), "Enter", "Apply", "", "Search: keep the search and close the field")(s =>
      (s.copy(searchField = None).relisted, Nil)
    ),
    Binding[ProcState](List(Key.Esc), "Esc", "Cancel", "", "Search: clear the search and close the field")(s =>
      (s.copy(searchField = None, search = "").relisted, Nil)
    ),
    Binding[ProcState](List(Key.Left), "←→", "Cursor", "", "Search: move the cursor in the field")(edit(Key.Left)),
    Binding[ProcState](List(Key.Right), "←→", "Cursor", "", "Search: move the cursor in the field")(edit(Key.Right))
  )

  /** The keys of the detail view; `[k]` and `[K]` only while the threads job finds the process, `[` and `]` only while
    * the command line is too long for its lines.
    */
  private def detailBindings(s: ProcState): List[Binding[ProcState]] =
    def nav(key: Key, keyLabel: String, label: String, short: String) =
      Binding[ProcState](List(key), keyLabel, label, short, "Detail: scroll the threads", MenuRow.Global)(
        moveThreads(key)
      )
    def page(key: Key, pages: Int) =
      Binding[ProcState](
        List(key),
        "[/]",
        "Command",
        "Cmd",
        "Detail: scroll the command line up or down by a page, if it is too long",
        enabled = s.detail.exists(ProcView.maxCommandScroll(_, s.area) > 0)
      )(scrollCommand(pages))
    List(
      Binding[ProcState](List(Key.Esc), "Esc", "Back", "", "Detail: back to the list")(s =>
        (s.copy(detail = None), List(Cmd.Cancel(ThreadsJob)))
      )
    ) ++ killBindings(!s.detail.exists(_.error.isDefined)) ++ List(
      nav(Key.Up, "↑↓", "Move", ""),
      nav(Key.Down, "↑↓", "Move", ""),
      nav(Key.PageUp, "PgUp/PgDn", "Page", "Pg"),
      nav(Key.PageDown, "PgUp/PgDn", "Page", "Pg"),
      nav(Key.Home, "Home/End", "Ends", "End"),
      nav(Key.End, "Home/End", "Ends", "End"),
      page(Key.Ch('['), -1),
      page(Key.Ch(']'), 1)
    )

  private val dialogBindings: List[Binding[ProcState]] = List(
    Binding[ProcState](List(Key.Ch('o')), "o", "OK", "", "Signal confirmation: send the signal")(sendSignal),
    Binding[ProcState](List(Key.Ch('c'), Key.Esc), "c", "Cancel", "", "Signal confirmation: send nothing")(s =>
      (s.copy(confirm = None), Nil)
    )
  )

  /** Starts a snapshot job, unless one runs already. */
  private def refresh(s: ProcState): Update[ProcState] =
    if s.loading then (s, Nil)
    else
      val job = snapshotJob(src, s.baseline, pageSize, s.sort, s.searchActive)
      (s.copy(loading = true, sinceRefresh = 0), List(Cmd.Start(SnapshotJob, job)))

  /** A job reading the rows of the thread table on screen and a screenful on either side, so scrolling a little needs
    * no read of its own.
    */
  private def loadThreads(s: ProcState, d: Detail): Cmd =
    val height = ProcView.threadsBodyHeight(s, d, s.area)
    Cmd.Start(ThreadsJob, threadsJob(src, d.pid, (d.cursor.offset - height).max(0), 3 * height))

  /** Reads the threads now if the rows on screen aren't loaded, unless a read is running; its end checks this again. */
  private def loadShownThreads(s: ProcState): Update[ProcState] = s.detail match
    case Some(d) if !d.threadsLoading && d.error.isEmpty && !d.threadsCover(ProcView.threadsBodyHeight(s, d, s.area)) =>
      (s.copy(detail = Some(d.copy(threadsLoading = true))), List(loadThreads(s, d)))
    case _ => (s, Nil)

  private def move(s: ProcState, k: Key): Update[ProcState] =
    (s.copy(follow = true).withCursor(step(s.cursor, k, s.rows.size, ProcView.bodyHeight(s))), Nil)

  private def moveThreads(k: Key)(s: ProcState): Update[ProcState] =
    val moved = s.detail.map: d =>
      val height = ProcView.threadsBodyHeight(s, d, s.area)
      fitThreads(s, d.copy(cursor = step(d.cursor, k, d.threadCount, height)))
    loadShownThreads(s.copy(detail = moved))

  /** Scrolls the command line of the detail view by `pages` pages, within its lines. */
  private def scrollCommand(pages: Int)(s: ProcState): Update[ProcState] =
    val moved = s.detail.map: d =>
      val max = ProcView.maxCommandScroll(d, s.area)
      val page = ProcView.commandLines(d, s.area.w, s.area.h)._2
      d.copy(commandScroll = (d.commandScroll.min(max) + pages * page).max(0).min(max))
    (s.copy(detail = moved), Nil)

  private def fitThreads(s: ProcState, d: Detail): Detail =
    d.copy(cursor = ProcView.fitThreads(s, d, d.cursor, s.area))

  private def edit(k: Key)(s: ProcState): Update[ProcState] = onKey(s, k)

  private def openDetail(s: ProcState): Update[ProcState] =
    s.selected match
      case Some(r) =>
        val detail = Detail(r.pid, r.name, r.command, r.startTime, threadsLoading = true)
        (s.copy(detail = Some(detail), follow = true), List(loadThreads(s, detail)))
      case None => (s, Nil)

  /** Opens the confirmation of `signal` for the process of the detail view, or else the selected one. SIGKILL to owl
    * itself is refused with a note, as nothing could restore the terminal after it; SIGTERM ends owl like a quit.
    */
  private def askKill(signal: Int)(s: ProcState): Update[ProcState] =
    val target = s.detail
      .map(d => KillRequest(d.pid, d.startTime, d.name, signal))
      .orElse(s.selected.map(r => KillRequest(r.pid, r.startTime, r.name, signal)))
    target match
      case Some(request) if request.pid == selfPid && signal == SigKill =>
        (s.copy(note = Some(ProcNote(StatusLevel.Warn, SelfKillNote)), follow = true), Nil)
      case Some(request) =>
        val dialog = ConfirmDialog(request.prompt, destructive = true)
        (s.copy(confirm = Some(KillConfirm(request, dialog)), follow = true), Nil)
      case None => (s, Nil)

  private def sendSignal(s: ProcState): Update[ProcState] =
    s.confirm match
      case Some(KillConfirm(request, _)) =>
        (s.copy(confirm = None, note = None), List(Cmd.Start(KillJob, killJob(src, kill, request))))
      case None => (s, Nil)

  private def countText(s: ProcState): String =
    if s.snapshot.isEmpty then s"${Spinner.frame(s.tick)} Reading /proc…"
    else
      val shown = Units.grouped(s.rows.size.toLong)
      if s.rows.size == s.all.size then s"Processes: $shown"
      else s"Processes: $shown of ${Units.grouped(s.all.size.toLong)}"

object ProcFeature:
  /** The job keys. */
  val SnapshotJob = "snapshot"
  val ThreadsJob = "threads"
  val KillJob = "kill"

  /** The ticks, about a second each, between two snapshots. */
  val RefreshTicks = 2

  /** The ticks a snapshot job may run before the status area warns that the list is getting old. */
  val StuckTicks = 10

  /** The note of `[K]` on owl itself. */
  val SelfKillNote = "Not sent: this is owl itself – use [q] to quit"

  /** The signals of `[k]` and `[K]`. */
  val SigTerm: Int = Posix.SIGTERM
  val SigKill: Int = Posix.SIGKILL

  /** `SIGTERM`, `SIGKILL` or `signal 1`. */
  def signalName(signal: Int): String =
    if signal == SigTerm then "SIGTERM" else if signal == SigKill then "SIGKILL" else s"signal $signal"

  /** Takes a snapshot of `src` and reports it as a [[ProcMsg]]. The rows against `before` are built and sorted by `key`
    * here, once per sample and off the UI thread; see [[ProcCalc.listing]] for the other parameters.
    */
  def snapshotJob(
      src: ProcSource,
      before: Option[Snapshot],
      pageSize: Long,
      key: SortKey,
      withSearchText: Boolean
  ): JobContext => Unit = ctx =>
    val taken = src.snapshot().map(ProcCalc.listing(before, _, pageSize, key, withSearchText))
    ctx.emit(taken.fold(ProcMsg.SnapshotFailed(_), ProcMsg.SnapshotTaken(_)))

  /** Reads `count` threads of `pid` from the `first` from `src`. */
  def threadsJob(src: ProcSource, pid: Int, first: Int, count: Int): JobContext => Unit = ctx =>
    ctx.emit(ProcMsg.ThreadsLoaded(pid, src.threads(pid, first, count)))

  /** Sends the signal of `request` with `kill`, unless `src` shows that the process has ended since it was listed: its
    * pid is gone or now belongs to a process that started at another time. `kill` runs that check once it has pinned
    * the process, so a pid reused after the check can't get the signal.
    */
  def killJob(
      src: ProcSource,
      kill: (Int, Int, () => Boolean) => Either[String, Unit],
      request: KillRequest
  ): JobContext => Unit =
    ctx =>
      val same = () => src.startTime(request.pid).contains(request.startTime)
      ctx.emit(ProcMsg.Signalled(request, kill(request.pid, request.signal, same)))

  /** `c` moved by the navigation key `k` in a list of `size` items with a view of `height` rows. */
  private def step(c: ListCursor, k: Key, size: Int, height: Int): ListCursor = k match
    case Key.Up       => c.up
    case Key.Down     => c.down(size)
    case Key.PageUp   => c.pageUp(height)
    case Key.PageDown => c.pageDown(height, size)
    case Key.Home     => c.home
    case _            => c.end(size)
