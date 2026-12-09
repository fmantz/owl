// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import scala.concurrent.duration.*
import scala.util.control.NoStackTrace

import owl.app.{Binding, Cmd, FeatureId, FeatureModule, FeatureMsg, JobContext, JobFailed, MenuRow, UiContext, Update}
import owl.app.WallClock
import owl.net.{PortProber, TrafficSource}
import owl.rest.openapi.{ApiSpec, Endpoint}
import owl.ui.{Key, Rect, Role, ScreenBuffer, Span, StatusLevel, Theme}
import owl.ui.widgets.{
  ConfirmDialog,
  FormDialog,
  FormField,
  LineFit,
  ListCursor,
  Spinner,
  StatusLine,
  StatusView,
  TextArea,
  TextInput
}
import owl.util.Units

/** The messages of the reload, export and send jobs of the REST feature. */
enum RestMsg extends FeatureMsg:
  /** The spec at `url` was fetched again, or why not. */
  case SpecReloaded(url: String, result: Either[String, ApiSpec])

  /** Nothing was written, because something is at `path` already. */
  case ExportExists(spec: ApiSpec, path: os.Path)

  /** `done` of `total` endpoints are written to the export file so far. */
  case ExportProgress(done: Int, total: Int)

  /** The export is at `path`; unless `complete`, it was cut at [[MarkdownExport.MaxDocumentBytes]]. */
  case Exported(path: os.Path, complete: Boolean)
  case ExportFailed(error: String)

  /** The result of sending the request of the editor `key`: the response, or why there is none. */
  case Responded(key: OpKey, result: Either[String, Received])

/** Feature 4, the REST client (spec §5): discovery, browsing, the request editor and the response.
  *
  * The feature searches its target for OpenAPI specs ([[Discovery]]): the target of `--host` (`hostArg`), else
  * localhost. Discovery starts on the first tick the feature is shown, which at startup is the first tick of all if
  * REST is the start feature, and runs again only on `[r]` or a new target from `[h]`. The left pane lists the specs
  * found; `[Enter]` shows the endpoints of one, grouped by tag, and chooses an endpoint for the request editor on the
  * right. `[s]` exports the current spec as Markdown into `cwd` through `exporter`, or stops the running export.
  *
  * The request editor ([[RequestEditor]]) is a list of fields prefilled from the spec; `[Enter]` edits the selected
  * one, `[Ctrl+S]` or `[F9]` sends the request with a timeout of [[SendTimeout]], and the response pane below shows the
  * result; `[o]` gives it the focus to scroll it. All HTTP goes through `http`, the port pre-checks through `prober`,
  * the listening ports of localhost come from `traffic`, and `lookup` resolves host names; all of it runs in jobs.
  */
final class RestFeature(
    http: HttpClient,
    prober: PortProber,
    traffic: TrafficSource,
    hostArg: Option[String] = None,
    cwd: os.Path = os.pwd,
    exporter: ExportTarget = ExportTarget.default,
    lookup: Discovery.Lookup = Discovery.systemLookup
) extends FeatureModule[RestState]:
  import RestFeature.*

  val id: FeatureId = FeatureId.Rest

  /** The target of `--host`, or localhost with the error if it is invalid. Nothing runs before the first tick. */
  def init: Update[RestState] =
    val parsed = hostArg.map(Target.parse)
    val target = parsed.flatMap(_.toOption).getOrElse(Target.default)
    (RestState(target, inputError = parsed.flatMap(_.left.toOption).map(e => s"--host: $e")), Nil)

  def context(s: RestState): UiContext = s.dialog match
    case Some(_: RestDialog.Overwrite) => UiContext.Dialog
    case Some(_)                       => UiContext.TextField
    case None                          =>
      if s.editing.isDefined then UiContext.TextField
      else
        s.focus match
          case RestFocus.Specs | RestFocus.Tree      => UiContext.List
          case RestFocus.Editor | RestFocus.Response => UiContext.Detail

  def bindings(s: RestState): List[Binding[RestState]] = s.dialog match
    case Some(_: RestDialog.Overwrite)    => confirmBindings
    case Some(_: RestDialog.TargetPrompt) => targetBindings
    case Some(_: RestDialog.ExportPrompt) => exportBindings
    case Some(_: RestDialog.HeaderForm)   => headerBindings
    case None                             =>
      s.editing match
        case Some(_: Editing.Field) => fieldBindings
        case Some(_: Editing.Body)  => bodyBindings(s)
        case None                   =>
          s.focus match
            case RestFocus.Specs    => specBindings(s)
            case RestFocus.Tree     => treeBindings(s)
            case RestFocus.Editor   => editorBindings(s)
            case RestFocus.Response => responseBindings(s)

  /** Keys without a binding edit the field of an open prompt or dialog, or the field or the body edited in place. */
  override def onKey(s: RestState, k: Key): Update[RestState] = s.dialog match
    case Some(dialog) =>
      val edited = dialog match
        case RestDialog.TargetPrompt(form)       => RestDialog.TargetPrompt(form.handle(k))
        case RestDialog.ExportPrompt(spec, form) => RestDialog.ExportPrompt(spec, form.handle(k))
        case RestDialog.HeaderForm(index, form)  => RestDialog.HeaderForm(index, form.handle(k))
        case other                               => other
      (s.copy(dialog = Some(edited)), Nil)
    case None =>
      s.editing match
        case Some(Editing.Field(f, input)) =>
          (s.updateCurrent(_.copy(editing = Some(Editing.Field(f, input.handle(k))))), Nil)
        case Some(Editing.Body(area)) =>
          val height = s.editor.fold(1)(ed => RestView.layoutOf(s.area, ed).bodyEditor.h)
          (s.updateCurrent(_.copy(editing = Some(Editing.Body(area.handle(k, height))))), Nil)
        case None => (s, Nil)

  def onMsg(s: RestState, m: FeatureMsg): Update[RestState] = m match
    case DiscoveryMsg.SpecFound(spec) if s.running =>
      val listed = s.withSpecs(s.specs.filterNot(_.url == spec.url) :+ spec)
      val isOpen = s.reloading && s.open.exists(_.url == spec.url)
      (if isOpen then reloaded(listed.copy(reloading = false), spec.url, Right(spec.spec)) else listed, Nil)
    case DiscoveryMsg.DiscoveryProgress(done, total) if s.running => (s.copy(probed = done, probes = total), Nil)
    case DiscoveryMsg.DiscoveryDone(_, error) if s.running        => discoveryOver(s, error)
    case RestMsg.SpecReloaded(url, result) if s.reloading     => (reloaded(s.copy(reloading = false), url, result), Nil)
    case RestMsg.ExportExists(spec, path) if s.dialog.isEmpty =>
      val confirm = ConfirmDialog(s"Overwrite \"${path.last}\"?", destructive = true)
      (s.copy(exporting = None, dialog = Some(RestDialog.Overwrite(spec, path, confirm))), Nil)
    case RestMsg.ExportExists(_, path) =>
      val note = RestNote(StatusLevel.Warn, s"Not exported: \"${path.last}\" exists")
      (s.copy(exporting = None, note = Some(note)), Nil)
    case RestMsg.ExportProgress(done, total) if s.exporting.isDefined => (s.copy(exporting = Some((done, total))), Nil)
    case RestMsg.Exported(path, complete)                             =>
      val note =
        if complete then RestNote(StatusLevel.Ok, "Exported to", Some(path.toString))
        else
          val limit = Units.bytes(MarkdownExport.MaxDocumentBytes)
          RestNote(StatusLevel.Warn, s"Exported, but cut at $limit, to", Some(path.toString))
      (s.copy(exporting = None, note = Some(note)), Nil)
    case RestMsg.ExportFailed(error) =>
      (s.copy(exporting = None, note = Some(RestNote(StatusLevel.Error, error))), Nil)
    case RestMsg.Responded(key, result) if s.sending.exists(_.key == key) => (responded(s, key, result), Nil)
    case JobFailed(Discovery.JobKey, message) if s.running                => discoveryOver(s, Some(message))
    case JobFailed(ReloadJob, message) if s.reloading                     =>
      (s.copy(reloading = false, note = Some(RestNote(StatusLevel.Error, s"Reload failed: $message"))), Nil)
    case JobFailed(ExportJob, message) =>
      (s.copy(exporting = None, note = Some(RestNote(StatusLevel.Error, s"Export failed: $message"))), Nil)
    case JobFailed(SendJob, message) =>
      (s.sending.fold(s)(sd => responded(s, sd.key, Left(message))), Nil)
    case _ => (s, Nil)

  /** Starts discovery on the first tick the feature is shown. */
  override def onTick(s: RestState, now: WallClock, active: Boolean): Update[RestState] =
    val ticked = s.copy(tick = s.tick + 1)
    if active && s.phase == DiscoveryPhase.Waiting then discover(ticked) else (ticked, Nil)

  override def onResize(s: RestState, area: Rect): RestState =
    val resized = s.copy(area = area, editors = s.editors.map((k, ed) => k -> RestView.fitEditor(ed, area)))
    resized.withCursor(s.cursor).withTree(s.tree)

  /** The left pane, the separator, the right pane, and the open dialog over them. */
  def render(s: RestState, buf: ScreenBuffer, area: Rect): Unit =
    val shown = if area == s.area then s else onResize(s, area)
    buf.fill(area, Theme(Role.Normal))
    val (left, sep, right) = RestView.split(area)
    RestView.drawLeft(buf, left, shown)
    for y <- area.y until area.bottom do buf.put(sep, y, "│", Theme(Role.Border))
    RestView.drawRight(buf, right, shown)
    s.dialog.foreach:
      case RestDialog.TargetPrompt(form)    => form.draw(buf, area)
      case RestDialog.ExportPrompt(_, form) => form.draw(buf, area)
      case RestDialog.Overwrite(_, _, c)    => c.draw(buf, area)
      case RestDialog.HeaderForm(_, form)   => form.draw(buf, area)

  /** The target, the state of discovery with the number of specs found or why there is none, a reload, a request or an
    * export on its way, the latest note, the error of `--host`, and the progress of a running discovery.
    */
  def status(s: RestState): StatusView =
    val lines = Vector.newBuilder[StatusLine]
    // a wrapped path may take the rows of the discovery, and then of the target
    def summary(span: Span, priority: Int) =
      StatusLine(Vector(span), LineFit.Cut(Option.when(s.note.exists(_.path.isDefined))(priority)))
    lines += summary(Span(s"Target: ${s.target.show}"), 2)
    val found = s"${Units.grouped(s.specs.size.toLong)} ${if s.specs.size == 1 then "spec" else "specs"} found"
    s.phase match
      case DiscoveryPhase.Waiting                  => lines += summary(Span("Discovery: starting…"), 1)
      case DiscoveryPhase.Running                  => lines += summary(Span(s"Discovery: running · $found"), 1)
      case DiscoveryPhase.Done if s.specs.nonEmpty =>
        lines += summary(Span(s"✓ Discovery: done · $found", Role.StatusOk), 1)
      case DiscoveryPhase.Done =>
        lines += summary(Span(s"✗ No OpenAPI spec found on ${s.target.show}", Role.StatusError), 1)
        for e <- s.discoveryError do lines += summary(Span(e), 0)
    if s.reloading then lines += StatusLine.of(Span(s"${Spinner.frame(s.tick)} Reloading the spec…"))
    for sd <- s.sending do
      lines += StatusLine.of(Span(s"${Spinner.frame(s.tick)} Sending… ${sd.request.method} ${sd.request.url}"))
    for (done, total) <- s.exporting do
      val endpoints = s"${Units.grouped(done.toLong)} of ${Units.grouped(total.toLong)} endpoints"
      lines += StatusLine.of(Span(s"${Spinner.frame(s.tick)} Exporting… $endpoints"))
    for n <- s.note do
      val symbol = if n.level.symbol.isEmpty then "" else n.level.symbol + " "
      lines += StatusLine.of(Span(symbol + n.text, Theme.status(n.level)))
      for path <- n.path do lines += StatusLine(Vector(Span(path)), LineFit.Wrap)
    for e <- s.inputError do lines += StatusLine.of(Span(s"✗ $e", Role.StatusError))
    StatusView(lines.result(), Option.when(s.running)((s.probed.toLong, s.probes.toLong, "Discovery")))

  def help: Seq[(String, String)] =
    val sample = RestState(Target.default)
    Binding.helpRows(
      specBindings(sample) ++ treeBindings(sample) ++ editorBindings(sample) ++ fieldBindings ++ bodyBindings(sample) ++
        headerBindings ++ responseBindings(sample) ++ targetBindings ++ exportBindings ++ confirmBindings
    )

  private def action(key: Char, label: String, short: String, help: String, enabled: Boolean = true)(
      run: RestState => Update[RestState]
  ) = Binding[RestState](List(Key.Ch(key)), key.toString, label, short, help, enabled = enabled)(run)

  /** `[r] Refresh`, `[h] Host` and `[s] Export` or, while an export runs, `[s] Stop`: the actions of every view. */
  private def common(s: RestState): List[Binding[RestState]] = List(
    action('r', "Refresh", "Ref", "Search the target for specs again and reload the open spec")(refresh),
    action('h', "Host", "", "Change the target: a host, host:port or the URL of a spec")(askTarget),
    action(
      's',
      if s.exporting.isDefined then "Stop" else "Export",
      if s.exporting.isDefined then "" else "Exp",
      "Export the endpoints of the spec as Markdown, or stop the running export",
      enabled = s.exporting.isDefined || s.current.isDefined
    )(toggleExport)
  )

  private def specBindings(s: RestState): List[Binding[RestState]] =
    Binding[RestState](
      List(Key.Enter),
      "Enter",
      "Select",
      "Sel",
      "Show the endpoints of the selected spec",
      enabled = s.specs.nonEmpty
    )(openSpec) :: common(s) ++ Binding.navigation(moveSpecs)

  private def treeBindings(s: RestState): List[Binding[RestState]] =
    List(
      Binding[RestState](
        List(Key.Enter),
        "Enter",
        "Select",
        "Sel",
        "Choose the selected endpoint for the request editor",
        enabled = s.selectedOp.isDefined
      )(chooseEndpoint),
      sendBinding(s),
      Binding[RestState](List(Key.Esc), "Esc", "Back", "", "Go back to the list of specs")(closeSpec)
    ) ++ common(s) ++ Binding.navigation(moveTree)

  /** `[Ctrl+S/F9] Send`; disabled while a request is on its way, as curl can't be stopped before it ends. */
  private def sendBinding(s: RestState): Binding[RestState] =
    Binding[RestState](
      List(Key.Ctrl('s'), Key.F(9)),
      "Ctrl+S/F9",
      "Send",
      "",
      "Send the request of the editor",
      enabled = s.editor.isDefined && s.sending.isEmpty
    )(send)

  private def editorBindings(s: RestState): List[Binding[RestState]] =
    val selected = s.editor.flatMap(_.selected)
    val onHeader = selected.exists(_.isInstanceOf[EditorField.Header])
    val onUnresolved = selected.exists(_.isInstanceOf[EditorField.Unresolved])
    List(
      Binding[RestState](
        List(Key.Enter),
        "Enter",
        "Edit",
        "",
        "Editor: edit the selected field; on Auth, change the kind",
        enabled = !onUnresolved
      )(editField),
      sendBinding(s),
      action('a', "Add header", "Add", "Editor: add a header")(askHeader),
      action('x', "Remove header", "Rm", "Editor: remove the selected header", enabled = onHeader)(removeHeader),
      action('t', "Auth", "", "Editor: change the auth: none, Bearer token or Basic")(s =>
        (s.updateCurrent(_.cycleAuth), Nil)
      ),
      action('o', "Response", "Resp", "Editor: go to the response, to scroll it")(s =>
        (s.copy(focus = RestFocus.Response), Nil)
      ),
      Binding[RestState](List(Key.Esc), "Esc", "Back", "", "Go back to the endpoint tree")(s =>
        (s.copy(focus = RestFocus.Tree), Nil)
      )
    ) ++ common(s) ++ Binding.navigation(moveFields)

  private def responseBindings(s: RestState): List[Binding[RestState]] =
    val received = s.editor.exists(_.response.received.isDefined)
    def scroll(key: Key, keyLabel: String, label: String, short: String, help: String) =
      Binding[RestState](List(key), keyLabel, label, short, s"Response: $help", MenuRow.Global)(scrollResponse(key))
    val back: RestState => Update[RestState] = s => (s.copy(focus = RestFocus.Editor), Nil)
    List(
      action('o', "Editor", "Edit", "Response: go back to the request editor")(back),
      action('v', "Headers", "Hdr", "Response: show or hide the headers", enabled = received)(s =>
        (s.updateCurrent(e => e.copy(response = e.response.copy(headersOpen = !e.response.headersOpen))), Nil)
      ),
      sendBinding(s),
      Binding[RestState](List(Key.Esc), "Esc", "Back", "", "Response: go back to the request editor")(back)
    ) ++ common(s) ++ List(
      scroll(Key.Up, "↑↓", "Scroll", "Scrl", "scroll by a line"),
      scroll(Key.Down, "↑↓", "Scroll", "Scrl", "scroll by a line"),
      scroll(Key.PageUp, "PgUp/PgDn", "Page", "Pg", "scroll by a page"),
      scroll(Key.PageDown, "PgUp/PgDn", "Page", "Pg", "scroll by a page"),
      scroll(Key.Home, "Home/End", "Ends", "End", "go to the start or the end"),
      scroll(Key.End, "Home/End", "Ends", "End", "go to the start or the end")
    )

  /** The keys of a field edited in place: Enter keeps the new value, Esc the old one. */
  private val fieldBindings: List[Binding[RestState]] =
    promptBindings("Field", "keep the new value", cancel = s => (s.updateCurrent(_.copy(editing = None)), Nil))(
      applyField
    )

  /** The keys of the body edited in place: Ctrl+S/F9 keep the text and send, Ctrl+D keeps it, Esc drops the changes;
    * the other keys, Tab included, edit the text.
    */
  private def bodyBindings(s: RestState): List[Binding[RestState]] =
    def key(k: Key, keyLabel: String, label: String, help: String, row: MenuRow = MenuRow.Global) =
      Binding[RestState](List(k), keyLabel, label, "", s"Body: $help", row)(edit(k))
    List(
      Binding[RestState](
        List(Key.Ctrl('s'), Key.F(9)),
        "Ctrl+S/F9",
        "Send",
        "",
        "Body: keep the text and send the request",
        enabled = s.sending.isEmpty
      )(s => send(finishBody(s)._1)),
      Binding[RestState](List(Key.Ctrl('d')), "Ctrl+D", "Done", "", "Body: stop editing, keeping the text")(finishBody),
      Binding[RestState](List(Key.Esc), "Esc", "Cancel", "", "Body: close without changes")(s =>
        (s.updateCurrent(_.copy(editing = None)), Nil)
      ),
      key(Key.Enter, "Enter", "Newline", "start a new line", MenuRow.Feature),
      key(Key.Left, "←→↑↓", "Cursor", "move the cursor"),
      key(Key.Right, "←→↑↓", "Cursor", "move the cursor"),
      key(Key.Up, "←→↑↓", "Cursor", "move the cursor"),
      key(Key.Down, "←→↑↓", "Cursor", "move the cursor"),
      key(Key.PageUp, "PgUp/PgDn", "Page", "move the cursor by a page"),
      key(Key.PageDown, "PgUp/PgDn", "Page", "move the cursor by a page"),
      key(Key.Home, "Home/End", "Line", "go to the start or the end of the line"),
      key(Key.End, "Home/End", "Line", "go to the start or the end of the line")
    )

  private val headerBindings: List[Binding[RestState]] =
    promptBindings("Header", "add the header or keep the changes")(applyHeader) ++ List(
      Binding[RestState](List(Key.Up, Key.BackTab), "↑↓/Tab", "Field", "", "Header: go to the name or the value")(
        edit(Key.Up)
      ),
      Binding[RestState](List(Key.Down, Key.Tab), "↑↓/Tab", "Field", "", "Header: go to the name or the value")(
        edit(Key.Down)
      )
    )

  /** The keys of a prompt: Enter runs `apply`, Esc runs `cancel` (by default it closes the prompt), ←→ move the cursor;
    * `what` names it in the help.
    */
  private def promptBindings(
      what: String,
      applyHelp: String,
      cancel: RestState => Update[RestState] = s => (s.copy(dialog = None), Nil)
  )(apply: RestState => Update[RestState]): List[Binding[RestState]] = List(
    Binding[RestState](List(Key.Enter), "Enter", "Apply", "", s"$what: $applyHelp")(apply),
    Binding[RestState](List(Key.Esc), "Esc", "Cancel", "", s"$what: close without changes")(cancel),
    Binding[RestState](List(Key.Left), "←→", "Cursor", "", s"$what: move the cursor in the field")(edit(Key.Left)),
    Binding[RestState](List(Key.Right), "←→", "Cursor", "", s"$what: move the cursor in the field")(edit(Key.Right))
  )

  private val targetBindings: List[Binding[RestState]] =
    promptBindings("Target", "check the target and search it for specs")(applyTarget)

  private val exportBindings: List[Binding[RestState]] =
    promptBindings("Export", "write the file into the working directory")(applyExport)

  private val confirmBindings: List[Binding[RestState]] = List(
    Binding[RestState](List(Key.Ch('o')), "o", "OK", "", "Overwrite: replace the file with the export")(overwrite),
    Binding[RestState](List(Key.Ch('c'), Key.Esc), "c", "Cancel", "", "Overwrite: keep the file, export nothing")(s =>
      (s.copy(dialog = None, note = Some(RestNote(StatusLevel.Info, "Export cancelled"))), Nil)
    )
  )

  /** Starts discovery of the target, with an empty list. */
  private def discover(s: RestState): Update[RestState] =
    val started = s.copy(
      phase = DiscoveryPhase.Running,
      specs = Vector.empty,
      cursor = ListCursor(),
      probed = 0,
      probes = 0,
      discoveryError = None
    )
    (started, List(Cmd.Start(Discovery.JobKey, Discovery.discoverJob(s.target, http, prober, traffic, lookup))))

  /** Discovery again, which normally fetches the open spec too: `SpecFound` then replaces it, and only if that does not
    * happen does [[discoveryOver]] fetch it from its URL.
    */
  private def refresh(s: RestState): Update[RestState] =
    val (next, cmds) = discover(s.copy(note = None))
    val cancels = if s.reloading then List(Cmd.Cancel(ReloadJob)) else Nil
    (next.copy(reloading = s.open.isDefined), cancels ++ cmds)

  /** Discovery is over, with `error` if it found nothing. If the open spec is still to be reloaded, discovery did not
    * come across its URL, so it is fetched from there.
    */
  private def discoveryOver(s: RestState, error: Option[String]): Update[RestState] =
    val reload = if s.reloading then s.open.map(o => Cmd.Start(ReloadJob, reloadJob(o.url))).toList else Nil
    (s.copy(phase = DiscoveryPhase.Done, discoveryError = error), reload)

  private def reloadJob(url: String): JobContext => Unit = ctx =>
    ctx.emit(RestMsg.SpecReloaded(url, Discovery.fetchSpec(http, url, ctx)))

  /** The open spec replaced with the `result` of fetching `url` again: the tree keeps its place and the chosen
    * endpoint, if it is still there. A failure keeps the old spec.
    */
  private def reloaded(s: RestState, url: String, result: Either[String, ApiSpec]): RestState =
    (s.open.filter(_.url == url), result) match
      case (Some(o), Right(spec)) =>
        val kept = s.endpoint.flatMap(e => spec.endpoints.find(RestState.sameOp(_, e)))
        val opened = o.copy(title = spec.title, version = spec.version, spec = spec)
        // an editor stays only while its endpoint is the same; a changed one starts again from the new spec. Not `==`:
        // that walks every use of each shared ref in the schemas
        val same = (a: Endpoint, b: Endpoint) => RestState.sameOp(a, b) && a.fingerprint == b.fingerprint
        val editors = s.editors.filter((k, ed) => k.spec != url || spec.endpoints.exists(same(_, ed.endpoint)))
        val inEditor = s.focus == RestFocus.Editor || s.focus == RestFocus.Response
        val next = s.copy(
          open = Some(opened),
          endpoint = kept,
          editors = kept.fold(editors)(withEditor(editors, opened, _, s.area)),
          focus = if kept.isEmpty && inEditor then RestFocus.Tree else s.focus,
          dialog = s.dialog.filter(d => kept.isDefined || !d.isInstanceOf[RestDialog.HeaderForm]),
          note = Some(RestNote(StatusLevel.Ok, "Spec reloaded"))
        )
        val rows = next.treeRows
        next.withTree(next.tree.copy(selected = RestView.snap(rows, next.tree.selected.min(rows.size - 1), -1)))
      case (Some(_), Left(error)) => s.copy(note = Some(RestNote(StatusLevel.Error, s"Reload failed: $error")))
      case _                      => s

  private def openSpec(s: RestState): Update[RestState] =
    s.specs.lift(s.cursor.selected) match
      case Some(spec) =>
        val opened = s.copy(open = Some(spec), endpoint = None, focus = RestFocus.Tree)
        (opened.copy(tree = RestView.firstOp(opened.treeRows, RestView.bodyHeight(s.area))), Nil)
      case None => (s, Nil)

  /** Back to the spec list, with the spec that was open selected if it is listed. */
  private def closeSpec(s: RestState): Update[RestState] =
    val index = s.open.map(o => s.specs.indexWhere(_.url == o.url)).filter(_ >= 0)
    val closed = s.copy(open = None, endpoint = None, focus = RestFocus.Specs, tree = ListCursor(), reloading = false)
    val placed = index.fold(closed)(i => closed.withCursor(closed.cursor.copy(selected = i)))
    (placed, if s.reloading then List(Cmd.Cancel(ReloadJob)) else Nil)

  /** The chosen endpoint in the editor: the editor it had, or a new one. */
  private def chooseEndpoint(s: RestState): Update[RestState] =
    (s.open, s.selectedOp) match
      case (Some(o), Some(e)) =>
        (s.copy(endpoint = Some(e), focus = RestFocus.Editor, editors = withEditor(s.editors, o, e, s.area)), Nil)
      case _ => (s, Nil)

  /** `editors` with one for `e` of `spec`, a new one fitted to `area` if there is none. */
  private def withEditor(
      editors: Map[OpKey, RequestEditor],
      spec: DiscoveredSpec,
      e: Endpoint,
      area: Rect
  ): Map[OpKey, RequestEditor] =
    val key = OpKey.of(spec, e)
    if editors.contains(key) then editors
    else editors.updated(key, RestView.fitEditor(RequestEditor.of(spec.spec, e), area))

  /** Edits the selected field: a text field in place, the body in a text area, a header in a dialog; on the auth row,
    * the next auth kind.
    */
  private def editField(s: RestState): Update[RestState] =
    s.editor.flatMap(ed => ed.selected.map((ed, _))) match
      case Some((ed, EditorField.Header(i))) =>
        val h = ed.headers(i)
        (s.copy(dialog = Some(RestDialog.HeaderForm(Some(i), headerForm(EditHeaderTitle, h.name, h.value)))), Nil)
      case Some((_, EditorField.AuthType)) => (s.updateCurrent(_.cycleAuth), Nil)
      case Some((ed, EditorField.Body))    =>
        (s.updateCurrent(_.copy(editing = Some(Editing.Body(TextArea.of(ed.body.getOrElse("")))))), Nil)
      case Some((ed, f)) => (s.updateCurrent(_.copy(editing = Some(Editing.Field(f, TextInput.of(ed.text(f)))))), Nil)
      case None          => (s, Nil)

  private def applyField(s: RestState): Update[RestState] =
    s.editing match
      case Some(Editing.Field(f, input)) => (s.updateCurrent(_.withText(f, input.value).copy(editing = None)), Nil)
      case _                             => (s, Nil)

  private def finishBody(s: RestState): Update[RestState] =
    s.editing match
      case Some(Editing.Body(area)) => (s.updateCurrent(_.copy(body = Some(area.text), editing = None)), Nil)
      case _                        => (s, Nil)

  private def headerForm(title: String, name: String, value: String): FormDialog =
    FormDialog(title, Vector(FormField.of("Name", name), FormField.of("Value", value)))

  private def askHeader(s: RestState): Update[RestState] =
    (s.copy(dialog = Some(RestDialog.HeaderForm(None, headerForm(AddHeaderTitle, "", "")))), Nil)

  /** Adds or changes the header of the dialog, if it can be sent; otherwise the dialog shows why not. */
  private def applyHeader(s: RestState): Update[RestState] =
    s.dialog match
      case Some(RestDialog.HeaderForm(index, form)) =>
        val (name, value) = (form.values.lift(0).getOrElse(""), form.values.lift(1).getOrElse(""))
        RequestBuilder.headerError(name, value) match
          case Some(error) => (s.copy(dialog = Some(RestDialog.HeaderForm(index, form.withError(error)))), Nil)
          case None        =>
            val change = (ed: RequestEditor) => index.fold(ed.addHeader(name, value))(ed.setHeader(_, name, value))
            (s.copy(dialog = None).updateCurrent(change), Nil)
      case _ => (s, Nil)

  private def removeHeader(s: RestState): Update[RestState] =
    s.editor.flatMap(_.selected) match
      case Some(EditorField.Header(i)) => (s.updateCurrent(_.removeHeader(i)), Nil)
      case _                           => (s, Nil)

  /** Builds the request of the editor and sends it in a job, or shows why it can't be sent. */
  private def send(s: RestState): Update[RestState] =
    (s.editorKey, s.editor) match
      case (Some(key), Some(ed)) =>
        ed.request match
          case Left(error) => (s.copy(note = Some(RestNote(StatusLevel.Error, s"Not sent: $error"))), Nil)
          case Right(req)  =>
            val next = s
              .copy(sending = Some(Sending(key, req)), note = None)
              .updateEditor(key)(e => e.copy(response = e.response.copy(result = None, scroll = 0)))
            (next, List(Cmd.Start(SendJob, sendJob(key, req))))
      case _ => (s, Nil)

  private def sendJob(key: OpKey, req: HttpRequest): JobContext => Unit = ctx =>
    ctx.emit(RestMsg.Responded(key, http.send(req, SendTimeout, ResponseView.MaxReadBytes).map(Received.of)))

  /** The `result` of sending from the editor `key` in its response pane; a failure also in the status. Only the latest
    * [[RestState.KeptResponses]] bodies and that of the chosen endpoint are kept; the others are dropped.
    */
  private def responded(s: RestState, key: OpKey, result: Either[String, Received]): RestState =
    val next = s
      .copy(sending = None)
      .updateEditor(key)(e => e.copy(response = e.response.copy(result = Some(result), scroll = 0)))
    val latest = (if result.isRight then Vector(key) else Vector.empty) ++
      s.kept.filter(k => k != key && next.editors.contains(k))
    val (kept, over) = latest.splitAt(RestState.KeptResponses)
    val (shown, dropped) = over.partition(next.editorKey.contains)
    val withoutBody = (pane: ResponsePane) => pane.copy(result = pane.result.map(_.map(_.withoutBody)))
    val freed = dropped.foldLeft(next.copy(kept = kept ++ shown)): (st, k) =>
      st.updateEditor(k)(e => e.copy(response = withoutBody(e.response)))
    result.fold(error => freed.copy(note = Some(RestNote(StatusLevel.Error, s"Request failed: $error"))), _ => freed)

  private def askTarget(s: RestState): Update[RestState] =
    (s.copy(dialog = Some(RestDialog.TargetPrompt(FormDialog.prompt(TargetTitle, "Host or URL", s.target.show)))), Nil)

  /** Takes the target of the prompt, if it is valid, and searches it: the old specs and the open one belong to the old
    * target and go. An invalid target is shown in the prompt.
    */
  private def applyTarget(s: RestState): Update[RestState] =
    s.dialog match
      case Some(RestDialog.TargetPrompt(form)) =>
        Target.parse(form.values.headOption.getOrElse("")) match
          case Left(error)   => (s.copy(dialog = Some(RestDialog.TargetPrompt(form.withError(error)))), Nil)
          case Right(target) =>
            val reset = s.copy(
              target = target,
              dialog = None,
              open = None,
              endpoint = None,
              focus = RestFocus.Specs,
              tree = ListCursor(),
              editors = Map.empty,
              kept = Vector.empty,
              sending = None,
              reloading = false,
              note = None,
              inputError = None
            )
            val (next, cmds) = discover(reset)
            val cancels = (if s.reloading then List(Cmd.Cancel(ReloadJob)) else Nil) ++
              (if s.sending.isDefined then List(Cmd.Cancel(SendJob)) else Nil)
            (next, cancels ++ cmds)
      case _ => (s, Nil)

  private def toggleExport(s: RestState): Update[RestState] =
    if s.exporting.isDefined then
      (s.copy(exporting = None, note = Some(RestNote(StatusLevel.Info, "Export stopped"))), List(Cmd.Cancel(ExportJob)))
    else askExport(s)

  private def askExport(s: RestState): Update[RestState] =
    s.current match
      case Some(d) =>
        val form = FormDialog.prompt(ExportTitle, "File name", MarkdownExport.defaultFileName(d.spec))
        (s.copy(dialog = Some(RestDialog.ExportPrompt(d.spec, form))), Nil)
      case None => (s, Nil)

  /** Checks the file name of the prompt, then writes the export in a job, which reports back if the file exists. */
  private def applyExport(s: RestState): Update[RestState] =
    s.dialog match
      case Some(RestDialog.ExportPrompt(spec, form)) =>
        ExportTarget.resolve(cwd, form.values.headOption.getOrElse("")) match
          case Left(error) => (s.copy(dialog = Some(RestDialog.ExportPrompt(spec, form.withError(error)))), Nil)
          case Right(path) => startExport(s.copy(note = None), spec, path, replace = false)
      case _ => (s, Nil)

  private def overwrite(s: RestState): Update[RestState] =
    s.dialog match
      case Some(RestDialog.Overwrite(spec, path, _)) =>
        startExport(s, spec, path, replace = true)
      case _ => (s, Nil)

  private def startExport(s: RestState, spec: ApiSpec, path: os.Path, replace: Boolean): Update[RestState] =
    val started = s.copy(dialog = None, exporting = Some((0, spec.endpoints.size)))
    (started, List(Cmd.Start(ExportJob, exportJob(spec, path, replace))))

  /** Writes the Markdown of `spec` to `path`; unless `replace`, only if nothing is there yet, neither before the export
    * is rendered nor when it is put in place. Between endpoints it reports its progress at most every
    * [[ExportInterval]]; once cancelled it throws there, so the sink removes the unfinished file and `path` stays as it
    * was.
    */
  private def exportJob(spec: ApiSpec, path: os.Path, replace: Boolean): JobContext => Unit = ctx =>
    if !replace && exporter.exists(path) then ctx.emit(RestMsg.ExportExists(spec, path))
    else
      var reported = System.nanoTime()
      def step(done: Int, total: Int): Unit =
        if ctx.isCancelled then throw ExportStopped
        val now = System.nanoTime()
        if now - reported >= ExportInterval then
          reported = now
          ctx.emit(RestMsg.ExportProgress(done, total))
      var complete = true
      val outcome = exporter.write(path, replace, out => complete = MarkdownExport.write(spec, out, step = step))
      if !ctx.isCancelled then
        ctx.emit(outcome match
          case ExportTarget.Outcome.Written(written) => RestMsg.Exported(written, complete)
          case ExportTarget.Outcome.Exists           => RestMsg.ExportExists(spec, path)
          case ExportTarget.Outcome.Failed(error)    => RestMsg.ExportFailed(error))

  /** `k` applied to the field of the open prompt. */
  private def edit(k: Key)(s: RestState): Update[RestState] = onKey(s, k)

  private def moveSpecs(s: RestState, k: Key): Update[RestState] =
    (s.withCursor(step(s.cursor, k, s.specs.size, RestView.bodyHeight(s.area))), Nil)

  private def moveFields(s: RestState, k: Key): Update[RestState] =
    s.editor match
      case Some(ed) =>
        val moved = step(ed.cursor, k, ed.fields.size, RestView.layoutOf(s.area, ed).fields.h)
        (s.updateCurrent(_.copy(cursor = moved)), Nil)
      case None => (s, Nil)

  /** `c` in a list of `n` rows, shown `h` at a time, moved by the navigation key `k`. */
  private def step(c: ListCursor, k: Key, n: Int, h: Int): ListCursor = k match
    case Key.Up       => c.up
    case Key.Down     => c.down(n)
    case Key.PageUp   => c.pageUp(h)
    case Key.PageDown => c.pageDown(h, n)
    case Key.Home     => c.home
    case _            => c.end(n)

  /** Scrolls the response pane by a line, a page, or to an end. */
  private def scrollResponse(k: Key)(s: RestState): Update[RestState] =
    s.editor match
      case Some(ed) =>
        val view = RestView.layoutOf(s.area, ed).scrollView.h.max(1)
        val pane = ed.response
        val to = k match
          case Key.Up       => pane.scroll - 1
          case Key.Down     => pane.scroll + 1
          case Key.PageUp   => pane.scroll - view
          case Key.PageDown => pane.scroll + view
          case Key.Home     => 0
          case _            => pane.maxScroll(view)
        (s.updateCurrent(e => e.copy(response = e.response.scrolledTo(to, view))), Nil)
      case None => (s, Nil)

  private def moveTree(s: RestState, k: Key): Update[RestState] =
    (s.copy(tree = RestView.moveTree(s.treeRows, s.tree, k, RestView.bodyHeight(s.area))), Nil)

object RestFeature:
  /** The job keys; discovery's is [[Discovery.JobKey]]. */
  val ReloadJob = "reload"
  val ExportJob = "export"
  val SendJob = "send"

  /** The nanoseconds between the progress messages of an export, so a huge one does not flood the UI. */
  private val ExportInterval = 200_000_000L

  /** Ends the export job once it is cancelled. */
  private object ExportStopped extends RuntimeException("Export stopped") with NoStackTrace

  /** How long a request may take, from sending to the whole response. */
  val SendTimeout: FiniteDuration = 30.seconds

  val TargetTitle = "Change target"
  val ExportTitle = "Export as Markdown"
  val AddHeaderTitle = "Add header"
  val EditHeaderTitle = "Edit header"
