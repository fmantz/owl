// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.rest.openapi.{ApiSpec, Endpoint}
import owl.ui.{Rect, StatusLevel}
import owl.ui.widgets.{ConfirmDialog, FormDialog, ListCursor}

/** How far discovery is: not started before the feature is first shown, running, or done. */
enum DiscoveryPhase:
  case Waiting, Running, Done

/** Where the keys go: the list of specs, the endpoint tree of the open spec, the request editor of the chosen endpoint,
  * or its response pane.
  */
enum RestFocus:
  case Specs, Tree, Editor, Response

/** The open dialog of the REST feature. */
enum RestDialog:
  /** The target prompt of `[h]`. */
  case TargetPrompt(form: FormDialog)

  /** The file name prompt of `[s]`, to export `spec`. */
  case ExportPrompt(spec: ApiSpec, form: FormDialog)

  /** The question whether to replace the file at `path` with the export of `spec`. */
  case Overwrite(spec: ApiSpec, path: os.Path, confirm: ConfirmDialog)

  /** The name and value of a header of the request editor: a new one for `[a]` (`index` is `None`), or header `index`.
    */
  case HeaderForm(index: Option[Int], form: FormDialog)

/** A row of the endpoint tree: a tag heading, or an endpoint under it. */
enum TreeRow:
  case Tag(name: String)
  case Op(endpoint: Endpoint)

/** A message in the status area, e.g. the result of an export, with a path below the text that wraps. */
final case class RestNote(level: StatusLevel, text: String, path: Option[String] = None)

/** The key of a request editor: the URL of the spec, and the method and path of the endpoint. */
final case class OpKey(spec: String, method: String, path: String)

object OpKey:
  def of(spec: DiscoveredSpec, e: Endpoint): OpKey = OpKey(spec.url, e.method, e.path)

/** A request on its way, sent from the editor `key`. */
final case class Sending(key: OpKey, request: HttpRequest)

/** The state of the REST feature.
  *
  * `target` is searched for specs; `specs` holds the specs found, sorted by host, port and URL, with `cursor` on the
  * selected one. Discovery has checked `probed` of `probes` candidates; `discoveryError` says why it found nothing.
  * `open` is the spec whose endpoint tree is shown, with `tree` on the selected row, and `endpoint` the endpoint chosen
  * for the request editor. `editors` keeps the request editor of each endpoint chosen so far, in memory only, until the
  * target changes; `sending` is the request on its way, and `exporting` has how many of how many endpoints a running
  * export has written. `kept` holds the keys of the editors whose response body is kept, the latest first: at most
  * [[RestState.KeptResponses]], and the body of the chosen endpoint. `reloading` is true from `[r]` until the open spec
  * was fetched again, by discovery or else after it. `inputError` is the error of an invalid `--host`, kept until a
  * target is entered. `area` is the content area, and `tick` counts the clock ticks for the spinners.
  */
final case class RestState(
    target: Target,
    phase: DiscoveryPhase = DiscoveryPhase.Waiting,
    specs: Vector[DiscoveredSpec] = Vector.empty,
    cursor: ListCursor = ListCursor(),
    probed: Int = 0,
    probes: Int = 0,
    discoveryError: Option[String] = None,
    open: Option[DiscoveredSpec] = None,
    tree: ListCursor = ListCursor(),
    endpoint: Option[Endpoint] = None,
    editors: Map[OpKey, RequestEditor] = Map.empty,
    kept: Vector[OpKey] = Vector.empty,
    sending: Option[Sending] = None,
    focus: RestFocus = RestFocus.Specs,
    dialog: Option[RestDialog] = None,
    reloading: Boolean = false,
    exporting: Option[(Int, Int)] = None,
    note: Option[RestNote] = None,
    inputError: Option[String] = None,
    area: Rect = RestState.DefaultArea,
    tick: Int = 0
):
  def running: Boolean = phase == DiscoveryPhase.Running

  /** The spec the actions apply to: the open one, or else the one selected in the list. */
  def current: Option[DiscoveredSpec] = open.orElse(specs.lift(cursor.selected))

  /** The rows of the endpoint tree of the open spec. */
  def treeRows: Vector[TreeRow] = open.fold(Vector.empty)(_.treeRows)

  /** The endpoint of the selected tree row. */
  def selectedOp: Option[Endpoint] = treeRows.lift(tree.selected).collect { case TreeRow.Op(e) => e }

  /** The state with `found` as the specs, sorted, the same spec still selected if it is among them. */
  def withSpecs(found: Vector[DiscoveredSpec]): RestState =
    val url = specs.lift(cursor.selected).map(_.url)
    val sorted = RestState.sorted(found)
    val index = url.map(u => sorted.indexWhere(_.url == u)).filter(_ >= 0).getOrElse(cursor.selected)
    copy(specs = sorted).withCursor(cursor.copy(selected = index))

  /** `c` fitted to the spec list as it is drawn in `area`. */
  def withCursor(c: ListCursor): RestState = copy(cursor = c.fit(specs.size, RestView.bodyHeight(area)))

  /** `c` fitted to the endpoint tree as it is drawn in `area`, see [[RestView.fitTree]]. */
  def withTree(c: ListCursor): RestState = copy(tree = RestView.fitTree(c, treeRows, RestView.bodyHeight(area)))

  /** The key of the editor of the chosen endpoint. */
  def editorKey: Option[OpKey] = for o <- open; e <- endpoint yield OpKey.of(o, e)

  /** The request editor of the chosen endpoint. */
  def editor: Option[RequestEditor] = editorKey.flatMap(editors.get)

  /** What the editor edits in place; only while it has the focus. */
  def editing: Option[Editing] = if focus == RestFocus.Editor then editor.flatMap(_.editing) else None

  /** The state with `f` applied to the editor `key`, fitted to `area` (see [[RestView.fitEditor]]). */
  def updateEditor(key: OpKey)(f: RequestEditor => RequestEditor): RestState =
    editors.get(key).fold(this)(ed => copy(editors = editors.updated(key, RestView.fitEditor(f(ed), area))))

  /** The state with `f` applied to the editor of the chosen endpoint. */
  def updateCurrent(f: RequestEditor => RequestEditor): RestState = editorKey.fold(this)(updateEditor(_)(f))

object RestState:
  /** The most response bodies kept, besides that of the chosen endpoint; one can be up to
    * [[ResponseView.MaxShownChars]] characters.
    */
  val KeptResponses: Int = 3

  /** The content area until the first resize tells the real one: that of an 80×24 terminal. */
  val DefaultArea: Rect = Rect(1, 1, 78, 13)

  /** `specs` by host, port and URL. */
  def sorted(specs: Vector[DiscoveredSpec]): Vector[DiscoveredSpec] = specs.sortBy(s => (s.host, s.port, s.url))

  /** True if `a` and `b` are the same operation: the same method on the same path. */
  def sameOp(a: Endpoint, b: Endpoint): Boolean = a.method == b.method && a.path == b.path
