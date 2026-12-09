// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.rest.openapi.{ApiSpec, Endpoint}
import owl.ui.{Key, Rect, Role, ScreenBuffer, Span, Theme}
import owl.ui.widgets.{ListCursor, Spinner}
import owl.util.Text

/** Where the parts of the request editor go in the right pane: the row of the endpoint, the list of `fields`, the row
  * of the rule above the response, and the `response` pane, its status line and below it the lines that scroll. While
  * the body is edited, it takes the `body` area: everything below the endpoint row.
  */
final case class EditorLayout(endpointRow: Int, fields: Rect, ruleRow: Int, response: Rect, body: Rect):
  /** The scrolling part of the response pane, below its status line. */
  def scrollView: Rect = Rect(response.x, response.y + 1, response.w, (response.h - 1).max(0))

  /** The text area of the body, below its heading. */
  def bodyEditor: Rect = Rect(body.x, body.y + 1, body.w, (body.h - 1).max(0))

/** The layout and drawing of the REST feature (spec §5.2): the spec list or the endpoint tree on the left, a separator,
  * and on the right the spec info above the request editor and the response.
  */
object RestView:
  /** The share of the content width the left pane takes, in percent. */
  val LeftPercent = 35

  /** The width a method badge is padded to. */
  val BadgeWidth = 6

  /** The rows of the spec info above the hint before an endpoint is chosen: the title, the base URL, the source and a
    * rule.
    */
  val InfoRows = 4

  /** The rows of the spec info above the request editor: the title and a rule. */
  val EditorInfoRows = 2

  /** The content `area` split into the left pane (35 % of the width, less a blank column), the column of the separator,
    * and the right pane after another blank column.
    */
  def split(area: Rect): (Rect, Int, Rect) =
    val left = area.w * LeftPercent / 100
    val sep = area.x + left
    (
      Rect(area.x, area.y, (left - 1).max(0), area.h),
      sep,
      Rect(sep + 2, area.y, (area.right - sep - 2).max(0), area.h)
    )

  /** The number of list rows in the left pane of `area`, below its heading. */
  def bodyHeight(area: Rect): Int = (split(area)._1.h - 1).max(1)

  /** The layout of a request editor of `fieldCount` rows in the right pane `right`: the fields take the rows they need,
    * but at most about half of those below the endpoint row; the response pane gets the rest.
    */
  def editorLayout(right: Rect, fieldCount: Int): EditorLayout =
    val endpointRow = right.y + EditorInfoRows
    val top = endpointRow + 1
    val below = (right.bottom - top).max(0)
    val fields = Rect(right.x, top, right.w, fieldCount.max(1).min(((below - 1) / 2).max(1)).min(below))
    val ruleRow = fields.bottom
    val response = Rect(right.x, ruleRow + 1, right.w, (right.bottom - ruleRow - 1).max(0))
    EditorLayout(endpointRow, fields, ruleRow, response, Rect(right.x, top, right.w, below))

  /** The layout of `ed` in the content `area`. */
  def layoutOf(area: Rect, ed: RequestEditor): EditorLayout = editorLayout(split(area)._3, ed.fields.size)

  /** `ed` fitted to its layout in the content `area`: the cursor to the list of fields, the body being edited to its
    * text area, and the scroll of the response to its lines.
    */
  def fitEditor(ed: RequestEditor, area: Rect): RequestEditor =
    val l = layoutOf(area, ed)
    val editing = ed.editing.map:
      case Editing.Body(a) => Editing.Body(a.fit(l.bodyEditor.h))
      case other           => other
    ed.copy(
      cursor = ed.cursor.fit(ed.fields.size, l.fields.h),
      editing = editing,
      response = ed.response.scrolledTo(ed.response.scroll, l.scrollView.h)
    )

  /** The endpoint tree of `spec`: per tag (see [[MarkdownExport.grouped]]) its heading, then its endpoints. */
  def treeRows(spec: ApiSpec): Vector[TreeRow] =
    MarkdownExport.grouped(spec.endpoints).flatMap((tag, ops) => TreeRow.Tag(tag) +: ops.map(TreeRow.Op(_)))

  /** A cursor on the first endpoint of `rows`, fitted to a view of `view` rows. */
  def firstOp(rows: Vector[TreeRow], view: Int): ListCursor = fitTree(ListCursor(snap(rows, 0, 1), 0), rows, view)

  /** `c` moved by the navigation key `k` in the tree `rows`, shown in `view` rows. The selection never rests on a tag
    * heading: it goes on to the next endpoint in the direction of the move, or back if there is none.
    */
  def moveTree(rows: Vector[TreeRow], c: ListCursor, k: Key, view: Int): ListCursor =
    val n = rows.size
    val (moved, dir) = k match
      case Key.Up       => (c.up, -1)
      case Key.Down     => (c.down(n), 1)
      case Key.PageUp   => (c.pageUp(view), -1)
      case Key.PageDown => (c.pageDown(view, n), 1)
      case Key.Home     => (c.home, 1)
      case _            => (c.end(n), -1)
    fitTree(moved.copy(selected = snap(rows, moved.selected, dir)), rows, view)

  /** The index of the endpoint row nearest to `i` in the direction `dir` (+1 or -1), or else in the other direction;
    * `i` itself if it is an endpoint or there is none.
    */
  def snap(rows: Vector[TreeRow], i: Int, dir: Int): Int =
    def isOp(j: Int) = rows.lift(j).exists(_.isInstanceOf[TreeRow.Op])
    def from(step: Int) = Iterator.iterate(i)(_ + step).takeWhile(j => j >= 0 && j < rows.size).find(isOp)
    from(dir).orElse(from(-dir)).getOrElse(i)

  /** `c` fitted to the tree `rows` in a view of `view` rows (see [[ListCursor.fit]]); when the selected endpoint is the
    * first of its tag, the view also shows the tag heading above it.
    */
  def fitTree(c: ListCursor, rows: Vector[TreeRow], view: Int): ListCursor =
    val f = c.fit(rows.size, view)
    val headingHidden =
      f.selected > 0 && f.offset == f.selected && rows.lift(f.selected - 1).exists(_.isInstanceOf[TreeRow.Tag])
    if headingHidden && view >= 2 then f.copy(offset = f.offset - 1) else f

  /** `method` padded to [[BadgeWidth]] cells; a longer method is kept whole. */
  def badge(method: String): String = method + " " * (BadgeWidth - Text.width(method)).max(0)

  /** The method badge in its colour, then the path and the summary, e.g. `GET    /pets  List all pets`. */
  def endpointSpans(e: Endpoint): Vector[Span] =
    Vector(Span(badge(e.method), Theme.method(e.method)), Span(" " + e.path)) ++
      e.summary.map(oneLine).filter(_.nonEmpty).map(s => Span("  " + s))

  /** What the empty spec list says, e.g. `No OpenAPI spec found on localhost. Press [r] …`. */
  def hint(s: RestState): String =
    val target = s.target.show
    s.phase match
      case DiscoveryPhase.Waiting => s"Searching $target for OpenAPI specs…"
      case DiscoveryPhase.Running => s"${Spinner.frame(s.tick)} Searching $target for OpenAPI specs…"
      case DiscoveryPhase.Done    =>
        s"No OpenAPI spec found on $target. Press [r] to search again or [h] to change the target"

  /** The left pane: the specs found on the target, or the endpoint tree of the open spec, under a heading. The selected
    * row is highlighted while the pane has the focus; the endpoint chosen for the editor is marked `→`.
    */
  def drawLeft(buf: ScreenBuffer, rect: Rect, s: RestState): Unit =
    if !rect.isEmpty then
      buf.fill(rect, Theme(Role.Normal))
      val body = Rect(rect.x, rect.y + 1, rect.w, rect.h - 1)
      s.open match
        case Some(open) =>
          val n = open.spec.endpoints.size
          line(buf, rect.x, rect.y, rect.w, Vector(Span(s"Endpoints ($n)", Role.Heading)))
          val rows = s.treeRows
          if rows.isEmpty then drawHint(buf, body, "This spec has no endpoints")
          else
            drawRows(buf, body, rows.size, s.tree, s.focus == RestFocus.Tree): i =>
              rows(i) match
                case TreeRow.Tag(name) => Vector(Span(oneLine(name), Role.Heading))
                case TreeRow.Op(e)     =>
                  val marker = if s.endpoint.exists(RestState.sameOp(_, e)) then "→" else " "
                  Span(marker) +: endpointSpans(e)
        case None =>
          line(buf, rect.x, rect.y, rect.w, Vector(Span(s"Specs on ${s.target.show}", Role.Heading)))
          if s.specs.isEmpty then drawHint(buf, body, hint(s))
          else drawRows(buf, body, s.specs.size, s.cursor, highlight = true)(i => Vector(Span(s.specs(i).label)))

  /** The right pane: with an endpoint chosen, the title of the spec above its request editor and its response;
    * otherwise the title and version, base URL and source of the current spec, a rule, and a hint what to do.
    */
  def drawRight(buf: ScreenBuffer, rect: Rect, s: RestState): Unit =
    if !rect.isEmpty then
      buf.fill(rect, Theme(Role.Normal))
      (s.current, s.editor) match
        case (Some(d), Some(ed)) => drawEditor(buf, rect, s, d.spec, ed)
        case (Some(d), None)     =>
          val spec = d.spec
          line(buf, rect.x, rect.y, rect.w, Vector(Span(specName(spec), Role.Heading)))
          line(buf, rect.x, rect.y + 1, rect.w, Vector(Span(s"Base URL: ${baseUrl(spec)}")))
          line(buf, rect.x, rect.y + 2, rect.w, Vector(Span(s"Spec: ${spec.specVersion.label} · ${d.url}")))
          if rect.h > 3 then buf.put(rect.x, rect.y + 3, "─" * rect.w, Theme(Role.Border))
          val text =
            if s.open.isDefined then "Press [Enter] on an endpoint to choose it for the request editor"
            else "Press [Enter] to show the endpoints of this spec"
          drawHint(buf, Rect(rect.x, rect.y + InfoRows, rect.w, (rect.h - InfoRows).max(0)), text)
        case (None, _) => line(buf, rect.x, rect.y, rect.w, Vector(Span("No spec selected", Role.Disabled)))

  /** The first base URL of `spec`, with the number of others; `none` without one. */
  def baseUrl(spec: ApiSpec): String =
    val more = spec.servers.size - 1
    spec.servers.headOption.fold("none")(url => if more > 0 then s"$url (+$more more)" else url)

  /** The title and version of `spec`, or `(untitled)`. */
  private def specName(spec: ApiSpec): String =
    val name = Vector(spec.title, spec.version).map(oneLine).filter(_.nonEmpty).mkString(" ")
    if name.isEmpty then "(untitled)" else name

  /** The title of the spec and a rule, the endpoint, and below it the fields and the response, or the body being
    * edited.
    */
  private def drawEditor(buf: ScreenBuffer, rect: Rect, s: RestState, spec: ApiSpec, ed: RequestEditor): Unit =
    line(buf, rect.x, rect.y, rect.w, Vector(Span(specName(spec), Role.Heading), Span(s" · ${spec.specVersion.label}")))
    if rect.h > 1 then buf.put(rect.x, rect.y + 1, "─" * rect.w, Theme(Role.Border))
    val l = editorLayout(rect, ed.fields.size)
    if l.endpointRow < rect.bottom then line(buf, rect.x, l.endpointRow, rect.w, endpointSpans(ed.endpoint))
    s.editing match
      case Some(Editing.Body(area)) =>
        val contentType = ed.endpoint.body.fold("application/json")(_.contentType)
        val where = s" · $contentType · line ${area.line + 1} of ${area.lines.size.max(1)}"
        line(buf, l.body.x, l.body.y, l.body.w, Vector(Span("Body", Role.Heading), Span(where)))
        area.draw(buf, l.bodyEditor)
      case editing =>
        val field = editing.collect { case f: Editing.Field => f }
        drawFields(buf, l.fields, ed, s.focus == RestFocus.Editor, field)
        drawResponse(buf, l, ed, s)

  /** The rows of the editor from the offset of its cursor: the label, then the value, or the text input of the row
    * being edited. The selected row is highlighted while the editor has the focus.
    */
  private def drawFields(
      buf: ScreenBuffer,
      rect: Rect,
      ed: RequestEditor,
      focused: Boolean,
      editing: Option[Editing.Field]
  ): Unit =
    val fields = ed.fields
    val labelWidth = fields.map(f => Text.width(Text.sanitize(ed.label(f)))).max.min(rect.w * 2 / 5)
    val valueX = rect.x + labelWidth + 1
    val valueWidth = (rect.right - valueX).max(0)
    for
      i <- 0 until rect.h
      index = ed.cursor.offset + i
      if index < fields.size
    do
      val f = fields(index)
      val y = rect.y + i
      val selected = focused && index == ed.cursor.selected
      val role = Option.when(selected)(Role.Selection)
      if selected then buf.fill(Rect(rect.x, y, rect.w, 1), Theme(Role.Selection))
      line(buf, rect.x, y, labelWidth, Vector(Span(ed.label(f))), role)
      editing.filter(_.field == f) match
        case Some(edit) => edit.input.draw(buf, valueX, y, valueWidth)
        case None       => line(buf, valueX, y, valueWidth, Vector(ed.display(f)), role)

  /** The rule `─ Response ─` (`─ → Response ─` while the pane has the focus) with the lines shown of how many, then the
    * status line of the response, `Sending…`, the error of the last send or a hint, and the lines that scroll.
    */
  private def drawResponse(buf: ScreenBuffer, l: EditorLayout, ed: RequestEditor, s: RestState): Unit =
    val pane = ed.response
    val view = l.scrollView
    val (x, w) = (l.response.x, l.response.w)
    if l.ruleRow < l.body.bottom then
      val focused = s.focus == RestFocus.Response
      buf.put(x, l.ruleRow, "─" * w, Theme(Role.Border))
      val title = if focused then "→ Response" else "Response"
      line(buf, x + 2, l.ruleRow, w - 4, Vector(Span(s" $title ", if focused then Role.Heading else Role.Normal)))
      val count = pane.lineCount
      if pane.received.isDefined && count > view.h && view.h > 0 then
        val shown = s" ${pane.scroll + 1}–${(pane.scroll + view.h).min(count)} of $count "
        if Text.width(shown) + Text.width(title) + 6 <= w then
          buf.put(x + w - 1 - Text.width(shown), l.ruleRow, shown, Theme(Role.Normal))
    val r = l.response
    if !r.isEmpty then
      if s.sending.exists(sd => s.editorKey.contains(sd.key)) then
        line(buf, r.x, r.y, r.w, Vector(Span(s"${Spinner.frame(s.tick)} Sending…")))
      else
        pane.result match
          case None =>
            line(buf, r.x, r.y, r.w, Vector(Span("No response yet: [Ctrl+S] sends the request", Role.Disabled)))
          case Some(Left(error)) =>
            for (text, i) <- Text.wrap(s"✗ Request failed: $error", r.w).take(r.h).zipWithIndex do
              line(buf, r.x, r.y + i, r.w, Vector(Span(text, Role.StatusError)))
          case Some(Right(received)) =>
            line(buf, r.x, r.y, r.w, ResponseView.statusLine(received.response))
            // body lines are stored sanitized, so `view.w + 1` cells take at most `view.w + 1` code points
            val maxChars = 2 * (view.w + 1)
            for (spans, i) <- ResponseView.lines(received, pane.headersOpen, pane.scroll, view.h, maxChars).zipWithIndex
            do line(buf, view.x, view.y + i, view.w, spans)

  /** Draws the rows `offset` on of a list of `size` rows (see [[ListCursor.fit]]) into `body`, the spans of row `i`
    * from `spans(i)`; with `highlight`, the selected row in [[Role.Selection]] across the width.
    */
  private def drawRows(buf: ScreenBuffer, body: Rect, size: Int, c: ListCursor, highlight: Boolean)(
      spans: Int => Vector[Span]
  ): Unit =
    for
      i <- 0 until body.h
      index = c.offset + i
      if index < size
    do
      val y = body.y + i
      val selected = highlight && index == c.selected
      if selected then buf.fill(Rect(body.x, y, body.w, 1), Theme(Role.Selection))
      line(buf, body.x, y, body.w, spans(index), Option.when(selected)(Role.Selection))

  /** Draws `spans` at `(x, y)`, sanitized and cut with `…` to `width` cells, in `role` if given. Each span is sanitized
    * only as far as can show, so a long body line costs no more than a short one.
    */
  private def line(
      buf: ScreenBuffer,
      x: Int,
      y: Int,
      width: Int,
      spans: Vector[Span],
      role: Option[Role] = None
  ): Unit =
    Span.draw(buf, x, y, Span.fit(spans.map(sp => sp.copy(text = Text.sanitize(sp.text, width + 1))), width), role)

  /** `text` wrapped and centred in `body`. */
  private def drawHint(buf: ScreenBuffer, body: Rect, text: String): Unit =
    if !body.isEmpty then
      val lines = Text.wrap(text, body.w).take(body.h)
      val top = body.y + (body.h - lines.size) / 2
      for (l, i) <- lines.zipWithIndex do buf.put(body.x + (body.w - Text.width(l)) / 2, top + i, l, Theme(Role.Normal))

  /** `s` on one line: each run of white space, newlines included, as one space, without any at either end. */
  def oneLine(s: String): String = oneLine(s, Int.MaxValue)

  /** The first `max` chars of [[oneLine]]`(s)`, made in time bounded by `max` however long `s` is. */
  def oneLine(s: String, max: Int): String =
    val sb = java.lang.StringBuilder()
    var space = false
    var i = 0
    while i < s.length && sb.length < max do
      val c = s.charAt(i)
      if " \t\n\u000b\f\r".indexOf(c) >= 0 then space = sb.length > 0
      else
        if space then sb.append(' ')
        space = false
        sb.append(c)
      i += 1
    if sb.length > max then sb.setLength(max)
    sb.toString
