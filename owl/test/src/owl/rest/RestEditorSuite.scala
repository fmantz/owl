// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.app.*
import owl.rest.EditorField.*
import owl.testkit.{
  AppHarness,
  FakeFeature,
  FakeHttpClient,
  FakeProber,
  FakeTrafficSource,
  Fixtures,
  MenuCheck,
  SyncJobs
}
import owl.testkit.FakeHttpClient.{ok, response}
import owl.ui.{Key, Role, ScreenBuffer, Theme}
import owl.ui.widgets.{Spinner, StatusView}

/** The request editor and the response pane of [[RestFeature]], against the 3.0 petstore on localhost:8080. */
class RestEditorSuite extends munit.FunSuite:
  private val specUrl = "http://localhost:8080/openapi.json"
  private val base = "https://api.petstore.example.com/v3"
  private val petJson =
    """{"id":10,"name":"doggie","photoUrls":["a","b"],"tags":[{"id":1,"name":"x"}],"status":"available"}"""
  private val pet =
    HttpResponse(200, Vector("Content-Type" -> "application/json", "X-Trace" -> "abc"), petJson, 42, 1234)

  /** Serves the spec, `answers` by URL and `default` for every other URL. */
  private def client(
      answers: Map[String, Either[String, HttpResponse]] = Map.empty,
      default: Either[String, HttpResponse] = Right(FakeHttpClient.notFound)
  ): FakeHttpClient =
    FakeHttpClient(answers + (specUrl -> ok(Fixtures.read("openapi/petstore-3.0.json"))), default)

  private def module(http: HttpClient): RestFeature =
    RestFeature(
      http,
      FakeProber(Map.empty),
      FakeTrafficSource.tcp(("0100007F", 8080)),
      None,
      os.root / "nonexistent",
      ExportTarget.default,
      h => Left(s"no lookup of $h")
    )

  /** The app with `m` as REST after the first tick, which found the spec. */
  private def harness(m: RestFeature, cols: Int = 80, rows: Int = 24): AppHarness =
    AppHarness.of(Features.modules(FakeFeature(FeatureId.Files), rest = m), cols, rows, FeatureId.Rest).tick(14, 2)

  private def rest(h: AppHarness): RestState = h.featureState[RestState](FeatureId.Rest)
  private def ed(h: AppHarness): RequestEditor = rest(h).editor.getOrElse(fail("no editor"))

  /** Goes to the endpoint tree and chooses `method path` for the editor. */
  private def choose(h: AppHarness, method: String, path: String): AppHarness =
    var steps = 0
    while rest(h).focus != RestFocus.Tree && steps < 5 do
      h.press(if rest(h).focus == RestFocus.Specs then Key.Enter else Key.Esc)
      steps += 1
    h.press(Key.Home)
    while !rest(h).selectedOp.exists(e => e.method == method && e.path == path) && steps < 30 do
      h.press(Key.Down)
      steps += 1
    h.press(Key.Enter)
    assertEquals(rest(h).editor.map(e => s"${e.endpoint.method} ${e.endpoint.path}"), Some(s"$method $path"))
    h

  /** Puts the cursor of the editor on `f`. */
  private def select(h: AppHarness, f: EditorField): AppHarness =
    h.press(Key.Home)
    var steps = 0
    while !ed(h).selected.contains(f) && steps < 30 do
      h.press(Key.Down)
      steps += 1
    h

  private def typeText(h: AppHarness, text: String): AppHarness = h.press(text.map(Key.Ch(_))*)

  /** Deletes the text of the field being edited and types `text`. */
  private def retype(h: AppHarness, text: String): AppHarness =
    h.press((List(Key.End) ++ List.fill(60)(Key.Backspace) ++ text.map(Key.Ch(_)))*)

  /** Chooses GET /pet/{petId}, enters `id` and sends. */
  private def sendPet(h: AppHarness, id: String): AppHarness =
    choose(h, "GET", "/pet/{petId}")
    select(h, Path(0)).press(Key.Enter)
    retype(h, id).press(Key.Enter, Key.Ctrl('s'))

  private def binding(m: RestFeature, s: RestState, key: Key): Binding[RestState] =
    m.bindings(s).find(_.keys.contains(key)).getOrElse(fail(s"no binding for $key"))

  private def statusText(view: StatusView): Vector[String] = view.lines.map(_.text)
  private def screenText(h: AppHarness): String = h.lines.mkString("\n")

  private def jobs(cmds: Seq[Cmd]): List[String] = cmds.toList.collect { case Cmd.Start(key, _) => key }

  /** The right pane of row `y` at 80 columns. */
  private def right(h: AppHarness, y: Int): String = h.lines(y).substring(30, 79).trim

  test("choosing an endpoint opens its editor below it, prefilled from the spec, with the cursor on the base URL"):
    val m = module(client())
    val h = choose(harness(m), "GET", "/pet/findByStatus")
    assertEquals((rest(h).focus, m.context(rest(h))), (RestFocus.Editor, UiContext.Detail))
    assertEquals(
      (3 to 9).map(right(h, _)).toVector,
      Vector(
        "GET    /pet/findByStatus  Finds pets by status",
        s"Base URL     $base",
        "Query status available",
        "Query limit  20",
        "Auth         None",
        "── Response " + "─" * 37,
        "No response yet: [Ctrl+S] sends the request"
      )
    )
    assertEquals(h.screen.styleAt(30, 4), Theme(Role.Selection), "the selected row")

  test("an unresolved $ref is shown in the editor, in its colour, and Enter does not edit its row"):
    val spec = ok(Fixtures.read("openapi/refs-external.json"))
    val m = module(FakeHttpClient(Map(specUrl -> spec), Right(FakeHttpClient.notFound)))
    val h = choose(harness(m), "GET", "/pets")
    val row = Unresolved(0)
    select(h, row)
    assert(!binding(m, rest(h), Key.Enter).enabled, "the menu shows that it can't be edited")
    h.press(Key.Enter)
    assertEquals((m.context(rest(h)), ed(h).editing), (UiContext.Detail, None))
    val y = h.lines.indexWhere(_.contains("Unresolved"))
    assert(h.lines(y).contains("common.json#/"), h.lines(y))
    h.press(Key.Up)
    assertEquals(h.screen.styleAt(h.lines(y).indexOf("common.json"), y), Theme(Role.StatusWarn))
    assert(binding(m, rest(h), Key.Enter).enabled, "the other rows can be edited")

  test("Enter edits a field in place; the new path parameter goes into the URL that is sent"):
    val http = client(Map(s"$base/pet/42" -> Right(pet)))
    val m = module(http)
    val h = choose(harness(m), "GET", "/pet/{petId}")
    assertEquals(ed(h).fields, Vector(BaseUrl, Path(0), AuthType))
    h.press(Key.Down, Key.Enter)
    assertEquals(m.context(rest(h)), UiContext.TextField)
    assert(h.lines(21).startsWith("│ [Enter] Apply  [Esc] Cancel  [←→] Cursor  "), h.lines(21))
    h.press(Key.Ch('4'), Key.Ch('q'), Key.Left, Key.Delete, Key.Ch('2'))
    assert(!h.quit, "q types in the field")
    assertEquals(ed(h).text(Path(0)), "", "not before Enter")
    h.press(Key.Enter)
    assertEquals((m.context(rest(h)), ed(h).text(Path(0))), (UiContext.Detail, "42"))
    h.press(Key.Enter, Key.Ch('9'), Key.Esc)
    assertEquals(ed(h).text(Path(0)), "42", "Esc keeps the old value")
    h.press(Key.Ctrl('s'))
    assertEquals(http.requests.last, HttpRequest("GET", s"$base/pet/42", Vector.empty, None))
    assertEquals(
      http.limits.distinct,
      Vector(Discovery.ProbeBytes, ResponseView.MaxReadBytes),
      "discovery reads small specs whole, a send only what the pane can show"
    )
    h.press(Key.Home, Key.Enter)
    retype(h, "http://localhost:8080/api/v3").press(Key.Enter, Key.F(9))
    assertEquals(http.urls.last, "http://localhost:8080/api/v3/pet/42", "F9 sends too")

  test("a adds a header in a dialog, Enter on a header changes it, x removes it"):
    val http = client()
    val m = module(http)
    val h = choose(harness(m, 100, 30), "DELETE", "/pet/{petId}")
    assertEquals(ed(h).fields, Vector(BaseUrl, Path(0), Header(0), AuthType))
    assert(!binding(m, rest(h), Key.Ch('x')).enabled, "not on the base URL")
    h.press(Key.Ch('a'))
    assertEquals(m.context(rest(h)), UiContext.TextField)
    assert(screenText(h).contains("Add header"), screenText(h))
    typeText(h, "Bad Name").press(Key.Down)
    typeText(h, "1").press(Key.Enter)
    assert(screenText(h).contains("✗ \"Bad Name\" is not a valid header name"), screenText(h))
    h.press(Key.Up)
    retype(h, "X-Trace").press(Key.Tab)
    retype(h, "abc").press(Key.Enter)
    assertEquals(rest(h).dialog, None)
    assertEquals(ed(h).headers, Vector(NamedValue("api_key", ""), NamedValue("X-Trace", "abc")))
    assertEquals(ed(h).selected, Some(Header(1)), "the new header is selected")
    assert(screenText(h).contains("Header X-Trace abc"), screenText(h))
    assert(binding(m, rest(h), Key.Ch('x')).enabled)

    h.press(Key.Up, Key.Enter)
    assert(screenText(h).contains("Edit header"), screenText(h))
    h.press(Key.Down)
    typeText(h, "secret").press(Key.Enter)
    h.press(Key.Up, Key.Enter, Key.Ch('7'), Key.Enter, Key.Ctrl('s'))
    assertEquals(http.requests.last.url, s"$base/pet/7")
    assertEquals(http.requests.last.headers, Vector("api_key" -> "secret", "X-Trace" -> "abc"))

    h.press(Key.Down, Key.Ch('x'))
    assertEquals((ed(h).headers.map(_.name), ed(h).selected), (Vector("X-Trace"), Some(Header(0))))
    h.press(Key.Ch('x'))
    assertEquals((ed(h).headers, ed(h).selected), (Vector.empty, Some(AuthType)), "the cursor stays at its place")
    h.press(Key.Ch('x'), Key.Ctrl('s'))
    assertEquals(http.requests.last.headers, Vector.empty)

  test("t and Enter on Auth change the auth; the request carries its Authorization header"):
    val http = client()
    val m = module(http)
    val h = choose(harness(m), "GET", "/store/inventory")
    h.press(Key.Ch('t'))
    assertEquals((ed(h).authKind, ed(h).fields), (AuthKind.Bearer, Vector(BaseUrl, AuthType, AuthToken)))
    h.press(Key.Ctrl('s'))
    assert(statusText(m.status(rest(h))).contains("✗ Not sent: The Bearer token is empty"))
    h.press(Key.End, Key.Enter)
    typeText(h, "abc").press(Key.Enter, Key.Ctrl('s'))
    assertEquals(http.requests.last.headers, Vector("Authorization" -> "Bearer abc"))
    h.press(Key.Up, Key.Enter)
    assertEquals((ed(h).authKind, ed(h).selected), (AuthKind.Basic, Some(AuthType)))
    h.press(Key.Down, Key.Enter)
    typeText(h, "Aladdin").press(Key.Enter, Key.Down, Key.Enter)
    typeText(h, "open sesame").press(Key.Enter, Key.F(9))
    assertEquals(http.requests.last.headers, Vector("Authorization" -> "Basic QWxhZGRpbjpvcGVuIHNlc2FtZQ=="))
    assert(screenText(h).contains("  Password •••••••••••"), screenText(h))
    assert(!screenText(h).contains("sesame"), "the password is masked")
    h.press(Key.Ch('t'), Key.Ctrl('s'))
    assertEquals((ed(h).authKind, http.requests.last.headers), (AuthKind.NoAuth, Vector.empty))
    h.press(Key.Ch('t'), Key.Ctrl('s'))
    assertEquals(http.requests.last.headers, Vector("Authorization" -> "Bearer abc"), "the token is kept")

  test("a request that can't be built is not sent; the status says why"):
    val http = client()
    val m = module(http)
    val h = choose(harness(m), "GET", "/pet/{petId}")
    val sent = http.requests.size
    h.press(Key.Ctrl('s'))
    assertEquals((http.requests.size, rest(h).sending), (sent, None))
    val view = m.status(rest(h))
    assertEquals(statusText(view).last, "✗ Not sent: Path parameter \"petId\" is required")
    assertEquals(view.lines.last.spans.head.role, Role.StatusError)

  test("snapshot at 80×24: a response with its status, duration, size and pretty-printed JSON"):
    val h = sendPet(harness(module(client(Map(s"$base/pet/10" -> Right(pet))))), "10")
    assertEquals(
      h.lines,
      Vector(
        "┌─ owl ─ [4] REST ───────────────────────────────────────────────────── 14:02 ─┐",
        "│Endpoints (7)              │ Swagger Petstore 1.0.7 · OpenAPI 3.0             │",
        "│pet                        │ ─────────────────────────────────────────────────│",
        "│ PUT    /pet  Update an e… │ GET    /pet/{petId}  Find pet by ID              │",
        "│ POST   /pet  Add a new p… │ Base URL     https://api.petstore.example.com/v3 │",
        "│ GET    /pet/findByStatus… │ Path petId * 10                                  │",
        "│→GET    /pet/{petId}  Fin… │ Auth         None                                │",
        "│ DELETE /pet/{petId}  Del… │ ── Response ───────────────────────── 1–5 of 16 ─│",
        "│store                      │ 200 OK · 42 ms · 1.2 KiB                         │",
        "│ GET    /store/inventory … │ → Headers (2)                                    │",
        "│default                    │ {                                                │",
        "│ GET    /health  Health c… │   \"id\": 10,                                      │",
        "│                           │   \"name\": \"doggie\",                              │",
        "│                           │   \"photoUrls\": [                                 │",
        "├──────────────────────────────┬───────────────────────────────────────────────┤",
        "│ Legend                       │ Target: localhost                             │",
        "│   [Alt+1] Files              │ ✓ Discovery: done · 1 spec found              │",
        "│   [Alt+2] Network            │                                               │",
        "│   [Alt+3] Processes          │                                               │",
        "│ → [Alt+4] REST               │                                               │",
        "├──────────────────────────────┴───────────────────────────────────────────────┤",
        "│ [Enter]Ed [Ctrl+S/F9]Se [a]Ad [x]Rm [t]Au [o]Re [Esc]Ba [r]Re [h]Ho [s]Ex    │",
        "│ [↑↓]Move [PgUp/PgDn]Pg [Home/End]End [Alt+1-4]Feat [Tab]Next [F1]Help [q]Quit│",
        "└──────────────────────────────────────────────────────────────────────────────┘"
      )
    )
    val screen = h.screen
    assertEquals(screen.styleAt(30, 8), Theme(Role.Http2xx), "the status code")
    assertEquals(screen.styleAt(37, 8), Theme(Role.Normal), "the duration")
    assertEquals(screen.styleAt(30, 5), Theme(Role.Selection), "the petId row")
    assertEquals(screen.styleAt(30, 7), Theme(Role.Border), "the rule")
    assertEquals(screen.styleAt(30, 9), Theme(Role.Heading), "the headers heading")

  test("the status code is shown in the role of its class"):
    val answers: Map[String, Either[String, HttpResponse]] =
      Map(1 -> 201, 2 -> 302, 3 -> 404, 4 -> 503).map((id, code) => s"$base/pet/$id" -> Right(response(code, "{}")))
    val h = harness(module(client(answers)))
    for (id, text, role) <- List(
        (1, "201 Created", Role.Http2xx),
        (2, "302 Found", Role.Http3xx),
        (3, "404 Not Found", Role.Http4xx),
        (4, "503 Service Unavailable", Role.Http5xx)
      )
    do
      sendPet(h, id.toString)
      assertEquals(right(h, 8), s"$text · 1 ms · 2 B")
      assertEquals(h.screen.styleAt(30, 8), Theme(role), text)

  test("while the request is on its way, Send is disabled and the status and the pane show Sending… with a spinner"):
    val m = module(client(Map(s"$base/pet/10" -> Right(pet))))
    val h = choose(harness(m), "GET", "/pet/{petId}")
    select(h, Path(0)).press(Key.Enter, Key.Ch('1'), Key.Ch('0'), Key.Enter)
    val (sending, cmds) = binding(m, rest(h), Key.Ctrl('s')).run(rest(h))
    assertEquals(jobs(cmds), List(RestFeature.SendJob))
    assert(!binding(m, sending, Key.Ctrl('s')).enabled, "no second request while one is on its way")
    assert(!binding(m, sending, Key.F(9)).enabled)
    assertEquals(statusText(m.status(sending)).last, s"${Spinner.frame(sending.tick)} Sending… GET $base/pet/10")
    val ticked = m.onTick(sending, WallClock(0L, 14, 3), active = true)._1
    assertNotEquals(Spinner.frame(ticked.tick), Spinner.frame(sending.tick))
    val buf = ScreenBuffer(80, 24)
    m.render(ticked, buf, Layout(80, 24).content)
    assertEquals(buf.lines(8).substring(30, 79).trim, s"${Spinner.frame(ticked.tick)} Sending…")

    val job = cmds.collectFirst { case Cmd.Start(_, j) => j }.getOrElse(fail("no job"))
    val done = SyncJobs.run(RestFeature.SendJob, job).foldLeft(ticked)((s, msg) => m.onMsg(s, msg)._1)
    assertEquals(done.sending, None)
    assertEquals(done.editor.flatMap(_.response.received).map(_.response.status), Some(200))
    val late = RestMsg.Responded(OpKey(specUrl, "GET", "/pet/{petId}"), Left("late"))
    assertEquals(m.onMsg(done, late)._1, done, "an answer nobody waits for is dropped")

  test("a failed send goes to the status and to the response pane"):
    val m = module(client(default = Left("cannot connect")))
    val h = choose(harness(m), "GET", "/store/inventory")
    h.press(Key.Ctrl('s'))
    assertEquals(statusText(m.status(rest(h))).last, "✗ Request failed: cannot connect")
    assertEquals(right(h, 7), "✗ Request failed: cannot connect")
    assertEquals(h.screen.styleAt(30, 7), Theme(Role.StatusError))
    assertEquals(ed(h).response.result, Some(Left("cannot connect")))
    val s = rest(h)
    val waiting = s.copy(sending = Some(Sending(s.editorKey.getOrElse(fail("no key")), HttpRequest.get(base))))
    val thrown = m.onMsg(waiting, JobFailed(RestFeature.SendJob, "boom"))._1
    assertEquals((thrown.sending, statusText(m.status(thrown)).last), (None, "✗ Request failed: boom"))

  test("only the latest response bodies are kept; an older one keeps its status and headers and can be sent again"):
    val m = module(client(Map(s"$base/pet/10" -> Right(pet))))
    val h = harness(m)
    for path <- List("/pet/findByStatus", "/store/inventory", "/health") do choose(h, "GET", path).press(Key.Ctrl('s'))
    sendPet(h, "10")
    val bodies = rest(h).editors.map((k, e) => k.path -> e.response.received.map(_.dropped))
    assertEquals(
      bodies,
      Map(
        "/pet/findByStatus" -> Some(true),
        "/store/inventory" -> Some(false),
        "/health" -> Some(false),
        "/pet/{petId}" -> Some(false)
      )
    )
    assertEquals(rest(h).kept.size, RestState.KeptResponses)
    val old = choose(h, "GET", "/pet/findByStatus")
    assertEquals(ed(old).response.received.map(r => (r.response.status, r.body.toVector)), Some((404, Vector.empty)))
    assert(screenText(old).contains("404 Not Found"), screenText(old))
    assert(screenText(old).contains(ResponseView.DroppedText), screenText(old))
    old.press(Key.Ctrl('s'))
    assertEquals(
      ed(old).response.received.map(_.body.toVector),
      Some(Vector("Not Found")),
      "sent again, the body is back"
    )
    assertEquals(rest(old).editor.map(_.endpoint.path), Some("/pet/findByStatus"))
    val inventory = rest(old).editors.collectFirst { case (k, e) if k.path == "/store/inventory" => e }
    assertEquals(inventory.flatMap(_.response.received).map(_.dropped), Some(true), "the oldest goes next")

  test("v shows and hides the response headers, which start collapsed"):
    val m = module(client(Map(s"$base/pet/10" -> Right(pet))))
    val h = choose(harness(m), "GET", "/pet/{petId}")
    h.press(Key.Ch('o'))
    assert(!binding(m, rest(h), Key.Ch('v')).enabled, "no response yet")
    h.press(Key.Ch('o'))
    sendPet(h, "10").press(Key.Ch('o'))
    assertEquals((right(h, 9), right(h, 10)), ("→ Headers (2)", "{"))
    h.press(Key.Ch('v'))
    assertEquals(
      (9 to 12).map(right(h, _)).toVector,
      Vector("▼ Headers (2)", "Content-Type: application/json", "X-Trace: abc", "{")
    )
    h.press(Key.Ch('v'))
    assertEquals(right(h, 9), "→ Headers (2)")

  test("↑↓, PgUp/PgDn and Home/End scroll the response while it has the focus"):
    val big = (1 to 40).mkString("[", ",", "]")
    val m = module(client(Map(s"$base/store/inventory" -> ok(big))))
    val h = choose(harness(m), "GET", "/store/inventory")
    h.press(Key.Ctrl('s'), Key.PageDown)
    assertEquals((ed(h).response.scroll, ed(h).selected), (0, Some(AuthType)), "the editor has the focus")
    h.press(Key.Ch('o'))
    def scroll = ed(h).response.scroll
    assertEquals(h.lines(6).substring(30, 79), "── → Response ─────────────────────── 1–6 of 43 ─")
    h.press(Key.PageDown)
    assertEquals((scroll, right(h, 8)), (6, "5,"))
    assert(h.lines(6).contains(" 7–12 of 43 "), h.lines(6))
    h.press(Key.Down)
    assertEquals(scroll, 7)
    h.press(Key.Up, Key.Up)
    assertEquals(scroll, 5)
    h.press(Key.PageUp, Key.Up)
    assertEquals(scroll, 0)
    h.press(Key.End)
    assertEquals((scroll, right(h, 13)), (37, "]"))
    h.press(Key.PageDown, Key.Down)
    assertEquals(scroll, 37, "not past the end")
    h.press(Key.Home)
    assertEquals((scroll, right(h, 8)), (0, "→ Headers (1)"))
    h.press(Key.End, Key.Ch('o'), Key.Ch('o'), Key.Ch('v'))
    assertEquals(scroll, 37, "opening the headers keeps the place")

  test("the body is edited in a text area: arrows, Enter for a new line; Ctrl+D keeps the text, Esc drops it"):
    val http = client()
    val m = module(http)
    val h = choose(harness(m), "PUT", "/pet")
    h.press(Key.End)
    assertEquals(ed(h).selected, Some(Body))
    h.press(Key.Enter)
    assertEquals(m.context(rest(h)), UiContext.TextField)
    assertEquals(right(h, 4), "Body · application/json · line 1 of 5")
    assertEquals(right(h, 6), "\"id\": 10,")
    h.press(Key.Down, Key.End, Key.Left, Key.Backspace, Key.Backspace, Key.Ch('7'), Key.End, Key.Enter)
    typeText(h, "\"q\": true,")
    assert(!h.quit, "q types in the body")
    assertEquals(right(h, 4), "Body · application/json · line 3 of 6")
    h.press(Key.Ctrl('d'))
    val edited = "{\n  \"id\": 7,\n  \"q\": true,\n  \"name\": \"doggie\",\n  \"photoUrls\": []\n}"
    assertEquals((m.context(rest(h)), ed(h).body), (UiContext.Detail, Some(edited)))
    assert(screenText(h).contains("""Body *   { "id": 7, "q": true,"""), screenText(h))
    val sent = http.requests.size
    h.press(Key.Enter, Key.Ch('x'), Key.Esc)
    assertEquals((ed(h).body, ed(h).editing, http.requests.size), (Some(edited), None, sent), "Esc drops the edit")

  test("Ctrl+S and F9 in the body keep the text and send the request in one press"):
    val http = client()
    val m = module(http)
    val h = choose(harness(m), "PUT", "/pet")
    h.press(Key.End, Key.Enter, Key.Ch('x'), Key.Ctrl('s'))
    assertEquals(ed(h).editing, None)
    val req = http.requests.last
    assertEquals(
      (req.method, req.body.map(_.take(2)), req.headers),
      ("PUT", Some("x{"), Vector("Content-Type" -> "application/json"))
    )
    val sent = http.requests.size
    h.press(Key.Enter, Key.Delete, Key.F(9))
    assertEquals((ed(h).body.map(_.take(1)), ed(h).editing), (Some("{"), None))
    assertEquals((http.requests.size, http.requests.last.body.map(_.take(1))), (sent + 1, Some("{")), "F9 sends too")
    h.press(Key.Enter)
    val sending = rest(h).copy(sending = Some(Sending(rest(h).editorKey.getOrElse(fail("no key")), req)))
    assert(!binding(m, sending, Key.Ctrl('s')).enabled, "no second request while one is on its way")

  test("a paste into the body keeps its newlines but never sends; one into a field never closes it"):
    val http = client()
    val m = module(http)
    val h = choose(harness(m), "PUT", "/pet")
    val sent = http.requests.size
    h.press(Key.End, Key.Enter)
    h.press(Key.Paste(List(Key.Ch('a'), Key.Enter, Key.Ch('b'), Key.Ctrl('s'), Key.F(9), Key.Ctrl('d'), Key.Esc)))
    assertEquals((m.context(rest(h)), http.requests.size), (UiContext.TextField, sent))
    h.press(Key.Ctrl('d'))
    assertEquals(ed(h).body.map(_.take(4)), Some("a\nb{"))
    val json = "{\n  \"a\": {\n    \"b\": 1\n  }\n}"
    h.press(Key.Enter)
    h.press(Key.Paste(json.map(c => if c == '\n' then Key.Enter else Key.Ch(c)).toList), Key.Ctrl('d'))
    assertEquals(ed(h).body.map(_.take(json.length)), Some(json), "pasted lines keep their indentation")
    h.press(Key.Home, Key.Enter, Key.End)
    h.press(Key.Paste(List(Key.Ch('/'), Key.Enter, Key.Ch('s'), Key.Ch('x'), Key.Enter)))
    assertEquals(m.context(rest(h)), UiContext.TextField)
    assertEquals((rest(h).dialog, http.requests.size), (None, sent), "no export prompt, nothing sent")

  test("o moves the focus between the editor and the response; Esc goes back a step"):
    val m = module(client())
    val h = choose(harness(m), "GET", "/pet/{petId}")
    h.press(Key.Ch('o'))
    assertEquals((rest(h).focus, m.context(rest(h))), (RestFocus.Response, UiContext.Detail))
    assert(h.lines(7).contains("─ → Response ─"), h.lines(7))
    assertEquals(h.screen.styleAt(30, 5), Theme(Role.Normal), "no selection in the editor")
    h.press(Key.Ch('o'))
    assertEquals(rest(h).focus, RestFocus.Editor)
    h.press(Key.Ch('o'), Key.Esc)
    assertEquals(rest(h).focus, RestFocus.Editor)
    h.press(Key.Esc)
    assertEquals(rest(h).focus, RestFocus.Tree)

  test("Ctrl+S and F9 send the request of the chosen endpoint from the endpoint tree, which keeps the focus"):
    val http = client(Map(s"$base/store/inventory" -> Right(pet)))
    val m = module(http)
    val h = harness(m).press(Key.Enter)
    assertEquals(rest(h).focus, RestFocus.Tree)
    assert(!binding(m, rest(h), Key.Ctrl('s')).enabled, "no endpoint chosen yet")
    MenuCheck.assertComplete(m, rest(h))
    choose(h, "GET", "/store/inventory").press(Key.Esc, Key.Home)
    assertEquals(rest(h).focus, RestFocus.Tree)
    assert(!rest(h).selectedOp.exists(_.path == "/store/inventory"), rest(h).selectedOp)
    assert(binding(m, rest(h), Key.Ctrl('s')).enabled)
    MenuCheck.assertComplete(m, rest(h))
    h.press(Key.Ctrl('s'))
    assertEquals(http.requests.last, HttpRequest("GET", s"$base/store/inventory", Vector.empty, None))
    assertEquals(rest(h).focus, RestFocus.Tree)
    assert(ed(h).response.received.isDefined, ed(h).response)
    val sent = http.requests.size
    h.press(Key.F(9))
    assertEquals(http.requests.size, sent + 1, "F9 sends too")

  test("each endpoint keeps its editor until the target changes; a changed endpoint starts afresh"):
    val m = module(client())
    val h = choose(harness(m), "GET", "/pet/{petId}")
    select(h, Path(0)).press(Key.Enter, Key.Ch('4'), Key.Ch('2'), Key.Enter)
    choose(h, "DELETE", "/pet/{petId}")
    assertEquals(ed(h).text(Path(0)), "")
    choose(h, "GET", "/pet/{petId}")
    assertEquals(ed(h).text(Path(0)), "42")
    h.press(Key.Esc, Key.Esc)
    choose(h, "GET", "/pet/{petId}")
    assertEquals(ed(h).text(Path(0)), "42", "closing the spec keeps it")
    h.press(Key.Ch('r'))
    assertEquals((rest(h).focus, ed(h).text(Path(0))), (RestFocus.Editor, "42"), "the reloaded spec is the same")

    val s = rest(h)
    val spec = s.open.getOrElse(fail("no spec")).spec
    val changed = spec.copy(endpoints = spec.endpoints.map: e =>
      if e.method == "GET" && e.path == "/pet/{petId}" then e.copy(summary = Some("Changed")) else e)
    val reloaded = m.onMsg(s.copy(reloading = true), RestMsg.SpecReloaded(specUrl, Right(changed)))._1
    assertEquals(reloaded.editor.map(e => (e.text(Path(0)), e.endpoint.summary)), Some(("", Some("Changed"))))

    h.press(Key.Ch('h'), Key.Enter)
    assertEquals(rest(h).editors, Map.empty, "a new target")

  test("a reload keeps the editor of an endpoint whose schemas share refs 2^40 ways, without walking every use"):
    // S40 = allOf [S39, S39], S39 = allOf [S38, S38], ...: comparing the schemas with == would take 2^40 steps
    val levels = (1 to 40).map(i =>
      s"\"S$i\": {\"allOf\": [{\"$$ref\": \"#/components/schemas/S${i - 1}\"}, {\"$$ref\": \"#/components/schemas/S${i - 1}\"}]}"
    )
    val deep = s"""{"openapi": "3.0.3", "info": {"title": "Deep", "version": "1"}, "paths": {"/deep/{id}": {"get": {
      "parameters": [{"name": "id", "in": "path", "required": true, "schema": {"type": "string"}}],
      "responses": {"200": {"description": "ok",
        "content": {"application/json": {"schema": {"$$ref": "#/components/schemas/S40"}}}}}}}},
      "components": {"schemas": {${levels.mkString(",")}, "S0": {"type": "string"}}}}"""
    val m = module(FakeHttpClient(Map(specUrl -> ok(deep)), Right(FakeHttpClient.notFound)))
    val h = choose(harness(m), "GET", "/deep/{id}")
    select(h, Path(0)).press(Key.Enter, Key.Ch('7'), Key.Enter)
    h.press(Key.Ch('r'))
    assertEquals((rest(h).focus, ed(h).text(Path(0))), (RestFocus.Editor, "7"))

  test("the menu is complete in the editor, field, body, header and response contexts"):
    val m = module(client(Map(s"$base/pet/1" -> Right(pet))))
    val h = choose(harness(m), "DELETE", "/pet/{petId}")
    val editor = rest(h)
    select(h, Header(0))
    val onHeader = rest(h)
    h.press(Key.Up, Key.Enter)
    val field = rest(h)
    h.press(Key.Ch('1'), Key.Enter, Key.Ch('a'))
    val header = rest(h)
    h.press(Key.Esc, Key.Ch('o'))
    val noResponse = rest(h)
    h.press(Key.Ctrl('s'))
    val response = rest(h)
    val sending = binding(m, response, Key.Ctrl('s')).run(response)._1
    choose(h, "POST", "/pet")
    h.press(Key.End, Key.Enter)
    val body = rest(h)
    val states = List(editor, onHeader, field, header, noResponse, response, sending, body)
    assertEquals(
      states.map(m.context),
      List(
        UiContext.Detail,
        UiContext.Detail,
        UiContext.TextField,
        UiContext.TextField,
        UiContext.Detail,
        UiContext.Detail,
        UiContext.Detail,
        UiContext.TextField
      )
    )
    for s <- states; width <- List(80, 100, 120) do MenuCheck.assertComplete(m, s, width)

  test("the help lists the keys of the editor, the fields, the body, the header dialog and the response"):
    val help = module(client()).help
    for row <- List(
        "Enter" -> "Editor: edit the selected field; on Auth, change the kind",
        "Ctrl+S F9" -> "Send the request of the editor",
        "a" -> "Editor: add a header",
        "x" -> "Editor: remove the selected header",
        "t" -> "Editor: change the auth: none, Bearer token or Basic",
        "o" -> "Editor: go to the response, to scroll it",
        "Enter" -> "Field: keep the new value",
        "Esc" -> "Field: close without changes",
        "Ctrl+S F9" -> "Body: keep the text and send the request",
        "Ctrl+D" -> "Body: stop editing, keeping the text",
        "Esc" -> "Body: close without changes",
        "Enter" -> "Body: start a new line",
        "← → ↑ ↓" -> "Body: move the cursor",
        "Enter" -> "Header: add the header or keep the changes",
        "↑ Shift+Tab ↓ Tab" -> "Header: go to the name or the value",
        "o" -> "Response: go back to the request editor",
        "Esc" -> "Response: go back to the request editor",
        "v" -> "Response: show or hide the headers",
        "PgUp PgDn" -> "Response: scroll by a page"
      )
    do assert(help.contains(row), s"$row missing from ${help.mkString("\n")}")
