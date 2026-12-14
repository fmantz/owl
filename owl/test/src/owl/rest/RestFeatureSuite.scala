// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.app.*
import owl.net.TrafficSource
import owl.rest.DiscoveryMsg.*
import owl.rest.openapi.{ApiSpec, OpenApiParser, SpecLoader}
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
import owl.testkit.FakeHttpClient.ok
import owl.testkit.TempDirs.withTempDir
import owl.ui.{Key, Role, StatusLevel, Theme}
import owl.ui.widgets.{LineFit, StatusView}

class RestFeatureSuite extends munit.FunSuite:
  private val petstoreText = Fixtures.read("openapi/petstore-3.0.json")
  private val petstore31Text = Fixtures.read("openapi/petstore-3.1.json")
  private val url8080 = "http://localhost:8080/openapi.json"
  private val url3000 = "http://localhost:3000/openapi.json"

  private def parse(text: String, url: String): ApiSpec =
    SpecLoader.load(text, url).flatMap(OpenApiParser.parse(_, Some(url))).fold(fail(_), identity)

  private val petstore = parse(petstoreText, url8080)
  private val spec8080 = DiscoveredSpec("localhost", 8080, url8080, "Swagger Petstore", "1.0.7", petstore)
  private val spec3000 =
    DiscoveredSpec("localhost", 3000, url3000, "Petstore 3.1", "2.0.0", parse(petstore31Text, url3000))

  /** Serves Swagger Petstore 1.0.7 on localhost:8080 and Petstore 3.1 on localhost:3000 and 127.0.0.1:3000. */
  private def client(): FakeHttpClient = FakeHttpClient(
    Map(
      url8080 -> ok(petstoreText),
      url3000 -> ok(petstore31Text),
      "http://127.0.0.1:3000/openapi.json" -> ok(petstore31Text)
    )
  )

  /** Localhost listens on 8080, 9090 (without a spec) and 3000. */
  private val localhost = FakeTrafficSource.tcp(("0100007F", 8080), ("00000000", 9090), ("0100007F", 3000))

  private def module(
      http: HttpClient = client(),
      traffic: TrafficSource = localhost,
      host: Option[String] = None,
      cwd: os.Path = os.root / "nonexistent"
  ): RestFeature =
    RestFeature(http, FakeProber(Map.empty), traffic, host, cwd, ExportTarget.default, h => Left(s"no lookup of $h"))

  /** The app with `m` as REST and a fake Files. */
  private def harness(
      m: RestFeature,
      cols: Int = 100,
      rows: Int = 30,
      runJobs: Boolean = true,
      active: FeatureId = FeatureId.Rest
  ): AppHarness =
    AppHarness.of(Features.modules(FakeFeature(FeatureId.Files), rest = m), cols, rows, active, runJobs)

  /** The app with `m` shown after its first tick, which ran discovery. */
  private def discovered(m: RestFeature, cols: Int = 100, rows: Int = 30): AppHarness =
    harness(m, cols, rows).tick(14, 2)

  private def rest(h: AppHarness): RestState = h.featureState[RestState](FeatureId.Rest)

  private def jobs(cmds: Seq[Cmd]): List[String] = cmds.toList.collect {
    case Cmd.Start(key, _) => key
    case Cmd.Cancel(key)   => s"cancel:$key"
  }

  private def binding(m: RestFeature, s: RestState, key: Key): Binding[RestState] =
    m.bindings(s).find(_.keys.contains(key)).getOrElse(fail(s"no binding for $key"))

  private def statusText(view: StatusView): Vector[String] = view.lines.map(_.text)

  private def tree(s: RestState): Vector[String] = s.treeRows.map:
    case TreeRow.Tag(name) => s"# $name"
    case TreeRow.Op(e)     => s"${e.method} ${e.path}"

  /** The value and the error of the open prompt. */
  private def prompt(s: RestState): (String, Option[String]) = s.dialog match
    case Some(RestDialog.TargetPrompt(form))    => (form.values.head, form.error)
    case Some(RestDialog.ExportPrompt(_, form)) => (form.values.head, form.error)
    case other                                  => fail(s"no prompt open: $other")

  /** Deletes the text of the prompt and types `text`. */
  private def retype(h: AppHarness, text: String): Unit =
    h.press((List(Key.End) ++ List.fill(40)(Key.Backspace) ++ text.map(Key.Ch(_)))*)

  private def screenText(h: AppHarness): String = h.lines.mkString("\n")

  test("discovery starts on the first tick the feature is shown and never again by itself"):
    val m = module()
    val (s0, init) = m.init
    assertEquals((init, s0.phase, s0.target), (Nil, DiscoveryPhase.Waiting, Target.default))
    val now = WallClock(0L, 14, 2)
    assertEquals(m.onTick(s0, now, active = false)._2, Nil)
    val (s1, start) = m.onTick(s0, now, active = true)
    assertEquals((jobs(start), s1.phase), (List(Discovery.JobKey), DiscoveryPhase.Running))
    assertEquals(m.onTick(s1, now, active = true)._2, Nil, "not while it runs")
    val done = m.onMsg(s1, DiscoveryDone(0, Some("none")))._1
    assertEquals(m.onTick(done, now, active = true)._2, Nil, "not once it is done")

    val h = harness(module(), active = FeatureId.Files)
    h.tick(14, 2)
    assertEquals(rest(h).phase, DiscoveryPhase.Waiting, "REST was not shown")
    h.press(Key.Alt('4')).tick(14, 3)
    assertEquals((rest(h).phase, rest(h).specs.size), (DiscoveryPhase.Done, 2))
    assertEquals(statusText(m.status(s0)).take(2), Vector("Target: localhost", "Discovery: starting…"))

  test("the specs found are listed sorted by host and port, with the progress in the status"):
    val m = module()
    val h = harness(m, 120, 40, runJobs = false).tick(14, 2)
    assertEquals(h.commands.collect { case AppCmd.Start(FeatureId.Rest, key, _) => key }, List(Discovery.JobKey))
    def send(msgs: FeatureMsg*) = h.send(msgs.map(Event.Msg(FeatureId.Rest, _))*)
    send(DiscoveryProgress(0, 3), SpecFound(spec8080), DiscoveryProgress(1, 3))
    val running = m.status(rest(h))
    assertEquals(statusText(running), Vector("Target: localhost", "Discovery: running · 1 spec found"))
    assertEquals(running.progress, Some((1L, 3L, "Discovery")))
    send(SpecFound(spec3000), DiscoveryProgress(3, 3), DiscoveryDone(2, None))
    val s = rest(h)
    assertEquals(s.specs.map(_.label), Vector(spec3000.label, spec8080.label))
    assertEquals(s.cursor.selected, 1, "the spec selected first stays selected")
    assertEquals(statusText(m.status(s)), Vector("Target: localhost", "✓ Discovery: done · 2 specs found"))
    assertEquals(m.status(s).progress, None)
    assert(h.lines(2).contains("localhost:3000 – Petstore 3.1 2.0.0"), h.lines(2))
    assert(h.lines(3).contains("localhost:8080 – Swagger Petstore 1.0.7"), h.lines(3))
    send(SpecFound(spec3000))
    assertEquals(rest(h).specs.size, 2, "messages after the end are ignored")

    val real = rest(discovered(module()))
    assertEquals(real.specs.map(_.label), Vector(spec3000.label, spec8080.label))
    assertEquals((real.probed, real.probes), (3, 3))

  test("without a spec the status and the list say why"):
    val m = module(traffic = FakeTrafficSource.tcp())
    val h = discovered(m)
    val view = m.status(rest(h))
    assertEquals(
      statusText(view),
      Vector("Target: localhost", "✗ No OpenAPI spec found on localhost", "No listening TCP ports on localhost")
    )
    assertEquals(view.lines(1).spans.head.role, Role.StatusError)
    assert(screenText(h).contains("localhost. Press [r] to search"), screenText(h))
    assert(!binding(m, rest(h), Key.Enter).enabled, "nothing to select")

  test("Enter opens the endpoint tree grouped by tag and chooses an endpoint; Esc goes back"):
    val m = module()
    val h = discovered(m)
    h.press(Key.Down, Key.Enter)
    val opened = rest(h)
    assertEquals(
      (opened.open.map(_.url), opened.focus, m.context(opened)),
      (Some(url8080), RestFocus.Tree, UiContext.List)
    )
    assertEquals(
      tree(opened),
      Vector(
        "# pet",
        "PUT /pet",
        "POST /pet",
        "GET /pet/findByStatus",
        "GET /pet/{petId}",
        "DELETE /pet/{petId}",
        "# store",
        "GET /store/inventory",
        "# default",
        "GET /health"
      )
    )
    assertEquals(opened.tree.selected, 1, "the first endpoint, not its tag")
    h.press(Key.Up)
    assertEquals(rest(h).tree.selected, 1)
    h.press(Key.Down, Key.Down, Key.Down, Key.Down, Key.Down)
    assertEquals(rest(h).selectedOp.map(_.path), Some("/store/inventory"), "the cursor skips the store heading")
    h.press(Key.Enter)
    val chosen = rest(h)
    assertEquals(
      (chosen.endpoint.map(e => s"${e.method} ${e.path}"), chosen.focus, m.context(chosen)),
      (Some("GET /store/inventory"), RestFocus.Editor, UiContext.Detail)
    )
    assert(screenText(h).contains("No response yet: [Ctrl+S] sends the request"), screenText(h))
    h.press(Key.Esc)
    assertEquals((rest(h).focus, rest(h).endpoint.map(_.path)), (RestFocus.Tree, Some("/store/inventory")))
    h.press(Key.Esc)
    val back = rest(h)
    assertEquals((back.open, back.endpoint, back.focus), (None, None, RestFocus.Specs))
    assertEquals(back.cursor.selected, 1, "the spec that was open is selected")

  test("h: an invalid target is shown in the prompt, a valid one starts discovery on it"):
    val http = client()
    val m = module(http = http)
    val h = discovered(m)
    h.press(Key.Down, Key.Enter, Key.Ch('h'))
    assertEquals((m.context(rest(h)), prompt(rest(h))), (UiContext.TextField, ("localhost", None)))
    retype(h, "foo bar")
    h.press(Key.Enter)
    assertEquals(prompt(rest(h)), ("foo bar", Some("\"foo bar\" is not a valid host name")))
    assert(screenText(h).contains("✗ \"foo bar\" is not a valid host name"), screenText(h))
    assertEquals(rest(h).phase, DiscoveryPhase.Done, "nothing started")
    retype(h, "127.0.0.1:3000")
    h.press(Key.Enter)
    val s = rest(h)
    assertEquals(
      (s.dialog, s.target, s.open, s.focus),
      (None, Target.Host("127.0.0.1", Some(3000)), None, RestFocus.Specs)
    )
    assertEquals(s.specs.map(_.label), Vector("127.0.0.1:3000 – Petstore 3.1 2.0.0"))
    assertEquals(statusText(m.status(s)).head, "Target: 127.0.0.1:3000")
    assert(http.urls.contains("http://127.0.0.1:3000/openapi.json"), http.urls)

    val sent = http.urls.size
    h.press(Key.Ch('h'), Key.Ch('x'), Key.Esc)
    assertEquals((rest(h).dialog, rest(h).target, http.urls.size), (None, s.target, sent), "Esc changes nothing")

  test("--host sets the target; an invalid one keeps localhost and shows the error until a target is entered"):
    assertEquals(module(host = Some("API.local:8080")).init._1.target, Target.Host("api.local", Some(8080)))
    val m = module(host = Some("a b"))
    val bad = m.init._1
    val error = "--host: \"a b\" is not a valid host name"
    assertEquals((bad.target, bad.inputError), (Target.default, Some(error)))
    assert(statusText(m.status(bad)).contains(s"✗ $error"), statusText(m.status(bad)))
    val h = discovered(m)
    h.press(Key.Ch('h'), Key.Enter)
    assertEquals(rest(h).inputError, None)

  test("export: the default name is proposed, an existing file needs a confirmation, c cancels"):
    withTempDir: cwd =>
      val m = module(cwd = cwd)
      val h = discovered(m)
      val file = cwd / "swagger-petstore-api.md"
      h.press(Key.Down, Key.Ch('s'))
      assertEquals((m.context(rest(h)), prompt(rest(h))), (UiContext.TextField, ("swagger-petstore-api.md", None)))
      h.press(Key.Enter)
      assertEquals(os.read(file), MarkdownExport.render(petstore))
      assertEquals(rest(h).dialog, None)
      assertEquals(
        m.status(rest(h)).lines.takeRight(2).map(l => (l.text, l.fit)),
        Vector(("✓ Exported to", LineFit.Cut()), (file.toString, LineFit.Wrap)),
        "the path wraps below the text"
      )

      os.write.over(file, "old")
      h.press(Key.Ch('s'), Key.Enter)
      assertEquals(m.context(rest(h)), UiContext.Dialog)
      assert(screenText(h).contains("Overwrite \"swagger-petstore-api.md\"?"), screenText(h))
      assert(screenText(h).contains("[o] OK  [c] Cancel"), screenText(h))
      h.press(Key.Ch('c'))
      assertEquals((os.read(file), rest(h).dialog), ("old", None))
      assert(statusText(m.status(rest(h))).contains("Export cancelled"), statusText(m.status(rest(h))))
      h.press(Key.Ch('s'), Key.Enter, Key.Esc)
      assertEquals((os.read(file), rest(h).dialog), ("old", None), "Esc cancels too")
      h.press(Key.Ch('s'), Key.Enter, Key.Ch('o'))
      assertEquals(os.read(file), MarkdownExport.render(petstore))
      assert(statusText(m.status(rest(h))).contains(file.toString), statusText(m.status(rest(h))))

      h.press(Key.Ch('s'))
      retype(h, "a/b")
      h.press(Key.Enter)
      assertEquals(prompt(rest(h))._2, Some("File name must not contain / or \\"))
      retype(h, "notes")
      h.press(Key.Enter)
      assert(os.isFile(cwd / "notes.md"))

      h.press(Key.Up, Key.Enter, Key.Ch('s'))
      assertEquals(prompt(rest(h))._1, "petstore-3-1-api.md", "the open spec is exported")
      val busy = m.onMsg(rest(h), RestMsg.ExportExists(petstore, file))._1
      assertEquals(busy.dialog, rest(h).dialog, "no confirmation over another dialog")
      assert(statusText(m.status(busy)).contains("! Not exported: \"swagger-petstore-api.md\" exists"))

  /** Opens the prompt of the export on the petstore spec of `h` and confirms it, leaving `h` at the prompt: the state
    * after that, and the job, which has not run.
    */
  private def startedExport(m: RestFeature, h: AppHarness): (RestState, Cmd.Start) =
    h.press(Key.Down, Key.Ch('s'))
    val (started, cmds) = binding(m, rest(h), Key.Enter).run(rest(h))
    cmds match
      case List(start: Cmd.Start) => (started, start)
      case other                  => fail(s"no job started: $other")

  /** A job context that turns cancelled at the check after `checks` earlier ones, and collects the messages. */
  private final class CancelledAfter(checks: Int) extends JobContext:
    private var seen = 0
    val msgs = Vector.newBuilder[FeatureMsg]
    def emit(msg: FeatureMsg): Unit = msgs += msg
    def isCancelled: Boolean =
      seen += 1
      seen > checks

  test("export: the status shows it running, s stops it, and the messages of its end clear it"):
    withTempDir: cwd =>
      val m = module(cwd = cwd)
      val h = discovered(m)
      val (started, start) = startedExport(m, h)
      val endpoints = petstore.endpoints.size
      assertEquals(start.key, RestFeature.ExportJob)
      assertEquals(started.exporting, Some((0, endpoints)))
      assert(statusText(m.status(started)).exists(_.endsWith(s"Exporting… 0 of $endpoints endpoints")))

      val stop = binding(m, started, Key.Ch('s'))
      assertEquals((stop.label, stop.enabled), ("Stop", true))
      MenuCheck.assertComplete(m, started, 80)
      val (stopped, cancel) = stop.run(started)
      assertEquals(jobs(cancel), List(s"cancel:${RestFeature.ExportJob}"))
      assertEquals(stopped.exporting, None)
      assert(statusText(m.status(stopped)).contains("Export stopped"), statusText(m.status(stopped)))
      assertEquals(m.onMsg(stopped, RestMsg.ExportProgress(1, 9))._1.exporting, None, "not after the stop")

      val moved = m.onMsg(started, RestMsg.ExportProgress(1, 9))._1
      assertEquals(moved.exporting, Some((1, 9)))
      assert(statusText(m.status(moved)).exists(_.endsWith("Exporting… 1 of 9 endpoints")))
      val file = cwd / "x.md"
      for msg <- List(
          RestMsg.Exported(file, complete = true),
          RestMsg.ExportExists(petstore, file),
          RestMsg.ExportFailed("no"),
          JobFailed(RestFeature.ExportJob, "no")
        )
      do assertEquals(m.onMsg(moved, msg)._1.exporting, None, msg)

  test("export: a cut document is reported as a warning with the path"):
    val m = module()
    val file = os.root / "x.md"
    val cut = m.onMsg(m.init._1, RestMsg.Exported(file, complete = false))._1
    assertEquals(cut.note, Some(RestNote(StatusLevel.Warn, "Exported, but cut at 256.0 MiB, to", Some(file.toString))))

  test("export: a job cancelled while it writes leaves no file, keeps an existing one and reports nothing"):
    withTempDir: cwd =>
      val m = module(cwd = cwd)
      val h = discovered(m)
      val (_, start) = startedExport(m, h)
      val ctx = CancelledAfter(2)
      start.job(ctx)
      assertEquals(os.list(cwd), IndexedSeq.empty[os.Path], "neither the file nor a temporary one")
      assertEquals(ctx.msgs.result(), Vector.empty[FeatureMsg])

      val file = cwd / "swagger-petstore-api.md"
      os.write(file, "old")
      h.press(Key.Esc)
      val done = m.onMsg(rest(h), RestMsg.ExportExists(petstore, file))._1
      val (_, cmds) = binding(m, done, Key.Ch('o')).run(done)
      cmds.collect { case Cmd.Start(_, job) => job(CancelledAfter(2)) }
      assertEquals(os.list(cwd), IndexedSeq(file))
      assertEquals(os.read(file), "old")

  test("export: a job that is not cancelled reports the file as complete"):
    withTempDir: cwd =>
      val m = module(cwd = cwd)
      val h = discovered(m)
      val (_, start) = startedExport(m, h)
      val ctx = CancelledAfter(Int.MaxValue)
      start.job(ctx)
      val file = cwd / "swagger-petstore-api.md"
      assertEquals(ctx.msgs.result().last, RestMsg.Exported(file, complete = true): FeatureMsg)
      assertEquals(os.read(file), MarkdownExport.render(petstore))

  test("export at 80×24: the whole path shows, and the discovery and the target make room for a long one"):
    withTempDir: tmp =>
      val area = Layout(80, 24).status
      def statusRows(cwd: os.Path) =
        os.makeDir.all(cwd)
        val h = discovered(module(cwd = cwd), 80, 24)
        h.press(Key.Down, Key.Ch('s'), Key.Enter)
        h.lines.slice(area.y, area.bottom).map(_.substring(area.x, area.right).trim).filter(_.nonEmpty)
      def pathRows(cwd: os.Path) = (cwd / "swagger-petstore-api.md").toString.grouped(area.w).toVector

      val short = tmp / "p"
      assertEquals(
        statusRows(short),
        Vector("Target: localhost", "✓ Discovery: done · 2 specs found", "✓ Exported to") ++ pathRows(short)
      )
      val long = tmp / ("d" * (area.w * 4 - tmp.toString.length - "/swagger-petstore-api.md/".length))
      assertEquals(pathRows(long).size, 4)
      assertEquals(statusRows(long), "✓ Exported to" +: pathRows(long))

  test("s is dimmed while there is no spec"):
    val m = module(traffic = FakeTrafficSource.tcp())
    val h = harness(m)
    def exportLabel = h.screen.styleAt(h.lines(27).indexOf("[s]") + 3, 27)
    assert(!binding(m, rest(h), Key.Ch('s')).enabled)
    assertEquals(exportLabel, Theme(Role.MenuLabelDim))
    h.press(Key.Ch('s'))
    assertEquals(rest(h).dialog, None)
    h.tick(14, 2)
    assertEquals((rest(h).phase, exportLabel), (DiscoveryPhase.Done, Theme(Role.MenuLabelDim)), "nothing found")
    val found = discovered(module())
    assertEquals(found.screen.styleAt(found.lines(27).indexOf("[s]") + 3, 27), Theme(Role.MenuLabel))

  test("r runs discovery again and reloads the open spec, keeping the tree and the chosen endpoint"):
    val http = client()
    val m = module(http = http)
    val h = discovered(m)
    h.press(Key.Down, Key.Enter, Key.Down, Key.Down, Key.Down, Key.Enter)
    assertEquals(rest(h).endpoint.map(_.path), Some("/pet/{petId}"))
    val fetched = http.urls.count(_ == url8080)
    h.press(Key.Ch('r'))
    val s = rest(h)
    assertEquals(http.urls.count(_ == url8080), fetched + 1, "discovery alone")
    assertEquals(
      (s.open.map(_.url), s.endpoint.map(_.path), s.focus),
      (Some(url8080), Some("/pet/{petId}"), RestFocus.Editor)
    )
    assertEquals((s.specs.size, s.reloading), (2, false))
    assert(statusText(m.status(s)).contains("✓ Spec reloaded"), statusText(m.status(s)))

    val (_, cmds) = Slot(m, s).onKey(Key.Ch('r'))
    assertEquals(jobs(cmds), List(Discovery.JobKey))
    val replaced = m.onMsg(s.copy(reloading = true), RestMsg.SpecReloaded(url8080, Right(spec3000.spec)))._1
    assertEquals(
      (replaced.open.map(_.title), replaced.endpoint, replaced.focus),
      (Some("Petstore 3.1"), None, RestFocus.Tree)
    )
    assert(replaced.selectedOp.isDefined, replaced.tree)
    val failed = m.onMsg(s.copy(reloading = true), RestMsg.SpecReloaded(url8080, Left("boom")))._1
    assertEquals((failed.open, failed.reloading), (s.open, false))
    assert(statusText(m.status(failed)).contains("✗ Reload failed: boom"), statusText(m.status(failed)))

  test("r takes the open spec from discovery, and fetches it by itself only if discovery does not find it"):
    val m = module()
    val h = discovered(m)
    h.press(Key.Down, Key.Enter)
    val s = rest(h)
    assertEquals(s.open.map(_.url), Some(url8080))
    val r = Key.Ch('r')
    val (running, started) = binding(m, s, r).run(s)
    assertEquals((jobs(started), running.reloading), (List(Discovery.JobKey), true))

    val (other, otherCmds) = m.onMsg(running, SpecFound(spec3000))
    assertEquals((otherCmds, other.reloading), (Nil, true), "another spec")
    assert(other.open.exists(_.spec eq s.open.get.spec))

    val fresh = spec8080.copy(spec = parse(petstoreText, url8080))
    val (found, foundCmds) = m.onMsg(other, SpecFound(fresh))
    assertEquals((foundCmds, found.reloading), (Nil, false))
    assert(found.open.exists(_.spec eq fresh.spec), "the open spec is the one discovery parsed")
    assert(found.specs.exists(_.spec eq fresh.spec), "and the list holds no other tree")
    assert(statusText(m.status(found)).contains("✓ Spec reloaded"), statusText(m.status(found)))
    assertEquals(m.onMsg(found, DiscoveryDone(2, None))._2, Nil, "nothing left to fetch")

    val (over, overCmds) = m.onMsg(other, DiscoveryDone(1, None))
    assertEquals((jobs(overCmds), over.reloading, over.phase), (List(RestFeature.ReloadJob), true, DiscoveryPhase.Done))
    val (crashed, crashedCmds) = m.onMsg(other, JobFailed(Discovery.JobKey, "boom"))
    assertEquals((jobs(crashedCmds), crashed.discoveryError), (List(RestFeature.ReloadJob), Some("boom")))
    assertEquals(
      jobs(binding(m, over, r).run(over)._2),
      List(s"cancel:${RestFeature.ReloadJob}", Discovery.JobKey),
      "r again replaces the fetch"
    )

    val closed = binding(m, other, Key.Esc).run(other)._1
    assertEquals(m.onMsg(closed, DiscoveryDone(1, None))._2, Nil, "the spec was closed")

    val empty = module(http = FakeHttpClient(Map.empty))
    val (gone, _) = SyncJobs.settle(empty, empty.onMsg(running, DiscoveryDone(0, None)))
    assertEquals((gone.open, gone.reloading), (s.open, false))
    val failure = s"✗ Reload failed: $url8080: HTTP 404"
    assert(statusText(empty.status(gone)).contains(failure), statusText(empty.status(gone)))

  test("snapshot at 120×40: the endpoint tree with a chosen endpoint and its request editor"):
    val h = discovered(module(), 120, 40)
    h.press(Key.Down, Key.Enter, Key.Down, Key.Down, Key.Down, Key.Enter, Key.Esc, Key.Down)
    assertEquals(
      h.lines,
      Vector(
        "┌─ owl ─ [4] REST ───────────────────────────────────────────────────────────────────────────────────────────── 14:02 ─┐",
        "│Endpoints (7)                            │ Swagger Petstore 1.0.7 · OpenAPI 3.0                                       │",
        "│pet                                      │ ───────────────────────────────────────────────────────────────────────────│",
        "│ PUT    /pet  Update an existing pet     │ GET    /pet/{petId}  Find pet by ID                                        │",
        "│ POST   /pet  Add a new pet to the store │ Base URL     https://api.petstore.example.com/v3                           │",
        "│ GET    /pet/findByStatus  Finds pets b… │ Path petId * (required)                                                    │",
        "│→GET    /pet/{petId}  Find pet by ID     │ Auth         None                                                          │",
        "│ DELETE /pet/{petId}  Deletes a pet      │ ── Response ───────────────────────────────────────────────────────────────│",
        "│store                                    │ No response yet: [Ctrl+S] sends the request                                │",
        "│ GET    /store/inventory  Returns pet i… │                                                                            │",
        "│default                                  │                                                                            │",
        "│ GET    /health  Health check            │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "│                                         │                                                                            │",
        "├──────────────────────────────┬───────────────────────────────────────────────────────────────────────────────────────┤",
        "│ Legend                       │ Target: localhost                                                                     │",
        "│   [Alt+1] Files              │ ✓ Discovery: done · 2 specs found                                                     │",
        "│   [Alt+2] Network            │                                                                                       │",
        "│   [Alt+3] Processes          │                                                                                       │",
        "│ → [Alt+4] REST               │                                                                                       │",
        "├──────────────────────────────┴───────────────────────────────────────────────────────────────────────────────────────┤",
        "│ [Enter] Select  [Ctrl+S/F9] Send  [Esc] Back  [r] Refresh  [h] Host  [s] Export                                      │",
        "│ [↑↓] Move  [PgUp/PgDn] Page  [Home/End] Ends  [Alt+1-4] Feature  [Tab] Next  [F1] Help  [q] Quit                     │",
        "└──────────────────────────────────────────────────────────────────────────────────────────────────────────────────────┘"
      )
    )
    val screen = h.screen
    assertEquals(screen.styleAt(1, 1), Theme(Role.Heading), "the pane heading")
    assertEquals(screen.styleAt(1, 2), Theme(Role.Heading), "the tag pet")
    assertEquals(screen.styleAt(2, 3), Theme(Role.MethodPut), "the PUT badge")
    assertEquals(screen.styleAt(2, 6), Theme(Role.MethodGet), "the GET badge of the chosen endpoint")
    assertEquals(screen.styleAt(1, 6), Theme(Role.Normal), "the → marker")
    assertEquals(
      (screen.styleAt(2, 7), screen.styleAt(40, 7)),
      (Theme(Role.Selection), Theme(Role.Selection)),
      "DELETE"
    )
    assertEquals(screen.styleAt(42, 10), Theme(Role.Border), "the separator")
    assertEquals(screen.styleAt(44, 1), Theme(Role.Heading), "the title of the spec")
    assertEquals(screen.styleAt(44, 2), Theme(Role.Border), "the rule")
    assertEquals(screen.styleAt(44, 3), Theme(Role.MethodGet), "the badge in the editor area")
    val menu = h.lines(37)
    assertEquals(screen.styleAt(menu.indexOf("[s]") + 3, 37), Theme(Role.MenuLabel), "[s] Export")

  test("the menu is complete in the list, tree, editor, prompt and dialog contexts"):
    withTempDir: cwd =>
      val m = module(cwd = cwd)
      val waiting = m.init._1
      val h = discovered(m)
      val list = rest(h)
      val none = rest(discovered(module(traffic = FakeTrafficSource.tcp())))
      h.press(Key.Enter)
      val treeState = rest(h)
      h.press(Key.Enter)
      val editor = rest(h)
      h.press(Key.Ch('h'))
      val target = rest(h)
      h.press(Key.Esc, Key.Ch('s'))
      val exporting = rest(h)
      os.write(cwd / "petstore-3-1-api.md", "old")
      h.press(Key.Enter)
      val overwrite = rest(h)
      assertEquals(
        List(list, treeState, editor, target, exporting, overwrite).map(m.context),
        List(
          UiContext.List,
          UiContext.List,
          UiContext.Detail,
          UiContext.TextField,
          UiContext.TextField,
          UiContext.Dialog
        )
      )
      for
        s <- List(waiting, list, none, treeState, editor, target, exporting, overwrite)
        width <- List(80, 100, 120)
      do MenuCheck.assertComplete(m, s, width)

  test("the help lists the keys of every view and dialog"):
    val help = module().help
    for row <- List(
        "Enter" -> "Show the endpoints of the selected spec",
        "Enter" -> "Choose the selected endpoint for the request editor",
        "Esc" -> "Go back to the list of specs",
        "Esc" -> "Go back to the endpoint tree",
        "r" -> "Search the target for specs again and reload the open spec",
        "h" -> "Change the target: a host, host:port or the URL of a spec",
        "s" -> "Export the endpoints of the spec as Markdown, or stop the running export",
        "↑ ↓" -> "Move the selection up or down",
        "Enter" -> "Target: check the target and search it for specs",
        "Enter" -> "Export: write the file into the working directory",
        "o" -> "Overwrite: replace the file with the export",
        "c Esc" -> "Overwrite: keep the file, export nothing"
      )
    do assert(help.contains(row), s"$row missing from ${help.mkString("\n")}")
    val h = discovered(module())
    h.press(Key.F(1))
    assert(screenText(h).contains("Help: REST"), screenText(h))
