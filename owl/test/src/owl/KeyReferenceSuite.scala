// Created by Claude Code
// Checked by Florian Mantz
package owl

import munit.Location

import owl.app.*
import owl.files.{DeleteScript, FilesFeature, FilesState}
import owl.net.{NetFeature, NetState, SettingsFocus, SubnetSetting}
import owl.processes.{ProcFeature, ProcState, Snapshot, ThreadInfo}
import owl.rest.{Editing, ExportTarget, RestFeature, RestFocus, RestMsg, RestState}
import owl.testkit.*
import owl.testkit.FakeNode.{dir, file, link, locked}
import owl.ui.Key
import owl.ui.widgets.TextArea
import owl.util.DateTime

/** Cross-checks the help of every feature against its bindings, so the help overlay, and the key reference of the
  * README that follows it, can't drift from the keys that work. In a representative set of states, covering every
  * context of the feature, each binding must have a help row with its description and all of its keys, and each help
  * row must describe a binding of one of those states.
  */
class KeyReferenceSuite extends munit.FunSuite:
  /** Fails unless every binding in `bindings` has a row in `help` with its description that lists all its keys. */
  private def assertDocumented(where: String, bindings: Seq[Binding[?]], help: Seq[(String, String)])(using
      Location
  ): Unit =
    for b <- bindings do
      val labels = b.keys.map(Key.label)
      val documented = help.exists((keys, text) => text == b.help && labels.forall(keys.split(' ').contains))
      if !documented then
        fail(s"$where: [${b.keyLabel}] ${b.label} (${labels.mkString(" ")}: ${b.help}) is missing from the help")

  /** The help of `module` matches its bindings in `states`, which cover exactly the `contexts` of the feature. */
  private def assertHelpMatches[S](module: FeatureModule[S], states: Seq[S], contexts: Set[UiContext])(using
      Location
  ): Unit =
    val help = module.help
    val name = module.id.title
    assertEquals(states.map(module.context).toSet, contexts, s"$name: the contexts of the sampled states")
    for s <- states do assertDocumented(s"$name, ${module.context(s)} context", module.bindings(s), help)
    val described = states.flatMap(module.bindings).map(_.help).toSet
    for (keys, text) <- help do
      assert(keys.nonEmpty && text.nonEmpty, s"$name: an empty help row ($keys, $text)")
      assert(described.contains(text), s"$name: the help row \"$keys: $text\" matches no binding of the states")
    assertEquals(help.distinct.size, help.size, s"$name: duplicate help rows")

  /** `keys` pressed in `module`, starting in `s`, the way the app dispatches them to the feature. */
  private def press[S](module: FeatureModule[S], s: S, keys: Key*): S =
    keys.foldLeft(s)((state, k) => Slot(module, state).onKey(k)._1.state)

  test("the Global help section lists every global key, Ctrl+C and Esc"):
    val h = AppHarness.placeholders()
    val global = App.helpSections(h.state).collectFirst { case ("Global", rows) => rows }.getOrElse(fail("no Global"))
    assertDocumented("Global", App.bindings(h.state), global)
    for row <- List("Ctrl+C", "Esc") do assert(global.exists(_._1 == row), s"$row missing from $global")
    assertEquals(App.helpSections(h.state).map(_._1), Seq("Files", "Global"))

  test("Files: the list on .., on a directory and on a file, the delete confirmation and after d"):
    val root = os.root / "data"
    val fs = FakeFileSource(
      root,
      dir("build", file("app.jar", 1200000)),
      file("notes.txt", 300000),
      locked("secret", file("key", 10)),
      link("latest", "notes.txt")
    )
    val start = DateTime(2026, 11, 2, 10, 15, 30)
    val script = DeleteScript.Config(start, root, None, FakeScriptSink(), () => start)
    val module = FilesFeature(fs, root, scriptConfig = Some(script))
    val h = AppHarness.of(Features.modules(module))
    def files(keys: Key*) = h.press(keys*).featureState[FilesState](FeatureId.Files)
    val onParent = files()
    val onDir = files(Key.Down)
    val onFile = files(Key.Down)
    val confirm = files(Key.Ch('D'))
    val scripted = files(Key.Esc, Key.Ch('d'))
    val inBuild = files(Key.Home, Key.Down, Key.Enter)
    assertEquals((onParent.onParent, onDir.selected.map(_.name), inBuild.dir), (true, Some("build"), root / "build"))
    assertEquals(scripted.script.paths, Set(root / "notes.txt"))
    assertHelpMatches(
      module,
      List(onParent, onDir, onFile, confirm, scripted, inBuild),
      Set(UiContext.List, UiContext.Dialog)
    )

  test("Network: idle, scanning the network or this host, without a subnet, and every part of the settings dialog"):
    val module = NetFeature(
      FakeNetSource(),
      FakeTrafficSource(),
      FakeProber(Map.empty),
      FakeResolver(),
      Some("192.168.1.0/29"),
      Some("22,80"),
      () => 0L
    )
    val idle = module.init._1
    val scanning = press(module, idle, Key.Ch('S'))
    val scanningHost = press(module, idle, Key.Ch('s'))
    val settings = press(module, idle, Key.Ch('p'))
    val onPorts = press(module, settings, Key.Down)
    val onCustom = press(module, onPorts, Key.Down)
    val noSubnet = idle.copy(subnet = SubnetSetting.Failed("no default route"))
    val detecting: NetState = idle.copy(subnet = SubnetSetting.Detecting)
    assertEquals(
      List(settings, onPorts, onCustom).flatMap(_.dialog.map(_.focus)),
      List(SettingsFocus.Subnet, SettingsFocus.Ports, SettingsFocus.Custom)
    )
    assertHelpMatches(
      module,
      List(idle, scanning, scanningHost, settings, onPorts, onCustom, noSubnet, detecting),
      Set(UiContext.List, UiContext.TextField)
    )

  test("Processes: the list, the search, the detail view and the signal confirmations"):
    import FakeProcSource.{cpu1, cpu2, mem, proc}
    val procs = Vector(proc(1, "systemd", uid = 0, ticks = 100), proc(100, "nginx", uid = 33, ticks = 50, threads = 2))
    val src = FakeProcSource(
      Vector(Snapshot(cpu1, mem, procs), Snapshot(cpu2, mem, procs)),
      Map(100 -> Vector(ThreadInfo(100, "nginx", 0), ThreadInfo(101, "nginx", 1)))
    )
    val module = ProcFeature(src, 1000, 200, (_, _, _) => Right(()))
    val h = AppHarness.of(
      Features.modules(FakeFeature(FeatureId.Files), FakeFeature(FeatureId.Network), module),
      active = FeatureId.Processes
    )
    h.tick(14, 2).tick(14, 3)
    def procState = h.featureState[ProcState](FeatureId.Processes)
    val list = procState
    val own = press(module, list, Key.Ch('f'))
    val empty = module.init._1
    val search = h.press(Key.Ch('/')).featureState[ProcState](FeatureId.Processes)
    val confirm = h.press(Key.Esc, Key.Ch('k')).featureState[ProcState](FeatureId.Processes)
    val detail = h.press(Key.Esc, Key.Enter).featureState[ProcState](FeatureId.Processes)
    val detailConfirm = h.press(Key.Ch('K')).featureState[ProcState](FeatureId.Processes)
    assertHelpMatches(
      module,
      List(list, own, empty, search, confirm, detail, detailConfirm),
      Set(UiContext.List, UiContext.TextField, UiContext.Detail, UiContext.Dialog)
    )

  test("REST: specs, tree, editor, field and body editing, response, header form, prompts and overwrite"):
    val specUrl = "http://localhost:8080/openapi.json"
    val http = FakeHttpClient(Map(specUrl -> FakeHttpClient.ok(Fixtures.read("openapi/petstore-3.0.json"))))
    val module = RestFeature(
      http,
      FakeProber(Map.empty),
      FakeTrafficSource.tcp(("0100007F", 8080)),
      None,
      os.root / "nonexistent",
      ExportTarget.default,
      host => Left(s"no lookup of $host")
    )
    val h = AppHarness.of(Features.modules(FakeFeature(FeatureId.Files), rest = module), active = FeatureId.Rest)
    val waiting = module.init._1
    val specs = h.tick(14, 2).featureState[RestState](FeatureId.Rest)
    val tree = press(module, specs, Key.Enter)
    val editor = press(module, tree, Key.Enter)
    assertEquals(editor.focus, RestFocus.Editor)
    val field = press(module, editor, Key.Home, Key.Enter)
    val body = editor.updateCurrent(_.copy(editing = Some(Editing.Body(TextArea.of("{}")))))
    val header = press(module, editor, Key.Ch('a'))
    val response = press(module, editor, Key.Ch('o'))
    val target = press(module, specs, Key.Ch('h'))
    val exporting = press(module, tree, Key.Ch('s'))
    val spec = tree.current.getOrElse(fail("no spec")).spec
    val overwrite = module.onMsg(tree, RestMsg.ExportExists(spec, os.root / "tmp" / "petstore-api.md"))._1
    assertHelpMatches(
      module,
      List(waiting, specs, tree, editor, field, body, header, response, target, exporting, overwrite),
      Set(UiContext.List, UiContext.Detail, UiContext.TextField, UiContext.Dialog)
    )

  test("the placeholder's help lists its navigation"):
    val module = PlaceholderFeature(FeatureId.Rest)
    assertHelpMatches(module, List(module.init._1), Set(UiContext.List))
