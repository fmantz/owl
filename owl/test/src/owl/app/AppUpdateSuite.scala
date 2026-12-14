// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.testkit.{AppHarness, FakeFeature, FakeMsg, FakeState}
import owl.ui.{Key, Rect, ScreenBuffer}
import owl.ui.widgets.{HelpOverlay, StatusView}

class AppUpdateSuite extends munit.FunSuite:
  private def fake(h: AppHarness, id: FeatureId): FakeState = h.featureState[FakeState](id)

  /** A module whose init starts a job `load`, and which counts the messages it gets. */
  private final class Loader(val id: FeatureId) extends FeatureModule[Int]:
    def init: Update[Int] = (0, List(Cmd.Start("load", _.emit(FakeMsg.Ping(1)))))
    def context(s: Int): UiContext = UiContext.List
    def bindings(s: Int): List[Binding[Int]] = Nil
    def onMsg(s: Int, m: FeatureMsg): Update[Int] = (s + 1, Nil)
    def render(s: Int, buf: ScreenBuffer, area: Rect): Unit = ()
    def status(s: Int): StatusView = StatusView.empty
    def help: Seq[(String, String)] = Nil

  test("Alt+1..4 and F2..F5 switch features without reaching them"):
    val h = AppHarness.fakes()
    assertEquals(h.active, FeatureId.Files)
    assertEquals(h.press(Key.Alt('3')).active, FeatureId.Processes)
    assertEquals(h.press(Key.Alt('2')).active, FeatureId.Network)
    assertEquals(h.press(Key.F(5)).active, FeatureId.Rest)
    assertEquals(h.press(Key.F(2)).active, FeatureId.Files)
    assertEquals(h.press(Key.F(4)).active, FeatureId.Processes)
    assertEquals(h.press(Key.Alt('4')).active, FeatureId.Rest)
    assertEquals(h.press(Key.Alt('1')).active, FeatureId.Files)
    assertEquals(h.commands, Nil)
    for id <- FeatureId.values do assertEquals(fake(h, id).keys, Vector.empty, id)

  test("Tab and Shift+Tab go to the next and previous feature and wrap around"):
    val h = AppHarness.fakes()
    assertEquals(h.press(Key.Tab, Key.Tab, Key.Tab).active, FeatureId.Rest)
    assertEquals(h.press(Key.Tab).active, FeatureId.Files)
    assertEquals(h.press(Key.BackTab).active, FeatureId.Rest)
    assertEquals(h.press(Key.BackTab).active, FeatureId.Processes)

  test("each feature keeps its state when switching away and back"):
    val h = AppHarness.fakes().press(Key.Down, Key.Down, Key.Tab, Key.Down, Key.BackTab)
    assertEquals(h.active, FeatureId.Files)
    assertEquals(fake(h, FeatureId.Files).selected, 2)
    assertEquals(fake(h, FeatureId.Network).selected, 1)
    assertEquals(fake(h, FeatureId.Processes).selected, 0)

  test("q and F10 quit in List and Detail contexts"):
    assert(AppHarness.fakes().press(Key.Ch('q')).quit)
    assert(AppHarness.fakes().press(Key.F(10)).quit)
    val detail = AppHarness.fakes().press(Key.Enter)
    assertEquals(detail.state.activeSlot.context, UiContext.Detail)
    assertEquals(detail.press(Key.Ch('q')).commands, List(AppCmd.Quit))

  test("in a TextField context q, ?, F1, F10, Tab and the switch keys go to the feature"):
    val h = AppHarness.fakes().press(Key.Ch('e'))
    assertEquals(h.state.activeSlot.context, UiContext.TextField)
    val keys = List(Key.Ch('q'), Key.Ch('?'), Key.F(1), Key.F(10), Key.Tab, Key.BackTab, Key.Alt('2'), Key.F(3))
    h.press(keys*)
    assert(!h.quit)
    assertEquals(h.active, FeatureId.Files)
    assertEquals(h.state.help, None)
    assertEquals(fake(h, FeatureId.Files).keys, keys.toVector)

  test("in a TextField context a paste gives each run of unbound characters and newlines to the feature as one Paste"):
    val h = AppHarness.fakes().press(Key.Ch('e'))
    val (ab, de) = (List(Key.Ch('a'), Key.Ch('b')), List(Key.Ch('d'), Key.Ch('e')))
    val lines = de ++ List(Key.Enter, Key.Ch('z'), Key.Ch('y'))
    h.press(Key.Paste(ab ++ List(Key.Ch('c'), Key.Tab, Key.Left) ++ lines ++ List(Key.Tab, Key.Enter)))
    assertEquals(fake(h, FeatureId.Files).context, UiContext.TextField, "a pasted Enter does not close the field")
    assertEquals(fake(h, FeatureId.Files).actions, Vector("edit", "left"))
    val keys = Vector(Key.Paste(ab :+ Key.Ch('c')), Key.Tab, Key.Paste(lines), Key.Tab, Key.Paste(List(Key.Enter)))
    assertEquals(fake(h, FeatureId.Files).keys, keys)

  test("in a TextField context a paste runs no command: Ctrl, Alt, F-keys and Esc are dropped from it"):
    val h = AppHarness.fakes().press(Key.Ch('e'))
    val commands = List(Key.Ctrl('s'), Key.F(9), Key.Esc, Key.Alt('2'), Key.Ctrl('c'), Key.F(10))
    h.press(Key.Paste(Key.Ch('a') :: commands ++ List(Key.Enter, Key.Ch('q'), Key.Tab)))
    assert(!h.quit)
    assertEquals((h.active, h.commands), (FeatureId.Files, Nil))
    assertEquals(fake(h, FeatureId.Files).context, UiContext.TextField)
    assertEquals(fake(h, FeatureId.Files).actions, Vector("edit"))
    assertEquals(fake(h, FeatureId.Files).keys, Vector(Key.Paste(List(Key.Ch('a'), Key.Enter, Key.Ch('q'))), Key.Tab))

  test("outside a text field a paste is dropped: it neither quits, starts a job, opens a field nor moves"):
    val keys = List(Key.Ch('r'), Key.Down, Key.Ch('e'), Key.Ch('x'), Key.Ch('q'), Key.F(10), Key.Ctrl('s'), Key.Tab)
    for open <- List(Nil, List(Key.Enter), List(Key.F(1))) do
      val h = AppHarness.fakes().press(open*)
      val before = h.state
      h.press(Key.Paste(keys), Key.Paste(List(Key.Ch('q'))))
      assert(!h.quit, open)
      assertEquals(h.commands, Nil, open)
      assertEquals(h.state, before, open)

  test("in a Dialog context the feature gets every key, Esc included"):
    val h = AppHarness.fakes().press(Key.Down, Key.Ch('d'))
    assertEquals(h.state.activeSlot.context, UiContext.Dialog)
    h.press(Key.Ch('q'), Key.Tab, Key.F(1))
    assert(!h.quit)
    assertEquals(fake(h, FeatureId.Files).keys, Vector(Key.Ch('q'), Key.Tab, Key.F(1)))
    h.press(Key.Esc)
    assertEquals(fake(h, FeatureId.Files).context, UiContext.List)
    assertEquals(fake(h, FeatureId.Files).actions, Vector("delete", "cancel"))

  test("Ctrl+C quits immediately in every context, without reaching the feature"):
    val dialog = AppHarness.fakes().press(Key.Down, Key.Ch('d'), Key.Ctrl('c'))
    assertEquals(dialog.commands, List(AppCmd.Quit))
    assertEquals(fake(dialog, FeatureId.Files).keys, Vector.empty)
    assert(AppHarness.fakes().press(Key.Ch('e'), Key.Ctrl('c')).quit)
    assert(AppHarness.fakes().press(Key.Ctrl('c')).quit)
    assert(AppHarness.fakes().press(Key.F(1), Key.Ctrl('c')).quit)

  test("F1 and ? toggle the help overlay, Esc closes it"):
    val h = AppHarness.fakes()
    assertEquals(h.press(Key.F(1)).state.help, Some(0))
    assertEquals(h.press(Key.F(1)).state.help, None)
    assertEquals(h.press(Key.Ch('?')).state.help, Some(0))
    assertEquals(h.press(Key.Ch('?')).state.help, None)
    assertEquals(h.press(Key.F(1), Key.Esc).state.help, None)
    assertEquals(fake(h, FeatureId.Files).keys, Vector.empty)

  test("while the help is open the navigation keys scroll it, other keys are swallowed, q quits"):
    val h = AppHarness.fakes().press(Key.F(1))
    val max = HelpOverlay.maxOffset(h.state.layout.help, "Help: Files", App.helpSections(h.state))
    assert(max > 1, s"the help should need scrolling, max offset $max")
    assertEquals(h.press(Key.Down, Key.Down).state.help, Some(2))
    assertEquals(h.press(Key.Up).state.help, Some(1))
    assertEquals(h.press(Key.Home, Key.Up).state.help, Some(0))
    assertEquals(h.press(Key.End).state.help, Some(max))
    assertEquals(h.press(Key.Down).state.help, Some(max))
    assertEquals(h.press(Key.PageUp).state.help, Some(0))
    assertEquals(h.press(Key.PageDown).state.help, Some(max))
    h.press(Key.Tab, Key.Alt('2'), Key.Enter, Key.Ch('z'))
    assertEquals(h.active, FeatureId.Files)
    assertEquals(h.state.help, Some(max))
    assertEquals(fake(h, FeatureId.Files), FakeState(area = fake(h, FeatureId.Files).area))
    assert(h.press(Key.Ch('q')).quit)

  test("feature bindings run before onKey, unbound keys reach onKey"):
    val h = AppHarness.fakes().press(Key.Down, Key.Ch('z'), Key.Esc)
    assertEquals(fake(h, FeatureId.Files).selected, 1)
    assertEquals(fake(h, FeatureId.Files).keys, Vector(Key.Ch('z'), Key.Esc))
    h.press(Key.Enter)
    assertEquals(fake(h, FeatureId.Files).context, UiContext.Detail)
    assertEquals(fake(h, FeatureId.Files).actions, Vector("open"))

  test("a disabled binding swallows its key"):
    val h = AppHarness.fakes().press(Key.Ch('d'))
    assertEquals(fake(h, FeatureId.Files).context, UiContext.List)
    assertEquals(fake(h, FeatureId.Files).actions, Vector.empty)
    assertEquals(fake(h, FeatureId.Files).keys, Vector.empty)
    assertEquals(fake(h.press(Key.Down, Key.Ch('d')), FeatureId.Files).context, UiContext.Dialog)

  test("commands of a feature are tagged with its id"):
    val h = AppHarness.fakes(runJobs = false).press(Key.Tab, Key.Ch('r'))
    h.commands match
      case List(AppCmd.Start(FeatureId.Network, "scan", _)) => ()
      case other                                            => fail(s"unexpected commands: $other")
    val job: JobContext => Unit = _ => ()
    assertEquals(AppCmd.of(FeatureId.Rest, Cmd.Start("k", job)), AppCmd.Start(FeatureId.Rest, "k", job))
    assertEquals(AppCmd.of(FeatureId.Rest, Cmd.Cancel("k")), AppCmd.Cancel(FeatureId.Rest, "k"))
    assertEquals(AppCmd.of(FeatureId.Rest, Cmd.Quit), AppCmd.Quit)

  test("job messages go back to the feature that started the job"):
    val h = AppHarness.fakes().press(Key.Tab, Key.Ch('r'), Key.Tab)
    assertEquals(fake(h, FeatureId.Network).msgs, Vector(FakeMsg.Ping(1), FakeMsg.Ping(2)))
    assertEquals(fake(h, FeatureId.Files).msgs, Vector.empty)
    assertEquals(h.commands, Nil)

  test("a message reaches its target even when it is not active; one without a slot is dropped"):
    val h = AppHarness.fakes().send(Event.Msg(FeatureId.Processes, FakeMsg.Ping(7)))
    assertEquals(h.active, FeatureId.Files)
    assertEquals(fake(h, FeatureId.Processes).msgs, Vector(FakeMsg.Ping(7)))
    for id <- List(FeatureId.Files, FeatureId.Network, FeatureId.Rest) do assertEquals(fake(h, id).msgs, Vector.empty)
    val single = AppHarness(Vector(FakeFeature(FeatureId.Files).initSlot._1))
    val before = single.state
    assertEquals(single.send(Event.Msg(FeatureId.Rest, FakeMsg.Ping(1))).state, before)

  test("a tick reaches every slot with its active flag and sets the clock"):
    val h = AppHarness.fakes().press(Key.Alt('2')).tick(9, 5)
    assertEquals(h.state.clock, "09:05")
    assertEquals(fake(h, FeatureId.Files).ticks, Vector(false))
    assertEquals(fake(h, FeatureId.Network).ticks, Vector(true))
    assertEquals(fake(h, FeatureId.Rest).ticks, Vector(false))
    assert(h.lines(0).endsWith(" 09:05 ─┐"), h.lines(0))
    assertEquals(h.tick(23, 59).state.clock, "23:59")

  test("a resize sets the size and gives every slot its content area"):
    val h = AppHarness.fakes()
    for id <- FeatureId.values do assertEquals(fake(h, id).area, Some(Rect(1, 1, 78, 13)), id)
    h.resize(120, 40)
    assertEquals((h.state.cols, h.state.rows), (120, 40))
    for id <- FeatureId.values do assertEquals(fake(h, id).area, Some(Rect(1, 1, 118, 29)), id)

  test("below 80×24 only Ctrl+C, q and F10 work"):
    val h = AppHarness.fakes(79, 24).press(Key.Tab, Key.Down, Key.F(1), Key.Ch('z'), Key.Ch('e'))
    assertEquals(h.active, FeatureId.Files)
    assertEquals(h.state.help, None)
    assertEquals(fake(h, FeatureId.Files), FakeState(area = fake(h, FeatureId.Files).area))
    assert(!h.quit)
    assert(h.press(Key.Ch('q')).quit)
    assert(AppHarness.fakes(80, 23).press(Key.F(10)).quit)
    assert(AppHarness.fakes(40, 10).press(Key.Ctrl('c')).quit)

  test("below 80×24 q and F10 do not quit while a text field or dialog has focus, Ctrl+C does"):
    for open <- List(List(Key.Ch('e')), List(Key.Down, Key.Ch('d'))) do
      val h = AppHarness.fakes().press(open*)
      h.resize(79, 24)
      h.press(Key.Ch('q'), Key.F(10))
      assert(!h.quit, open)
      assert(h.state.activeSlot.context.isModal, open)
      assert(h.press(Key.Ctrl('c')).quit, open)

  test("init starts every module, tags its init commands and selects the start feature"):
    val modules: Vector[FeatureModule[?]] = Vector(FakeFeature(FeatureId.Files), Loader(FeatureId.Network))
    val (state, cmds) = App.init(modules, 100, 30, FeatureId.Network)
    assertEquals(state.activeId, FeatureId.Network)
    assertEquals((state.cols, state.rows), (100, 30))
    assertEquals[Any, Any](state.slots(0).state, FakeState(area = Some(Rect(1, 1, 98, 19))))
    cmds match
      case List(AppCmd.Start(FeatureId.Network, "load", _)) => ()
      case other                                            => fail(s"unexpected commands: $other")
    assertEquals(App.init(modules, 80, 24, FeatureId.Rest)._1.activeId, FeatureId.Files)
    val h = AppHarness.of(modules, active = FeatureId.Network)
    assertEquals(h.featureState[Int](FeatureId.Network), 1)
