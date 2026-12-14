// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import munit.FailException

import owl.app.*
import owl.ui.{Key, Rect, ScreenBuffer}
import owl.ui.widgets.StatusView

class MenuCheckSuite extends munit.FunSuite:
  /** A module with fixed bindings in one context. */
  private final class Fixed(ctx: UiContext, fixed: List[Binding[Unit]]) extends FeatureModule[Unit]:
    val id: FeatureId = FeatureId.Rest
    def init: Update[Unit] = ((), Nil)
    def context(s: Unit): UiContext = ctx
    def bindings(s: Unit): List[Binding[Unit]] = fixed
    def onMsg(s: Unit, m: FeatureMsg): Update[Unit] = (s, Nil)
    def render(s: Unit, buf: ScreenBuffer, area: Rect): Unit = ()
    def status(s: Unit): StatusView = StatusView.empty
    def help: Seq[(String, String)] = Binding.helpRows(fixed)

  private def binding(key: Key, keyLabel: String, label: String = "Act") =
    Binding[Unit](List(key), keyLabel, label, "", "help")(s => (s, Nil))

  private val back = binding(Key.Esc, "Esc", "Back")

  private def failure(ctx: UiContext, bindings: Binding[Unit]*): String =
    intercept[FailException](MenuCheck.assertComplete(Fixed(ctx, bindings.toList), ())).getMessage

  test("the fake feature passes in every context, enabled and disabled, at 80 and 120 columns"):
    for
      ctx <- UiContext.values
      selected <- List(0, 1)
      width <- List(80, 120)
    do MenuCheck.assertComplete(FakeFeature(FeatureId.Files), FakeState(context = ctx, selected = selected), width)

  test("fails when an entry does not fit into its menu row"):
    val many = ('a' to 'p').map(c => binding(Key.Ch(c), s"Long-$c"))
    val message = failure(UiContext.List, many*)
    assert(message.contains("REST, List context: [Long-h] Act is missing from the Feature menu row"), message)

  test("fails for a global key outside dialogs and text fields, allows it inside"):
    for ctx <- List(UiContext.List, UiContext.Detail) do
      val message = failure(ctx, back, binding(Key.Tab, "Tab", "Pane"))
      assert(message.contains("binds the global key Tab"), message)
    assert(failure(UiContext.List, binding(Key.Ch('?'), "?", "Ask")).contains("global key ?"))
    MenuCheck.assertComplete(Fixed(UiContext.TextField, List(back, binding(Key.Tab, "Tab", "Next field"))), ())
    MenuCheck.assertComplete(Fixed(UiContext.Dialog, List(back, binding(Key.Ch('q'), "q", "Quiet"))), ())

  test("fails when a key label hides a key, also a global key in dialogs and text fields; Tab names Shift+Tab"):
    def field(keys: Key*)(keyLabel: String) =
      Binding[Unit](keys.toList, keyLabel, "Field", "", "help")(s => (s, Nil))
    assert(failure(UiContext.Detail, back, field(Key.Up, Key.PageUp)("↑↓")).contains("[↑↓] Field hides its key PgUp"))
    for ctx <- List(UiContext.Dialog, UiContext.TextField) do
      val message = failure(ctx, back, field(Key.Down, Key.Tab)("↑↓"))
      assert(message.contains("[↑↓] Field hides its key Tab from the menu"), message)
      MenuCheck.assertComplete(Fixed(ctx, List(back, field(Key.Up, Key.BackTab)("↑↓/Tab"))), ())

  test("fails for Ctrl+C in any context"):
    for ctx <- UiContext.values do
      val message = failure(ctx, back, binding(Key.Ctrl('c'), "Ctrl+C", "Copy"))
      assert(message.contains("binds Ctrl+C"), message)

  test("fails when a context other than List has no enabled Esc binding"):
    for ctx <- List(UiContext.Detail, UiContext.Dialog, UiContext.TextField) do
      assert(failure(ctx, binding(Key.Ch('o'), "o", "OK")).contains("no enabled binding for Esc"), ctx)
      val disabled = back.copy(enabled = false)(back.run)
      assert(failure(ctx, disabled).contains("no enabled binding for Esc"), ctx)
    MenuCheck.assertComplete(Fixed(UiContext.List, List(binding(Key.Ch('o'), "o", "OK"))), ())

  test("fails when bindings sharing an entry disagree"):
    val message = failure(UiContext.List, binding(Key.Up, "↑↓", "Move"), binding(Key.Down, "↑↓", "Go"))
    assert(message.contains("the bindings sharing [↑↓] in Feature row differ: Move//enabled, Go//enabled"), message)

  test("needs at least 80 columns"):
    val e = intercept[FailException](MenuCheck.assertComplete(FakeFeature(FeatureId.Files), FakeState(), 79))
    assert(e.getMessage.contains("needs at least 80 columns"), e.getMessage)
