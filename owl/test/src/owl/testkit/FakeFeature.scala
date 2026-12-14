// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import owl.app.*
import owl.ui.{Key, Rect, Role, ScreenBuffer, Theme}
import owl.ui.widgets.StatusView

/** Messages of [[FakeFeature]]. */
enum FakeMsg extends FeatureMsg:
  case Ping(n: Int)

/** The state of [[FakeFeature]]: the context, a selection, and everything the feature received, for assertions. */
final case class FakeState(
    context: UiContext = UiContext.List,
    selected: Int = 0,
    keys: Vector[Key] = Vector.empty,
    actions: Vector[String] = Vector.empty,
    msgs: Vector[FeatureMsg] = Vector.empty,
    ticks: Vector[Boolean] = Vector.empty,
    area: Option[Rect] = None
):
  def did(action: String): FakeState = copy(actions = actions :+ action)

/** A feature for tests of the app core, with one set of bindings per context:
  *   - List: `[Enter] Open` (to Detail), `[d] Delete` (to Dialog, disabled on the first item), `[e] Edit` (to
  *     TextField), `[r] Rescan` (starts job `scan`, which emits `Ping(1)` and `Ping(2)`), and the navigation keys;
  *   - Detail: `[Esc] Back` and `[r] Rescan`;
  *   - Dialog: `[o] OK` and `[c] Cancel`, with Esc as an alias of `c`;
  *   - TextField: `[Enter] Apply`, `[Esc] Cancel` and `[←→] Cursor`.
  *
  * Keys without a binding, messages, ticks and resizes are recorded in the state.
  */
final class FakeFeature(val id: FeatureId, items: Int = 3) extends FeatureModule[FakeState]:
  def init: Update[FakeState] = (FakeState(), Nil)
  def context(s: FakeState): UiContext = s.context

  def bindings(s: FakeState): List[Binding[FakeState]] = s.context match
    case UiContext.List =>
      List(
        Binding[FakeState](List(Key.Enter), "Enter", "Open", "", "Open the detail view")(go(UiContext.Detail, "open")),
        Binding[FakeState](List(Key.Ch('d')), "d", "Delete", "Del", "Delete the item", enabled = s.selected > 0)(
          go(UiContext.Dialog, "delete")
        ),
        Binding[FakeState](List(Key.Ch('e')), "e", "Edit", "", "Edit the name")(go(UiContext.TextField, "edit")),
        rescan
      ) ++ Binding.navigation(move)
    case UiContext.Detail =>
      List(Binding[FakeState](List(Key.Esc), "Esc", "Back", "", "Back to the list")(go(UiContext.List, "back")), rescan)
    case UiContext.Dialog =>
      List(
        Binding[FakeState](List(Key.Ch('o')), "o", "OK", "", "Confirm")(go(UiContext.List, "ok")),
        Binding[FakeState](List(Key.Ch('c'), Key.Esc), "c", "Cancel", "", "Cancel")(go(UiContext.List, "cancel"))
      )
    case UiContext.TextField =>
      List(
        Binding[FakeState](List(Key.Enter), "Enter", "Apply", "", "Apply the input")(go(UiContext.List, "apply")),
        Binding[FakeState](List(Key.Esc), "Esc", "Cancel", "", "Cancel the input")(go(UiContext.List, "discard")),
        Binding[FakeState](List(Key.Left), "←→", "Cursor", "", "Move the cursor")(s => (s.did("left"), Nil)),
        Binding[FakeState](List(Key.Right), "←→", "Cursor", "", "Move the cursor")(s => (s.did("right"), Nil))
      )

  override def onKey(s: FakeState, k: Key): Update[FakeState] = (s.copy(keys = s.keys :+ k), Nil)
  def onMsg(s: FakeState, m: FeatureMsg): Update[FakeState] = (s.copy(msgs = s.msgs :+ m), Nil)

  override def onTick(s: FakeState, now: WallClock, active: Boolean): Update[FakeState] =
    (s.copy(ticks = s.ticks :+ active), Nil)

  override def onResize(s: FakeState, area: Rect): FakeState = s.copy(area = Some(area))

  def render(s: FakeState, buf: ScreenBuffer, area: Rect): Unit =
    buf.put(area.x, area.y, s"${id.title} ${s.context} item ${s.selected + 1}/$items", Theme(Role.Normal))

  def status(s: FakeState): StatusView = StatusView.text(s"Fake ${id.title}", s"Context: ${s.context}")

  def help: Seq[(String, String)] =
    Binding.helpRows(UiContext.values.toList.flatMap(c => bindings(FakeState(context = c, selected = 1))))

  private def go(to: UiContext, action: String)(s: FakeState): Update[FakeState] =
    (s.copy(context = to).did(action), Nil)

  private val rescan: Binding[FakeState] =
    Binding[FakeState](List(Key.Ch('r')), "r", "Rescan", "", "Scan again")(s =>
      (s.did("rescan"), List(Cmd.Start("scan", ctx => List(1, 2).foreach(n => ctx.emit(FakeMsg.Ping(n))))))
    )

  private def move(s: FakeState, k: Key): Update[FakeState] =
    val selected = k match
      case Key.Up | Key.PageUp     => (s.selected - 1).max(0)
      case Key.Down | Key.PageDown => (s.selected + 1).min(items - 1)
      case Key.Home                => 0
      case _                       => items - 1
    (s.copy(selected = selected), Nil)
