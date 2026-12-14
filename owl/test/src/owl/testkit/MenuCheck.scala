// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import munit.Assertions.fail
import munit.Location

import owl.app.*
import owl.ui.{Key, Role, Theme}
import owl.util.Text

/** The menu completeness check of spec §6.4. Call it for a state in every context of every feature. */
object MenuCheck:
  /** Renders the app with `module` in `state`, `width` columns wide and 24 rows high, and asserts:
    *   - every binding with `showInMenu`, and every global key of the app in that context, appears in its menu row as
    *     `[keyLabel]`, its label dimmed exactly when it is disabled;
    *   - the key label of every shown binding of the feature names each of its keys, e.g. `[Bksp/←]`, except Esc and,
    *     outside dialogs and text fields, the global keys, which the global key table lists; `Tab` names Shift+Tab too;
    *   - bindings that share a menu entry agree on its label and enabled state;
    *   - no binding uses Ctrl+C, and outside dialogs and text fields none uses a global key;
    *   - every context but List has an enabled Esc binding, the way back.
    */
  def assertComplete[S](module: FeatureModule[S], state: S, width: Int = 80)(using Location): Unit =
    if width < App.MinCols then fail(s"MenuCheck needs at least ${App.MinCols} columns, got $width")
    val app = AppState(Vector(Slot(module, state)), cols = width, rows = App.MinRows)
    val context = module.context(state)
    val own = module.bindings(state)
    val where = s"${module.id.title}, $context context"

    for b <- own; k <- b.keys do
      if k == App.QuitNow then fail(s"$where: [${b.keyLabel}] ${b.label} binds Ctrl+C, which always quits")
      if !context.isModal && App.globalKeys.contains(k) then
        fail(s"$where: [${b.keyLabel}] ${b.label} binds the global key ${Key.label(k)}")
    for b <- own if b.showInMenu; k <- b.keys do
      val named = b.keyLabel.contains(Key.label(if k == Key.BackTab then Key.Tab else k))
      if k != Key.Esc && (context.isModal || !App.globalKeys.contains(k)) && !named then
        fail(s"$where: [${b.keyLabel}] ${b.label} hides its key ${Key.label(k)} from the menu")
    if context != UiContext.List && !own.exists(b => b.enabled && b.keys.contains(Key.Esc)) then
      fail(s"$where: no enabled binding for Esc")

    val shown = (own ++ App.bindings(app)).filter(_.showInMenu)
    for ((row, keyLabel), group) <- shown.groupBy(b => (b.row, b.keyLabel)) do
      val variants = group.map(b => s"${b.label}/${b.short}/${if b.enabled then "enabled" else "disabled"}").distinct
      if variants.size > 1 then
        fail(s"$where: the bindings sharing [$keyLabel] in $row row differ: ${variants.mkString(", ")}")

    val screen = App.render(app)
    for b <- shown do
      val r = app.layout.menu(b.row)
      val text = (r.x until r.right).map(screen.cell(_, r.y).text).mkString
      val tag = s"[${b.keyLabel}]"
      val at = text.indexOf(tag)
      if at < 0 then fail(s"$where: $tag ${b.label} is missing from the ${b.row} menu row: \"${text.trim}\"")
      val labelX = r.x + Text.width(text.substring(0, at)) + Text.width(tag)
      if b.label.nonEmpty && labelX < r.right then
        val expected = if b.enabled then Role.MenuLabel else Role.MenuLabelDim
        if screen.styleAt(labelX, r.y) != Theme(expected) then
          fail(s"$where: the label of $tag should be ${if b.enabled then "normal" else "dimmed"}: \"${text.trim}\"")
