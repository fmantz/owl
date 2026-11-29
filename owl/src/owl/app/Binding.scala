// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.ui.Key
import owl.ui.widgets.MenuEntry

/** The menu bar row of a binding: row 1 holds the actions of the feature, row 2 navigation and the global keys. */
enum MenuRow:
  case Feature, Global

/** A key binding, the one definition that key dispatch, the menu bar and the help overlay all read.
  *
  * Any of `keys` runs it. The menu shows it as `[keyLabel] label`, abbreviated to `short` in narrow rows (empty means
  * `label`), and the help overlay describes it with `help`. A disabled binding stays in the menu, dimmed, and swallows
  * its keys without running. Bindings in the same row with the same `keyLabel` share one menu entry, so aliases need no
  * entry of their own: `↑` and `↓` both show as `[↑↓] Move`.
  */
final case class Binding[S](
    keys: List[Key],
    keyLabel: String,
    label: String,
    short: String,
    help: String,
    row: MenuRow = MenuRow.Feature,
    enabled: Boolean = true,
    showInMenu: Boolean = true
)(val run: S => Update[S])

object Binding:
  /** The list navigation of menu row 2: `[↑↓] Move`, `[PgUp/PgDn] Page` and `[Home/End] Ends`, each running `move` with
    * its key, e.g. to apply it to a [[owl.ui.widgets.ListCursor]].
    */
  def navigation[S](move: (S, Key) => Update[S]): List[Binding[S]] =
    def nav(key: Key, keyLabel: String, label: String, short: String, help: String) =
      Binding[S](List(key), keyLabel, label, short, help, MenuRow.Global)(s => move(s, key))
    List(
      nav(Key.Up, "↑↓", "Move", "", "Move the selection up or down"),
      nav(Key.Down, "↑↓", "Move", "", "Move the selection up or down"),
      nav(Key.PageUp, "PgUp/PgDn", "Page", "Pg", "Move the selection by a page"),
      nav(Key.PageDown, "PgUp/PgDn", "Page", "Pg", "Move the selection by a page"),
      nav(Key.Home, "Home/End", "Ends", "End", "Go to the first or the last entry"),
      nav(Key.End, "Home/End", "Ends", "End", "Go to the first or the last entry")
    )

  /** The menu entries of the bindings in `row` that are shown in the menu, in order. Bindings with the same key label
    * share the entry of the first of them, which is enabled if any of them is.
    */
  def menuEntries(bindings: Seq[Binding[?]], row: MenuRow): List[MenuEntry] =
    val shown = bindings.filter(b => b.showInMenu && b.row == row)
    shown
      .map(_.keyLabel)
      .distinct
      .toList
      .map: keyLabel =>
        val group = shown.filter(_.keyLabel == keyLabel)
        MenuEntry(keyLabel, group.head.label, group.head.short, group.exists(_.enabled))

  /** Help overlay rows `(keys, description)`, in order. Bindings with the same key label and help text share a row that
    * lists all their keys, e.g. `↑ ↓`.
    */
  def helpRows(bindings: Seq[Binding[?]]): List[(String, String)] =
    bindings
      .map(b => (b.keyLabel, b.help))
      .distinct
      .toList
      .map: (keyLabel, help) =>
        val keys = bindings.filter(b => b.keyLabel == keyLabel && b.help == help).flatMap(_.keys).distinct
        (keys.map(Key.label).mkString(" "), help)
