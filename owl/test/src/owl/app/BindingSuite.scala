// Created by Claude Code
// Checked by Florian Mantz
package owl.app

import owl.testkit.{FakeFeature, FakeState}
import owl.ui.Key
import owl.ui.widgets.MenuEntry

class BindingSuite extends munit.FunSuite:
  private def binding(
      keys: List[Key],
      keyLabel: String,
      label: String,
      help: String = "help",
      enabled: Boolean = true
  ) =
    Binding[Unit](keys, keyLabel, label, "", help, enabled = enabled)(s => (s, Nil))

  test("menu entries: the bindings of one row in order, aliases sharing an entry"):
    val bindings = FakeFeature(FeatureId.Files).bindings(FakeState())
    assertEquals(
      Binding.menuEntries(bindings, MenuRow.Feature),
      List(
        MenuEntry("Enter", "Open"),
        MenuEntry("d", "Delete", "Del", enabled = false),
        MenuEntry("e", "Edit"),
        MenuEntry("r", "Rescan")
      )
    )
    assertEquals(
      Binding.menuEntries(bindings, MenuRow.Global),
      List(MenuEntry("↑↓", "Move"), MenuEntry("PgUp/PgDn", "Page", "Pg"), MenuEntry("Home/End", "Ends", "End"))
    )

  test("hidden bindings get no entry; a shared entry is enabled if any of its bindings is"):
    val bindings = List(
      binding(List(Key.Ch('a')), "a", "All", enabled = false),
      binding(List(Key.Ch('A')), "a", "All"),
      binding(List(Key.Ch('h')), "h", "Hidden").copy(showInMenu = false)(s => (s, Nil)),
      binding(List(Key.Ch('x')), "x", "Off", enabled = false)
    )
    assertEquals(
      Binding.menuEntries(bindings, MenuRow.Feature),
      List(MenuEntry("a", "All"), MenuEntry("x", "Off", enabled = false))
    )
    assertEquals(Binding.menuEntries(bindings, MenuRow.Global), Nil)

  test("help rows list every key of the bindings that share a key label and help text"):
    val bindings = List(
      binding(List(Key.Ch('c'), Key.Esc), "c", "Cancel", "Cancel"),
      binding(List(Key.Up), "↑↓", "Move", "Move"),
      binding(List(Key.Down), "↑↓", "Move", "Move"),
      binding(List(Key.Tab), "Tab", "Next", "Next feature"),
      binding(List(Key.BackTab), "Tab", "Next", "Previous feature"),
      binding(List(Key.Ch('c'), Key.Esc), "c", "Cancel", "Cancel")
    )
    assertEquals(
      Binding.helpRows(bindings),
      List("c Esc" -> "Cancel", "↑ ↓" -> "Move", "Tab" -> "Next feature", "Shift+Tab" -> "Previous feature")
    )

  test("navigation: six keys on menu row 2, each running move with its key"):
    val nav = Binding.navigation[List[Key]]((s, k) => (s :+ k, Nil))
    val keys = List(Key.Up, Key.Down, Key.PageUp, Key.PageDown, Key.Home, Key.End)
    assertEquals(nav.map(_.keys), keys.map(List(_)))
    assertEquals(nav.map(_.run(Nil)._1), keys.map(List(_)))
    assert(nav.forall(_.row == MenuRow.Global))
    assertEquals(
      Binding.helpRows(nav).map(_._1),
      List("↑ ↓", "PgUp PgDn", "Home End")
    )

  test("the clock text pads hours and minutes; a job failure keeps the message or names the exception"):
    assertEquals(WallClock(0L, 7, 3).hhmm, "07:03")
    assertEquals(WallClock(0L, 14, 2).hhmm, "14:02")
    assertEquals(JobFailed.of("scan", java.io.IOException("no route")), JobFailed("scan", "no route"))
    assertEquals(JobFailed.of("scan", IllegalStateException()), JobFailed("scan", "java.lang.IllegalStateException"))
