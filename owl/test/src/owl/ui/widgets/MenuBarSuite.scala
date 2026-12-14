// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Role, ScreenBuffer, Theme}

class MenuBarSuite extends munit.FunSuite:
  private val entries = List(
    MenuEntry("Enter", "Select endpoint", "Select"),
    MenuEntry("Ctrl+S", "Send request", "Send"),
    MenuEntry("r", "Refresh discovery", "Refresh"),
    MenuEntry("h", "Change host", "Host"),
    MenuEntry("s", "Export as Markdown", "Export", enabled = false)
  )

  private val keys = entries.map(e => s"[${e.keyLabel}]")

  test("full labels with loose spacing when the row fits at width 120"):
    assertEquals(
      MenuBar.text(entries, 120),
      "[Enter] Select endpoint  [Ctrl+S] Send request  [r] Refresh discovery  [h] Change host  [s] Export as Markdown"
    )
    assertEquals(MenuBar.layout(entries, 120).map(_._2), entries.map(_.label))

  test("full labels go compact before they are abbreviated"):
    assertEquals(
      MenuBar.text(entries, 101),
      "[Enter]Select endpoint [Ctrl+S]Send request [r]Refresh discovery [h]Change host [s]Export as Markdown"
    )

  test("short labels at width 80"):
    assertEquals(MenuBar.text(entries, 80), "[Enter] Select  [Ctrl+S] Send  [r] Refresh  [h] Host  [s] Export")
    assertEquals(MenuBar.text(entries, 60), "[Enter]Select [Ctrl+S]Send [r]Refresh [h]Host [s]Export")

  test("labels are cut progressively, the longest first"):
    assertEquals(MenuBar.text(entries, 54), "[Enter]Select [Ctrl+S]Send [r]Refres [h]Host [s]Export")
    assertEquals(MenuBar.text(entries, 53), "[Enter]Selec [Ctrl+S]Send [r]Refre [h]Host [s]Expor")
    assertEquals(MenuBar.layout(entries, 53).map(_._2), List("Selec", "Send", "Refre", "Host", "Expor"))

  test("heavy truncation at width 40 still shows every key"):
    val row = MenuBar.text(entries, 40)
    assertEquals(row, "[Enter]Se [Ctrl+S]Se [r]Re [h]Ho [s]Ex")
    for k <- keys do assert(row.contains(k), s"$k missing in $row")
    assertEquals(MenuBar.text(entries, 33), "[Enter]S [Ctrl+S]S [r]R [h]H [s]E")

  test("below one character per label the row is clipped, entries are never dropped"):
    assertEquals(MenuBar.layout(entries, 20).map(_._2), List("S", "S", "R", "H", "E"))
    assertEquals(MenuBar.text(entries, 32), "[Enter]S [Ctrl+S]S [r]R [h]H [s]")
    assertEquals(MenuBar.text(entries, 20), "[Enter]S [Ctrl+S]S [")

  test("layout keeps the key labels and the enabled flags"):
    assertEquals(
      MenuBar.layout(entries, 40),
      List(("Enter", "Se", true), ("Ctrl+S", "Se", true), ("r", "Re", true), ("h", "Ho", true), ("s", "Ex", false))
    )

  test("the confirm dialog row and entries without labels"):
    val confirm = List(MenuEntry("o", "OK"), MenuEntry("c", "Cancel"))
    assertEquals(MenuBar.text(confirm, 80), "[o] OK  [c] Cancel")
    val nav = List(MenuEntry("↑↓", ""), MenuEntry("F1", "Help"))
    assertEquals(MenuBar.text(nav, 80), "[↑↓]  [F1] Help")
    assertEquals(MenuBar.text(Nil, 80), "")

  test("an empty short label falls back to the label"):
    assertEquals(MenuEntry("q", "Quit").shortLabel, "Quit")
    assertEquals(MenuEntry("q", "Quit", "Q").shortLabel, "Q")

  test("keys are drawn in MenuKey, labels in MenuLabel, disabled labels in MenuLabelDim"):
    val buf = ScreenBuffer(80, 1)
    MenuBar.draw(buf, 0, 0, 80, entries)
    val line = buf.lines(0)
    assertEquals(line.trim, MenuBar.text(entries, 80))
    val sel = line.indexOf("Select")
    assertEquals(buf.styleAt(0, 0), Theme(Role.MenuKey))
    assertEquals(buf.styleAt(6, 0), Theme(Role.MenuKey))
    assertEquals(buf.styleAt(sel, 0), Theme(Role.MenuLabel))
    val disabledKey = line.indexOf("[s]")
    assertEquals(buf.styleAt(disabledKey, 0), Theme(Role.MenuKey))
    assertEquals(buf.styleAt(disabledKey + 2, 0), Theme(Role.MenuKey))
    for x <- disabledKey + 4 until disabledKey + 10 do
      assertEquals(buf.styleAt(x, 0), Theme(Role.MenuLabelDim), s"x=$x")
    assertEquals(buf.styleAt(79, 0), Theme(Role.MenuLabel))

  test("draw clears the row and clips at the given width"):
    val buf = ScreenBuffer(30, 1)
    buf.put(0, 0, "x" * 30, Theme(Role.Selection))
    MenuBar.draw(buf, 2, 0, 20, entries)
    assertEquals(buf.lines(0), "xx[Enter]S [Ctrl+S]S [xxxxxxxx")
    assertEquals(buf.styleAt(21, 0), Theme(Role.MenuKey))
    assertEquals(buf.styleAt(22, 0), Theme(Role.Selection))
