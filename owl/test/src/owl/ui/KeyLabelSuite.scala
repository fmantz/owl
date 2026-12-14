// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

class KeyLabelSuite extends munit.FunSuite:
  private def check(cases: (Key, String)*)(using munit.Location): Unit =
    for (key, label) <- cases do assertEquals(Key.label(key), label, key)

  test("characters are their own label"):
    check(Key.Ch('d') -> "d", Key.Ch('/') -> "/", Key.Ch('?') -> "?", Key.Ch('ä') -> "ä")

  test("modifiers and function keys"):
    check(
      Key.Alt('1') -> "Alt+1",
      Key.Alt('4') -> "Alt+4",
      Key.Ctrl('s') -> "Ctrl+S",
      Key.Ctrl('c') -> "Ctrl+C",
      Key.F(1) -> "F1",
      Key.F(9) -> "F9",
      Key.F(10) -> "F10"
    )

  test("arrows are symbols"):
    check(Key.Up -> "↑", Key.Down -> "↓", Key.Left -> "←", Key.Right -> "→")

  test("named keys"):
    check(
      Key.PageUp -> "PgUp",
      Key.PageDown -> "PgDn",
      Key.Home -> "Home",
      Key.End -> "End",
      Key.Enter -> "Enter",
      Key.Esc -> "Esc",
      Key.Tab -> "Tab",
      Key.BackTab -> "Shift+Tab",
      Key.Backspace -> "Bksp",
      Key.Delete -> "Del",
      Key.Insert -> "Ins"
    )

  test("every label is short and single-line"):
    val keys = List(Key.Ch('x'), Key.Alt('x'), Key.Ctrl('x'), Key.F(12)) ++
      List(Key.Enter, Key.Esc, Key.Tab, Key.BackTab, Key.Backspace, Key.Delete, Key.Insert) ++
      List(Key.Up, Key.Down, Key.Left, Key.Right, Key.Home, Key.End, Key.PageUp, Key.PageDown)
    for k <- keys do
      val l = Key.label(k)
      assert(l.nonEmpty && l.length <= 9 && !l.exists(_.isControl), k)
