// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Key, Role, ScreenBuffer, Theme}
import owl.util.Text

class RadioGroupSuite extends munit.FunSuite:
  private val ports = RadioGroup.of(
    RadioOption("common", "100 well-known ports"),
    RadioOption("all", "1–65535"),
    RadioOption("custom")
  )

  private def pressed(keys: Key*): Int = keys.foldLeft(ports)(_.handle(_)).selected

  test("← selects the previous option, → and Space the next one, wrapping at the ends"):
    assertEquals(pressed(Key.Right), 1)
    assertEquals(pressed(Key.Ch(' ')), 1)
    assertEquals(pressed(Key.Right, Key.Ch(' ')), 2)
    assertEquals(pressed(Key.Right, Key.Right, Key.Right), 0, "from the last to the first")
    assertEquals(pressed(Key.Left), 2, "from the first to the last")
    assertEquals(pressed(Key.Left, Key.Left), 1)
    assertEquals(pressed(Key.Ch(' '), Key.Ch(' '), Key.Ch(' ')), 0, "Space alone cycles through all options")

  test("other keys leave the group unchanged; Enter and Esc are for the caller"):
    val g = ports.select(1)
    for k <- List(
        Key.Up,
        Key.Down,
        Key.Tab,
        Key.BackTab,
        Key.Enter,
        Key.Esc,
        Key.Home,
        Key.End,
        Key.Backspace,
        Key.Ch('a'),
        Key.Ch('2'),
        Key.Paste(List(Key.Ch(' '), Key.Ch('x')))
      )
    do assertEquals(g.handle(k), g, k.toString)

  test("the selection is clamped to the options when the group is built"):
    assertEquals(RadioGroup(ports.options, 7).selected, 2)
    assertEquals(RadioGroup(ports.options, 7), ports.select(2))
    assertEquals(RadioGroup(ports.options, -3).selected, 0)
    assertEquals(RadioGroup(ports.options, -3), ports)
    assertEquals(RadioGroup(ports.options).selected, 0)
    assertEquals(RadioGroup(ports.options, 7).next.selected, 0)
    assertEquals(RadioGroup(ports.options, -3).previous.selected, 2)
    assertEquals(ports.select(9), ports.select(2))
    assertEquals(ports.select(-1), ports)
    assertEquals(ports.select(2).current, Some(RadioOption("custom")))
    val empty = RadioGroup(Vector.empty, 3)
    assertEquals(empty.selected, 0)
    assertEquals(empty.current, None)
    assertEquals(empty.next, empty)
    assertEquals(empty.previous, empty)
    assertEquals(empty.handle(Key.Right), empty)
    assertEquals(empty.height, 0)

  test("the hints start after the marker, the label column and a gap"):
    assertEquals(ports.labelWidth, 6)
    assertEquals(ports.hintOffset, 13)
    assertEquals(ports.height, 3)
    assertEquals(Text.width(RadioGroup.On), 3)
    assertEquals(Text.width(RadioGroup.Off), 3)

  test("snapshot: a focused group highlights the marker and label of the selected option"):
    val buf = ScreenBuffer(40, 5)
    ports.draw(buf, 1, 1, 36)
    assertEquals(
      buf.lines,
      Vector(
        "                                        ",
        " (•) common   100 well-known ports      ",
        " ( ) all      1–65535                   ",
        " ( ) custom                             ",
        "                                        "
      )
    )
    for x <- 1 to 10 do assertEquals(buf.styleAt(x, 1), Theme(Role.Input), s"x=$x")
    for x <- 11 to 36; y <- 1 to 3 do assertEquals(buf.styleAt(x, y), Theme(Role.Dialog), s"($x, $y)")
    for x <- 1 to 10; y <- 2 to 3 do assertEquals(buf.styleAt(x, y), Theme(Role.Dialog), s"($x, $y)")
    for y <- 1 to 3 do
      assertEquals(buf.styleAt(0, y), Theme(Role.Normal), s"y=$y")
      assertEquals(buf.styleAt(37, y), Theme(Role.Normal), s"y=$y")
    for x <- 0 until 40 do
      assertEquals(buf.styleAt(x, 0), Theme(Role.Normal))
      assertEquals(buf.styleAt(x, 4), Theme(Role.Normal))

  test("snapshot: an unfocused group shows the selection by its marker only"):
    val buf = ScreenBuffer(30, 3)
    ports.select(2).draw(buf, 0, 0, 30, focused = false)
    assertEquals(
      buf.lines,
      Vector(
        "( ) common   100 well-known p…",
        "( ) all      1–65535          ",
        "(•) custom                    "
      )
    )
    for x <- 0 until 30; y <- 0 to 2 do assertEquals(buf.styleAt(x, y), Theme(Role.Dialog), s"($x, $y)")

  test("a focused group that is too narrow is cut with …"):
    val buf = ScreenBuffer(14, 3)
    ports.select(1).draw(buf, 0, 0, 12)
    assertEquals(
      buf.lines,
      Vector(
        "( ) common …  ",
        "(•) all    …  ",
        "( ) custom    "
      )
    )
    for x <- 0 to 9 do assertEquals(buf.styleAt(x, 1), Theme(Role.Input), s"x=$x")
    assertEquals(buf.styleAt(11, 1), Theme(Role.Dialog))
    assertEquals(buf.styleAt(12, 1), Theme(Role.Normal))
    val tiny = ScreenBuffer(5, 1)
    RadioGroup.of(RadioOption("common", "100 well-known ports")).draw(tiny, 0, 0, 5)
    assertEquals(tiny.lines, Vector("(•) …"))
    for x <- 0 until 5 do assertEquals(tiny.styleAt(x, 0), Theme(Role.Input), s"x=$x")

  test("nothing is drawn in no width"):
    val buf = ScreenBuffer(10, 1)
    ports.draw(buf, 0, 0, 0)
    assertEquals(buf.lines, Vector(" " * 10))

  test("labels and hints are sanitized: a tab becomes a space and a newline is left out"):
    val odd = RadioGroup.of(RadioOption("a\tb", "x\ny"))
    val buf = ScreenBuffer(16, 1)
    odd.draw(buf, 0, 0, 16)
    assertEquals(buf.lines, Vector("(•) a b   xy    "))
    assertEquals(odd.labelWidth, 3)
