// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Key, Rect, Role, ScreenBuffer, Theme}

class DialogSuite extends munit.FunSuite:
  private val deleteBuild = ConfirmDialog("Delete \"build/\" (1 284 items, 412.3 MiB)?", destructive = true)

  test("snapshot: a confirm dialog is centred, wraps the message and shows the answers"):
    val buf = ScreenBuffer(40, 9)
    deleteBuild.draw(buf, buf.rect)
    assertEquals(
      buf.lines,
      Vector(
        "                                        ",
        "   ┌───────────────────────────────┐    ",
        "   │ Delete \"build/\" (1 284 items, │    ",
        "   │ 412.3 MiB)?                   │    ",
        "   │                               │    ",
        "   │      [o] OK  [c] Cancel       │    ",
        "   └───────────────────────────────┘    ",
        "                                        ",
        "                                        "
      )
    )
    assertEquals(deleteBuild.rect(buf.rect), Rect(3, 1, 33, 6))
    assertEquals(buf.styleAt(5, 2), Theme(Role.Dialog))
    assertEquals(buf.styleAt(30, 4), Theme(Role.Dialog))
    assertEquals(buf.styleAt(10, 5), Theme(Role.MenuKey))
    assertEquals(buf.styleAt(14, 5), Theme(Role.Dialog))
    assertEquals(buf.styleAt(18, 5), Theme(Role.MenuKey))
    assertEquals(buf.styleAt(2, 2), Theme(Role.Normal))

  test("a destructive confirmation has the red frame, others the normal dialog frame"):
    val danger = ScreenBuffer(40, 9)
    deleteBuild.draw(danger, danger.rect)
    val plain = ScreenBuffer(40, 9)
    deleteBuild.copy(destructive = false).draw(plain, plain.rect)
    assertEquals(plain.lines, danger.lines)
    for (x, y) <- List((3, 1), (20, 1), (3, 3), (35, 4), (35, 6)) do
      assertEquals(danger.styleAt(x, y), Theme(Role.DialogDangerFrame), s"($x, $y)")
      assertEquals(plain.styleAt(x, y), Theme(Role.DialogFrame), s"($x, $y)")
    assertNotEquals(Theme(Role.DialogDangerFrame), Theme(Role.DialogFrame))
    assertEquals(danger.styleAt(5, 2), Theme(Role.Dialog))

  test("a confirmation keeps every space of the message, so a file name shows as it is"):
    val buf = ScreenBuffer(40, 7)
    ConfirmDialog("Delete \"a  b\" (file, 0 B)?", destructive = true).draw(buf, buf.rect)
    assertEquals(buf.lines(2), "     │ Delete \"a  b\" (file, 0 B)? │     ")

  test("a short message keeps the dialog as wide as the answer line, inside a sub-area"):
    val buf = ScreenBuffer(30, 8)
    ConfirmDialog("Overwrite?").draw(buf, Rect(2, 1, 26, 6))
    assertEquals(
      buf.lines.slice(1, 6),
      Vector(
        "    ┌────────────────────┐    ",
        "    │ Overwrite?         │    ",
        "    │                    │    ",
        "    │ [o] OK  [c] Cancel │    ",
        "    └────────────────────┘    "
      )
    )

  test("a message too long for the area is cut with … and the answers stay visible"):
    val buf = ScreenBuffer(30, 6)
    ConfirmDialog("one two three four five six seven eight nine ten eleven twelve thirteen").draw(buf, buf.rect)
    assertEquals(
      buf.lines,
      Vector(
        " ┌──────────────────────────┐ ",
        " │ one two three four five  │ ",
        " │ six seven eight nine te… │ ",
        " │                          │ ",
        " │    [o] OK  [c] Cancel    │ ",
        " └──────────────────────────┘ "
      )
    )

  private val settings = FormDialog(
    "Scan settings",
    Vector(FormField.of("Subnet", "192.168.1.0/33"), FormField.of("Ports", "common")),
    error = Some("Invalid CIDR: prefix must be 0-32")
  )

  test("snapshot: a form dialog with an inline error"):
    val buf = ScreenBuffer(50, 12)
    settings.draw(buf, buf.rect)
    assertEquals(
      buf.lines,
      Vector(
        "                                                  ",
        "                                                  ",
        " ┌─ Scan settings ──────────────────────────────┐ ",
        " │                                              │ ",
        " │ Subnet 192.168.1.0/33                        │ ",
        " │ Ports  common                                │ ",
        " │                                              │ ",
        " │ ✗ Invalid CIDR: prefix must be 0-32          │ ",
        " └──────────────────────────────────────────────┘ ",
        "                                                  ",
        "                                                  ",
        "                                                  "
      )
    )
    assertEquals(settings.rect(buf.rect), Rect(1, 2, 48, 7))
    assertEquals(buf.styleAt(1, 2), Theme(Role.DialogFrame))
    assertEquals(buf.styleAt(4, 2), Theme(Role.DialogFrame))
    assertEquals(buf.styleAt(3, 4), Theme(Role.Dialog))
    assertEquals(buf.styleAt(10, 4), Theme(Role.Input))
    assertEquals(buf.styleAt(24, 4), Theme(Role.Input).inverted)
    assertEquals(buf.styleAt(46, 4), Theme(Role.Input))
    assertEquals(buf.styleAt(47, 4), Theme(Role.Dialog))
    assertEquals(buf.styleAt(16, 5), Theme(Role.Input))
    for x <- 3 until 38 do assertEquals(buf.styleAt(x, 7), Theme(Role.StatusError), s"x=$x")
    assertEquals(buf.styleAt(38, 7), Theme(Role.Dialog))

  test("without an error the form has no error row"):
    val buf = ScreenBuffer(50, 12)
    settings.clearError.draw(buf, buf.rect)
    assertEquals(settings.clearError.rect(buf.rect), Rect(1, 3, 48, 6))
    assertEquals(buf.lines(6), " │ Ports  common                                │ ")
    assertEquals(buf.lines(7), " │                                              │ ")
    assertEquals(buf.lines(8), " └──────────────────────────────────────────────┘ ")

  test("a long error wraps under the fields"):
    val form = settings.withError("the subnet must be written as an address, a slash and a prefix length")
    val buf = ScreenBuffer(50, 12)
    form.draw(buf, buf.rect)
    assertEquals(form.rect(buf.rect).h, 8)
    assertEquals(buf.lines(7).trim, "│ ✗ the subnet must be written as an address,  │")
    assertEquals(buf.lines(8).trim, "│ a slash and a prefix length                  │")
    assertEquals(buf.styleAt(3, 8), Theme(Role.StatusError))

  test("arrow keys and Tab move the focus around the fields"):
    val three = settings.copy(fields = settings.fields :+ FormField.of("Timeout", "500"))
    assertEquals(three.handle(Key.Tab).focus, 1)
    assertEquals(three.handle(Key.Down).handle(Key.Down).focus, 2)
    assertEquals(three.handle(Key.Down).handle(Key.Down).handle(Key.Tab).focus, 0)
    assertEquals(three.handle(Key.Up).focus, 2)
    assertEquals(three.handle(Key.BackTab).focus, 2)
    assertEquals(three.copy(focus = 9).focusIndex, 2)
    assertEquals(three.copy(focus = 9).handle(Key.Tab).focus, 0)

  test("handle edits only the focused field and keeps the error"):
    val edited = settings.handle(Key.Backspace).handle(Key.Ch('2')).handle(Key.Tab).handle(Key.Home).handle(Key.Ch('x'))
    assertEquals(edited.values, Vector("192.168.1.0/32", "xcommon"))
    assertEquals(edited.error, settings.error)
    assertEquals(edited.fields(1).input.cursor, 1)
    assertEquals(settings.handle(Key.Enter), settings)
    assertEquals(settings.handle(Key.Esc), settings)
    val empty = FormDialog("Nothing", Vector.empty)
    assertEquals(empty.handle(Key.Ch('a')), empty)
    assertEquals(empty.handle(Key.Tab), empty)

  test("a single-field prompt drawn in a sub-area"):
    val prompt = FormDialog.prompt("Export", "File", "petstore-api.md")
    assertEquals(prompt.values, Vector("petstore-api.md"))
    assertEquals(prompt.fields(0).input.cursor, 15)
    val buf = ScreenBuffer(30, 7)
    prompt.draw(buf, Rect(0, 1, 30, 5))
    assertEquals(
      buf.lines,
      Vector(
        "                              ",
        " ┌─ Export ─────────────────┐ ",
        " │                          │ ",
        " │ File petstore-api.md     │ ",
        " │                          │ ",
        " └──────────────────────────┘ ",
        "                              "
      )
    )
    assertEquals(buf.styleAt(23, 3), Theme(Role.Input).inverted)
