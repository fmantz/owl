// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Key, Rect, Role, ScreenBuffer, Theme}

class TextAreaSuite extends munit.FunSuite:
  private def typed(start: TextArea, keys: Key*): TextArea = keys.foldLeft(start)(_.handle(_, 3))
  private def chars(s: String): Seq[Key] = s.map(Key.Ch(_))
  private def cursor(a: TextArea): (Int, Int) = (a.line, a.column)

  test("of splits the text into lines, kept as they are, with the cursor at the start"):
    val a = TextArea.of("{\r\n\t\"a\": 1\n}")
    assertEquals(a.lines, Vector("{", "\t\"a\": 1", "}"))
    assertEquals((cursor(a), a.text), ((0, 0), "{\n\t\"a\": 1\n}"))
    val wide = "{\"name\": \"東京\", \"e\": \"😀\", \"m\": \"e\u0301\"}"
    assertEquals(TextArea.of(wide).text, wide)
    assertEquals(TextArea.of("").lines, Vector(""))
    assertEquals(TextArea(Vector.empty).text, "")

  test("a paste inserts its characters at the cursor in one edit, without control characters and lone surrogates"):
    val t = TextArea(Vector("x", "{}", "y"), 1, 1)
    val pasted = t.insertText("\"a\":\u0007 1")
    assertEquals((pasted.lines, cursor(pasted)), (Vector("x", "{\"a\": 1}", "y"), (1, 7)))
    assertEquals(t.handle(Key.Paste(chars("\"a\": 1").toList), 3), pasted)
    assertEquals(t.insertText("\ud83d\ude00\u0007"), TextArea(Vector("x", "{😀}", "y"), 1, 3))
    assertEquals(t.insertText("\ud83d-\ude00"), TextArea(Vector("x", "{-}", "y"), 1, 2))
    val body = t.handle(Key.Paste(List(Key.Ch('"'), Key.Ch(0x1f436), Key.Ch('"'))), 3)
    assertEquals(body.text, "x\n{\"🐶\"}\ny")
    val long = "x" * 65536
    assertEquals(TextArea().handle(Key.Paste(chars(long).toList), 3), TextArea(Vector(long), 0, long.length))

  test("pasted lines keep their own indentation: a pasted newline splits the line without indenting"):
    val json = "{\n  \"a\": {\n    \"b\": 1\n  }\n}"
    val keys = json.map(c => if c == '\n' then Key.Enter else Key.Ch(c)).toList
    val empty = TextArea().handle(Key.Paste(keys), 3)
    assertEquals((empty.text, cursor(empty)), (json, (4, 1)))
    val indented = TextArea(Vector("  [", "  ]"), 0, 3).handle(Key.Paste(keys), 3)
    assertEquals(indented.lines, Vector("  [{", "  \"a\": {", "    \"b\": 1", "  }", "}", "  ]"))
    assertEquals(cursor(indented), (4, 1))
    val split = TextArea(Vector("ab"), 0, 1).insertText("x\r\n\n  y")
    assertEquals((split.lines, cursor(split)), (Vector("ax", "", "  yb"), (2, 3)))
    assertEquals(TextArea(Vector("ab"), 0, 1).insertText("\n"), TextArea(Vector("a", "b"), 1, 0))

  test("typing inserts at the cursor; Enter splits the line and keeps its indentation; Tab inserts two spaces"):
    val a =
      typed(TextArea(), chars("{") ++ Seq(Key.Enter, Key.Tab) ++ chars("\"a\": 1,") ++ Seq(Key.Enter) ++ chars("x")*)
    assertEquals(a.lines, Vector("{", "  \"a\": 1,", "  x"))
    assertEquals(cursor(a), (2, 3))
    val split = TextArea(Vector("  ab"), 0, 3).newline
    assertEquals((split.lines, cursor(split)), (Vector("  a", "  b"), (1, 2)))
    val t = TextArea(Vector("ab"), 0, 1)
    assertEquals(t.insert('日'), TextArea(Vector("a日b"), 0, 2), "wide characters are inserted")
    assertEquals(t.insert('\u0007'), t, "control characters are not")
    assertEquals(t.insert('\ud83d'), t, "nor lone surrogates")
    assertEquals(t.handle(Key.Ch(0x1f600), 3), TextArea(Vector("a😀b"), 0, 3), "characters beyond the BMP are")
    assertEquals(t.handle(Key.F(2), 3), t, "other keys change nothing")

  test("Backspace and Delete delete in the line and join lines at its edges"):
    assertEquals(TextArea(Vector("abc"), 0, 1).backspace, TextArea(Vector("bc"), 0, 0))
    assertEquals(TextArea(Vector("abc"), 0, 1).delete, TextArea(Vector("ac"), 0, 1))
    assertEquals(TextArea(Vector("ab", "cd"), 1, 0).backspace, TextArea(Vector("abcd"), 0, 2))
    assertEquals(TextArea(Vector("ab", "cd"), 0, 2).delete, TextArea(Vector("abcd"), 0, 2))
    assertEquals(TextArea(Vector("ab"), 0, 0).backspace, TextArea(Vector("ab"), 0, 0))
    assertEquals(TextArea(Vector("ab"), 0, 2).delete, TextArea(Vector("ab"), 0, 2))

  test("← and → go on across line ends; ↑ and ↓ keep the column for longer lines"):
    val a = TextArea(Vector("long line", "ab", "another"), 0, 7)
    assertEquals(cursor(a.down), (1, 2), "clamped to the short line")
    assertEquals(cursor(a.down.down), (2, 7), "back in its column")
    assertEquals(cursor(a.down.left), (1, 1))
    assertEquals(cursor(a.up), (0, 7))
    assertEquals(cursor(a.down.down.down), (2, 7))
    assertEquals(cursor(TextArea(Vector("ab", "cd"), 0, 2).right), (1, 0))
    assertEquals(cursor(TextArea(Vector("ab", "cd"), 1, 0).left), (0, 2))
    assertEquals(cursor(TextArea(Vector("ab"), 0, 0).left), (0, 0))
    assertEquals(cursor(TextArea(Vector("ab"), 0, 2).right), (0, 2))
    assertEquals(cursor(a.end), (0, 9))
    assertEquals(cursor(a.home), (0, 0))
    assertEquals(TextArea(Vector("abc"), 5, -3).insert('x'), TextArea(Vector("xabc"), 0, 1), "an out-of-range cursor")

  test("the cursor, Backspace and Delete step over a surrogate pair as one character; ↓ never lands inside one"):
    val a = TextArea(Vector("a😀b"), 0, 3)
    assertEquals(cursor(a.left), (0, 1))
    assertEquals(cursor(a.left.right), (0, 3))
    assertEquals(a.backspace, TextArea(Vector("ab"), 0, 1))
    assertEquals(a.left.delete, TextArea(Vector("ab"), 0, 1))
    assertEquals(cursor(TextArea(Vector("abc", "a😀b"), 0, 2).down), (1, 1))

  test("wide characters, tabs and surrogates are drawn one cell per char"):
    val buf = ScreenBuffer(6, 1)
    TextArea.of("東\t😀a").draw(buf, Rect(0, 0, 6, 1))
    assertEquals(buf.lines(0), "? ??a ")

  test("the view scrolls as little as possible; PgUp and PgDn move by the view height"):
    val ten = TextArea((0 until 10).map(_.toString).toVector)
    assertEquals(ten.handle(Key.PageDown, 3), TextArea(ten.lines, 3, 0, 1))
    val four = typed(ten, Key.Down, Key.Down, Key.Down, Key.Down)
    assertEquals((four.line, four.top), (4, 2))
    val back = typed(four, Key.Up)
    assertEquals((back.line, back.top), (3, 2), "the view stays while the cursor is in it")
    assertEquals(typed(four, Key.PageUp, Key.PageUp).top, 0)
    assertEquals(typed(ten, Key.PageDown, Key.PageDown, Key.PageDown, Key.PageDown).line, 9)
    assertEquals(TextArea(Vector("a", "b"), 1, 0, top = 5).fit(3).top, 0, "no empty rows below the text")

  test("draw shows the lines from top, scrolled sideways to the cursor, with the cursor cell inverted"):
    val buf = ScreenBuffer(6, 3)
    TextArea(Vector("abc", "defghijk", "x", "y"), 1, 7).draw(buf, Rect(0, 0, 6, 3))
    assertEquals(buf.lines, Vector("      ", "ghijk ", "      "))
    assertEquals(buf.styleAt(4, 1), Theme(Role.Input).inverted, "the cursor on k")
    assertEquals(buf.styleAt(0, 0), Theme(Role.Input))

    val end = ScreenBuffer(6, 2)
    TextArea(Vector("ab", "c"), 1, 1, top = 1).draw(end, Rect(0, 0, 6, 2))
    assertEquals(end.lines, Vector("c     ", "      "))
    assertEquals(end.styleAt(1, 0), Theme(Role.Input).inverted, "after the last character")

    val idle = ScreenBuffer(5, 2)
    TextArea(Vector("abcdefgh", "x"), 0, 7).draw(idle, Rect(0, 0, 5, 2), focused = false)
    assertEquals(idle.lines, Vector("abcd…", "x    "))
    assertEquals(idle.styleAt(4, 0), Theme(Role.Input), "no cursor")
