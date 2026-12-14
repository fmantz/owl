// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Key, Role, ScreenBuffer, Theme}

class TextInputSuite extends munit.FunSuite:
  private def typed(keys: Key*): TextInput = keys.foldLeft(TextInput())(_.handle(_))
  private def chars(s: String): Seq[Key] = s.map(Key.Ch(_))

  test("of puts the cursor at the end and keeps the value as it is"):
    assertEquals(TextInput.of("abc"), TextInput("abc", 3))
    assertEquals(TextInput.of("a\tb\n"), TextInput("a\tb\n", 4))
    assertEquals(TextInput.of("東京 😀e\u0301"), TextInput("東京 😀e\u0301", 7))
    assertEquals(TextInput.of(""), TextInput("", 0))

  test("typing inserts at the cursor"):
    assertEquals(typed(chars("hello")*), TextInput("hello", 5))
    assertEquals(typed(chars("hllo") ++ Seq(Key.Home, Key.Right, Key.Ch('e'))*), TextInput("hello", 2))
    assertEquals(typed(Key.Ch('ä'), Key.Ch('─')), TextInput("ä─", 2))
    assertEquals(typed(Key.Ch('a'), Key.Ch(0x1f600), Key.Ch('b')), TextInput("a😀b", 4), "beyond the BMP too")

  test("control characters and lone surrogates are not inserted; wide characters and marks are"):
    val t = TextInput.of("ab")
    assertEquals(t.insert('\u0007'), t)
    assertEquals(t.insert('\ud83d'), t)
    assertEquals(t.insert('日'), TextInput("ab日", 3))
    assertEquals(t.insert('\u0301'), TextInput("ab\u0301", 3))

  test("a paste inserts its characters at the cursor in one edit, without control characters and lone surrogates"):
    val t = TextInput("ad", 1)
    assertEquals(t.insertText("b\u0007c"), TextInput("abcd", 3))
    assertEquals(t.handle(Key.Paste(List(Key.Ch('b'), Key.Enter, Key.Ch('c')))), TextInput("abcd", 3))
    assertEquals(t.insertText("\ud83d\ude00\n"), TextInput("a😀d", 3))
    assertEquals(t.insertText("\ud83d-\ude00"), TextInput("a-d", 2))
    assertEquals(t.handle(Key.Paste(List(Key.Ch("🐶".codePointAt(0)), Key.Ch(0x1f436)))), TextInput("a🐶🐶d", 5))
    val long = "x" * 65536
    assertEquals(TextInput().handle(Key.Paste(long.map(Key.Ch(_)).toList)), TextInput(long, long.length))

  test("the cursor, Backspace and Delete step over a surrogate pair as one character"):
    val t = TextInput.of("a😀b")
    assertEquals(t.left.left, TextInput("a😀b", 1))
    assertEquals(t.left.left.right, TextInput("a😀b", 3))
    assertEquals(t.left.backspace, TextInput("ab", 1))
    assertEquals(t.left.left.delete, TextInput("ab", 1))
    assertEquals(TextInput("a😀b", 2).position, 1, "a cursor inside the pair is before it")
    assertEquals(TextInput("a😀b", 2).insert('x'), TextInput("ax😀b", 2))

  test("backspace deletes before the cursor, delete at the cursor"):
    val t = TextInput("abcd", 2)
    assertEquals(t.handle(Key.Backspace), TextInput("acd", 1))
    assertEquals(t.handle(Key.Delete), TextInput("abd", 2))
    assertEquals(TextInput("abcd", 0).handle(Key.Backspace), TextInput("abcd", 0))
    assertEquals(TextInput("abcd", 4).handle(Key.Delete), TextInput("abcd", 4))
    assertEquals(TextInput("", 0).handle(Key.Backspace), TextInput("", 0))

  test("cursor moves stop at both ends"):
    val t = TextInput("abc", 1)
    assertEquals(t.handle(Key.Left), TextInput("abc", 0))
    assertEquals(t.handle(Key.Left).handle(Key.Left), TextInput("abc", 0))
    assertEquals(t.handle(Key.Right), TextInput("abc", 2))
    assertEquals(TextInput("abc", 3).handle(Key.Right), TextInput("abc", 3))
    assertEquals(t.handle(Key.Home), TextInput("abc", 0))
    assertEquals(t.handle(Key.End), TextInput("abc", 3))

  test("other keys leave the field unchanged"):
    val t = TextInput("abc", 1)
    for k <- List(Key.Enter, Key.Esc, Key.Tab, Key.Up, Key.F(1), Key.Ctrl('a'), Key.Alt('x'), Key.PageDown) do
      assertEquals(t.handle(k), t, k)

  test("an out-of-range cursor is treated as clamped"):
    assertEquals(TextInput("abc", 9).position, 3)
    assertEquals(TextInput("abc", -2).position, 0)
    assertEquals(TextInput("abc", 9).insert('d'), TextInput("abcd", 4))
    assertEquals(TextInput("abc", -2).handle(Key.Delete), TextInput("bc", 0))

  test("the window starts at 0 while the cursor fits"):
    assertEquals(TextInput("abc", 3).window(10), 0)
    assertEquals(TextInput("a" * 30, 9).window(10), 0)

  test("the window jumps by half a field and always shows the cursor"):
    val text = "a" * 40
    assertEquals(TextInput(text, 10).window(10), 5)
    assertEquals(TextInput(text, 14).window(10), 5)
    assertEquals(TextInput(text, 15).window(10), 10)
    assertEquals(TextInput(text, 40).window(10), 35)
    for
      w <- 1 to 12
      c <- 0 to 40
    do
      val start = TextInput(text, c).window(w)
      assert(start <= c && c < start + w, s"cursor $c, width $w, window $start")

  test("draw shows the text in the input role with an inverted cursor cell"):
    val buf = ScreenBuffer(10, 1)
    TextInput("abc", 1).draw(buf, 1, 0, 6)
    assertEquals(buf.lines(0), " abc      ")
    val input = Theme(Role.Input)
    assertEquals(buf.styleAt(1, 0), input)
    assertEquals(buf.styleAt(2, 0), input.inverted)
    assertEquals(buf.styleAt(3, 0), input)
    assertEquals(buf.styleAt(6, 0), input)
    assertEquals(buf.styleAt(7, 0), Theme(Role.Normal))

  test("a cursor after the text is drawn on a blank cell"):
    val buf = ScreenBuffer(6, 1)
    TextInput("abc", 3).draw(buf, 0, 0, 6)
    assertEquals(buf.lines(0), "abc   ")
    assertEquals(buf.styleAt(3, 0), Theme(Role.Input).inverted)

  test("long text scrolls to the cursor"):
    val buf = ScreenBuffer(6, 1)
    TextInput("0123456789", 10).draw(buf, 0, 0, 6)
    assertEquals(buf.lines(0), "6789  ")
    assertEquals(buf.styleAt(4, 0), Theme(Role.Input).inverted)
    TextInput("0123456789", 7).draw(buf, 0, 0, 6)
    assertEquals(buf.lines(0), "345678")
    assertEquals(buf.styleAt(4, 0), Theme(Role.Input).inverted)

  test("wide characters, tabs and surrogates are drawn one cell per char without changing the value"):
    val buf = ScreenBuffer(10, 1)
    val t = TextInput.of("東\t😀a")
    t.draw(buf, 0, 0, 10)
    assertEquals(buf.lines(0), "? ??a     ")
    assertEquals(buf.styleAt(5, 0), Theme(Role.Input).inverted)
    t.draw(buf, 0, 0, 10, focused = false)
    assertEquals(buf.lines(0), "? ??a     ")
    assertEquals(t.value, "東\t😀a")

  test("an unfocused field shows the start, cut with an ellipsis, and no cursor"):
    val buf = ScreenBuffer(6, 1)
    TextInput("0123456789", 10).draw(buf, 0, 0, 6, focused = false)
    assertEquals(buf.lines(0), "01234…")
    for x <- 0 until 6 do assertEquals(buf.styleAt(x, 0), Theme(Role.Input))
