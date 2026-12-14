// Created by Claude Code
// Checked by Florian Mantz
package owl.util

class TextSuite extends munit.FunSuite:
  test("width counts code points, and wide characters twice"):
    assertEquals(Text.width(""), 0)
    assertEquals(Text.width("abc"), 3)
    assertEquals(Text.width("├─┤…"), 4)
    assertEquals(Text.width("a𝟘b"), 3)
    assertEquals(Text.width("报告.txt"), 8)
    assertEquals(Text.width("ok 🎉"), 5)

  test("cellWidth is 2 exactly inside the wide ranges, which stay sorted for the binary search"):
    val pairs = Text.WideRanges.grouped(2).map(r => (r(0), r(1))).toVector
    assert(pairs.forall((first, last) => first <= last))
    pairs.foreach: (first, last) =>
      assertEquals(Text.cellWidth(first), 2, f"U+$first%04X")
      assertEquals(Text.cellWidth(last), 2, f"U+$last%04X")
    pairs
      .zip(pairs.tail)
      .foreach: (a, b) =>
        assert(a._2 < b._1, f"U+${a._2}%04X is not before U+${b._1}%04X")
        if a._2 + 1 < b._1 then
          assertEquals(Text.cellWidth(a._2 + 1), 1, f"U+${a._2 + 1}%04X")
          assertEquals(Text.cellWidth(b._1 - 1), 1, f"U+${b._1 - 1}%04X")
    assertEquals(Text.cellWidth(pairs.head._1 - 1), 1)
    assertEquals(Text.cellWidth(pairs.last._2 + 1), 1)

  test("take keeps the first code points"):
    assertEquals(Text.take("abcdef", 3), "abc")
    assertEquals(Text.take("ab", 5), "ab")
    assertEquals(Text.take("ab", 0), "")
    assertEquals(Text.take("𝟘𝟙𝟚", 2), "𝟘𝟙")
    assertEquals(Text.take("报告.txt", 4), "报告")
    assertEquals(Text.take("报告.txt", 3), "报", "a wide character that does not fit whole is left out")

  test("fit cuts with an ellipsis only when needed"):
    assertEquals(Text.fit("hello", 10), "hello")
    assertEquals(Text.fit("hello", 5), "hello")
    assertEquals(Text.fit("hello world", 5), "hell…")
    assertEquals(Text.fit("hello", 1), "…")
    assertEquals(Text.fit("hello", 0), "")
    assertEquals(Text.fit("hello", -3), "")
    assertEquals(Text.fit("𝟘𝟙𝟚𝟛", 3), "𝟘𝟙…")
    assertEquals(Text.fit("报告日志.txt", 6), "报告…")
    assertEquals(Text.fit("报告日志.txt", 7), "报告日…")

  test("fitStart cuts at the start, so a path keeps its end"):
    assertEquals(Text.fitStart("/home/user", 10), "/home/user")
    assertEquals(Text.fitStart("/home/user/api.md", 10), "…er/api.md")
    assertEquals(Text.fitStart("hello", 1), "…")
    assertEquals(Text.fitStart("hello", 0), "")
    assertEquals(Text.fitStart("𝟘𝟙𝟚𝟛", 3), "…𝟚𝟛")
    assertEquals(Text.fitStart("/报告/日志", 6), "…/日志")
    assertEquals(Text.fitStart("/报告/日志", 4), "…志")

  test("padRight and padLeft give exactly the width"):
    assertEquals(Text.padRight("ab", 5), "ab   ")
    assertEquals(Text.padLeft("ab", 5), "   ab")
    assertEquals(Text.padRight("abcdef", 4), "abc…")
    assertEquals(Text.padLeft("abcdef", 4), "abc…")
    assertEquals(Text.padRight("abc", 3), "abc")
    assertEquals(Text.padRight("abc", 0), "")
    assertEquals(Text.padRight("报告", 5), "报告 ")
    assertEquals(Text.padLeft("报告日志", 6), " 报告…")

  test("center leaves the odd space on the right"):
    assertEquals(Text.center("ab", 6), "  ab  ")
    assertEquals(Text.center("ab", 5), " ab  ")
    assertEquals(Text.center("abcdef", 4), "abc…")
    assertEquals(Text.center("", 2), "  ")

  test("wrapCells cuts by cells and keeps every space"):
    assertEquals(Text.wrapCells("ab  cd ef", 4), Vector("ab  ", "cd e", "f"))
    assertEquals(Text.wrapCells("abcd", 4), Vector("abcd"))
    assertEquals(Text.wrapCells("", 4), Vector(""))

  test("wrapCells never splits a code point, and keeps a wide one whole"):
    assertEquals(Text.wrapCells("日本語", 4), Vector("日本", "語"))
    assertEquals(Text.wrapCells("a日本", 2), Vector("a", "日", "本"))
    assertEquals(Text.wrapCells("日", 1), Vector("日"))
    assertEquals(Text.wrapCells("🦉🦉", 2), Vector("🦉", "🦉"))

  test("wrap breaks at spaces and keeps short text on one line"):
    assertEquals(Text.wrap("the quick brown fox", 10), Vector("the quick", "brown fox"))
    assertEquals(Text.wrap("the quick brown fox", 19), Vector("the quick brown fox"))
    assertEquals(Text.wrap("a  b   c", 10), Vector("a b c"))
    assertEquals(Text.wrap("", 10), Vector(""))

  test("wrap starts a new line at each newline and splits long words"):
    assertEquals(Text.wrap("one\n\ntwo", 10), Vector("one", "", "two"))
    assertEquals(Text.wrap("abcdefghij xy", 4), Vector("abcd", "efgh", "ij", "xy"))
    assertEquals(Text.wrap("ab abcdefgh", 4), Vector("ab", "abcd", "efgh"))
    assertEquals(Text.wrap("abc", 0), Vector("a", "b", "c"))
    assertEquals(Text.wrap("报告日志", 5), Vector("报告", "日志"))
    assertEquals(Text.wrap("报告", 1), Vector("报", "告"), "a wide character wider than the line gets a line")

  test("wrap splits a long word with wide characters into full lines"):
    val word = "ab日" * 5000
    val lines = Text.wrap("x " + word + " yz", 7)
    assertEquals(lines.head, "x")
    assertEquals(lines(1), "ab日ab")
    assertEquals(lines(2), "日ab日a")
    assertEquals(lines.init.tail.mkString, word)
    assert(lines.forall(l => Text.width(l) <= 7), lines)
    assertEquals(lines.last, "yz")

  test("wrap with keepSpaces keeps every space but the one each break replaces"):
    assertEquals(Text.wrap("a  b   c", 10, keepSpaces = true), Vector("a  b   c"))
    assertEquals(Text.wrap("  x  ", 10, keepSpaces = true), Vector("  x  "))
    assertEquals(Text.wrap("Delete \"a  b\"?", 10, keepSpaces = true), Vector("Delete \"a ", "b\"?"))
    assertEquals(Text.wrap("ab  cd", 3, keepSpaces = true), Vector("ab ", "cd"))
    assertEquals(Text.wrap("abc  d", 3, keepSpaces = true), Vector("abc", " d"))
    assertEquals(Text.wrap("abcdef  g", 4, keepSpaces = true), Vector("abcd", "ef ", "g"))
    assertEquals(Text.wrap("", 10, keepSpaces = true), Vector(""))
    assertEquals(Text.wrap("one\n\ntwo", 10, keepSpaces = true), Vector("one", "", "two"))

  test("wrap sanitizes each line"):
    assertEquals(Text.wrap("a\tb\r\nc\u001bd", 10), Vector("a b", "cd"))
    assertEquals(Text.wrap("日本 x", 10), Vector("日本 x"))

  test("sanitize keeps printable text unchanged"):
    assertEquals(Text.sanitize("report-2026.txt"), "report-2026.txt")
    assertEquals(Text.sanitize("Grüße, Ünïcödé"), "Grüße, Ünïcödé")
    assertEquals(Text.sanitize("✓ ! ✗ → … ▲▼ ↓ ┌─┐ █▏ ▁▇"), "✓ ! ✗ → … ▲▼ ↓ ┌─┐ █▏ ▁▇")

  test("sanitize removes control characters and turns a tab into a space"):
    assertEquals(Text.sanitize("a\u001b[31mb"), "a[31mb")
    assertEquals(Text.sanitize("line1\nline2\r"), "line1line2")
    assertEquals(Text.sanitize("a\tb"), "a b")
    assertEquals(Text.sanitize("x\u007f\u009by"), "xy")

  test("sanitize removes zero-width characters"):
    assertEquals(Text.sanitize("é"), "e")
    assertEquals(Text.sanitize("a​b"), "ab")
    assertEquals(Text.sanitize("evil‮txt.exe"), "eviltxt.exe")
    assertEquals(Text.sanitize("﻿bom"), "bom")

  test("sanitize keeps wide and non-BMP characters, and replaces lone surrogates with ?"):
    assertEquals(Text.sanitize("报告.txt"), "报告.txt")
    assertEquals(Text.sanitize("日志.txt"), "日志.txt")
    assertEquals(Text.sanitize("ｆｕｌｌ"), "ｆｕｌｌ")
    assertEquals(Text.sanitize("한"), "한")
    assertEquals(Text.sanitize("ok ✅ ⌛"), "ok ✅ ⌛")
    assertEquals(Text.sanitize("party 🎉"), "party 🎉")
    assertEquals(Text.sanitize("𝟘"), "𝟘")
    assertEquals(Text.sanitize("a\ud800b"), "a?b")
    assertEquals(Text.sanitize("👍️"), "👍", "the variation selector is zero-width")

  test("sanitize with a cell limit makes only the first cells, however long the text"):
    assertEquals(Text.sanitize("abcdef", 3), "abc")
    assertEquals(Text.sanitize("ab", 3), "ab")
    assertEquals(Text.sanitize("a\u0301b\u0301cd", 2), "ab")
    assertEquals(Text.sanitize("日本語", 2), "日")
    assertEquals(Text.sanitize("日本語", 3), "日本", "a wide character across the limit is kept")
    assertEquals(Text.sanitize("\u200b" * 10 + "abc", 2), "ab")
    assertEquals(Text.sanitize("abc", 0), "")
    assertEquals(Text.sanitize("ä" * 5_000_000 + "x", 4), "ää" * 2)

  test("isPrintable accepts exactly the single-cell characters"):
    assert(Text.isPrintable('a'))
    assert(Text.isPrintable('ä'))
    assert(Text.isPrintable('─'))
    assert(Text.isPrintable('✓'))
    assert(!Text.isPrintable('\n'))
    assert(!Text.isPrintable(0x9b))
    assert(!Text.isPrintable(0x0301))
    assert(!Text.isPrintable('日'))
    assert(!Text.isPrintable(0x1f600))
    assert(Text.isPrintable(0x1d7d8))
    assert(!Text.isPrintable(0xdc00))
