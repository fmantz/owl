// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

class SpanSuite extends munit.FunSuite:
  private val a = Span("abc", Role.Heading)
  private val b = Span("de", Role.StatusOk)

  test("width sums the spans"):
    assertEquals(Span.width(Nil), 0)
    assertEquals(Span.width(List(a, b)), 5)

  test("fit keeps spans that fit unchanged"):
    assertEquals(Span.fit(List(a, b), 5), Vector(a, b))
    assertEquals(Span.fit(List(a, b), 9), Vector(a, b))
    assertEquals(Span.fit(List(a, b), 0), Vector.empty)

  test("fit cuts inside a span and marks the cut in that span's role"):
    assertEquals(Span.fit(List(a, b), 4), Vector(a, Span("…", Role.StatusOk)))
    assertEquals(Span.fit(List(a, b), 3), Vector(Span("ab", Role.Heading), Span("…", Role.Heading)))
    assertEquals(Span.fit(List(a, b), 1), Vector(Span("…", Role.Heading)))

  test("fitEnd cuts the last span at its start, or falls back to fit if too little room is left for it"):
    assertEquals(Span.fitEnd(List(a, b), 5), Vector(a, b))
    assertEquals(Span.fitEnd(List(a, Span("/x/y", Role.StatusOk)), 6), Vector(a, Span("…/y", Role.StatusOk)))
    assertEquals(Span.fitEnd(List(a, b), 4), Span.fit(List(a, b), 4))
    assertEquals(Span.fitEnd(Nil, 4), Vector.empty)

  test("draw puts each span in its role, or all in the override role"):
    val buf = ScreenBuffer(6, 2)
    assertEquals(Span.draw(buf, 0, 0, List(a, b)), 5)
    assertEquals(Span.draw(buf, 1, 1, List(a, b), Some(Role.Selection)), 5)
    assertEquals(buf.lines, Vector("abcde ", " abcde"))
    assertEquals(buf.styleAt(2, 0), Theme(Role.Heading))
    assertEquals(buf.styleAt(3, 0), Theme(Role.StatusOk))
    assertEquals(buf.styleAt(5, 1), Theme(Role.Selection))
    assertEquals(buf.styleAt(5, 0), Theme(Role.Normal))

  test("inverted swaps the colours"):
    val s = Theme(Role.Input)
    assertEquals(s.inverted, Style(s.bg, s.fg, s.bold, s.dim))
    assertEquals(s.inverted.inverted, s)
