// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

class ListCursorSuite extends munit.FunSuite:
  private val size = 20
  private val h = 5

  test("up and down move by one and stop at the ends"):
    assertEquals(ListCursor(3, 0).up, ListCursor(2, 0))
    assertEquals(ListCursor(0, 0).up, ListCursor(0, 0))
    assertEquals(ListCursor(3, 0).down(size), ListCursor(4, 0))
    assertEquals(ListCursor(19, 15).down(size), ListCursor(19, 15))
    assertEquals(ListCursor().down(0), ListCursor(0, 0))

  test("home and end jump to the first and last item"):
    assertEquals(ListCursor(7, 4).home, ListCursor(0, 0))
    assertEquals(ListCursor(7, 4).end(size).selected, 19)
    assertEquals(ListCursor(7, 4).end(size).fit(size, h), ListCursor(19, 15))
    assertEquals(ListCursor(7, 4).end(0).selected, 0)

  test("page down moves selection and view by a page, without scrolling past the end"):
    assertEquals(ListCursor(2, 0).pageDown(h, size), ListCursor(7, 5))
    assertEquals(ListCursor(13, 12).pageDown(h, size), ListCursor(18, 15))
    assertEquals(ListCursor(18, 15).pageDown(h, size), ListCursor(19, 15))
    assertEquals(ListCursor(1, 0).pageDown(h, 3), ListCursor(2, 0))

  test("page up moves selection and view by a page, stopping at the top"):
    assertEquals(ListCursor(12, 10).pageUp(h), ListCursor(7, 5))
    assertEquals(ListCursor(6, 3).pageUp(h), ListCursor(1, 0))
    assertEquals(ListCursor(2, 0).pageUp(h), ListCursor(0, 0))

  test("page moves keep the selection in view"):
    var c = ListCursor()
    for _ <- 1 to 6 do
      c = c.pageDown(h, size)
      assertEquals(c.fit(size, h), c)
    for _ <- 1 to 6 do
      c = c.pageUp(h)
      assertEquals(c.fit(size, h), c)

  test("visible scrolls as little as possible"):
    assertEquals(ListCursor(3, 0).visible(h), ListCursor(3, 0))
    assertEquals(ListCursor(5, 0).visible(h), ListCursor(5, 1))
    assertEquals(ListCursor(12, 0).visible(h), ListCursor(12, 8))
    assertEquals(ListCursor(4, 6).visible(h), ListCursor(4, 4))
    assertEquals(ListCursor(4, 0).visible(0), ListCursor(4, 4))

  test("the view stays put while the selection moves inside it"):
    var c = ListCursor()
    for _ <- 1 to 8 do c = c.down(size).fit(size, h)
    assertEquals(c, ListCursor(8, 4))
    for _ <- 1 to 4 do c = c.up.fit(size, h)
    assertEquals(c, ListCursor(4, 4))
    c = c.up.fit(size, h)
    assertEquals(c, ListCursor(3, 3))

  test("clamp moves the selection back into a shrunken list"):
    assertEquals(ListCursor(15, 12).clamp(10), ListCursor(9, 9))
    assertEquals(ListCursor(5, 2).clamp(10), ListCursor(5, 2))
    assertEquals(ListCursor(5, 2).clamp(0), ListCursor(0, 0))
    assertEquals(ListCursor(-3, -1).clamp(10), ListCursor(0, 0))

  test("fit after shrinking fills the view instead of leaving rows empty"):
    assertEquals(ListCursor(19, 15).fit(17, h), ListCursor(16, 12))
    assertEquals(ListCursor(19, 15).fit(3, h), ListCursor(2, 0))
    assertEquals(ListCursor(10, 8).fit(12, h), ListCursor(10, 7))
    assertEquals(ListCursor(3, 1).fit(0, h), ListCursor(0, 0))

  test("fit keeps a valid cursor unchanged"):
    assertEquals(ListCursor(6, 4).fit(size, h), ListCursor(6, 4))
    assertEquals(ListCursor(0, 0).fit(size, h), ListCursor(0, 0))
