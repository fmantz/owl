// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

class RectSuite extends munit.FunSuite:
  private val r = Rect(2, 3, 10, 6)

  test("edges, emptiness and contains"):
    assertEquals(r.right, 12)
    assertEquals(r.bottom, 9)
    assert(!r.isEmpty)
    assert(Rect(0, 0, 0, 5).isEmpty)
    assert(Rect(0, 0, 5, -1).isEmpty)
    assert(r.contains(2, 3))
    assert(r.contains(11, 8))
    assert(!r.contains(12, 8))
    assert(!r.contains(11, 9))
    assert(!r.contains(1, 3))

  test("inset shrinks every side and never goes negative"):
    assertEquals(r.inset(1), Rect(3, 4, 8, 4))
    assertEquals(r.inset(2, 1), Rect(4, 4, 6, 4))
    assertEquals(r.inset(4).w, 2)
    assertEquals(r.inset(4).h, 0)
    assertEquals(r.inset(10).w, 0)

  test("intersect"):
    assertEquals(r.intersect(Rect(0, 0, 5, 5)), Rect(2, 3, 3, 2))
    assertEquals(r.intersect(r), r)
    assert(r.intersect(Rect(50, 50, 3, 3)).isEmpty)

  test("row is a band of height 1"):
    assertEquals(r.row(0), Rect(2, 3, 10, 1))
    assertEquals(r.row(5), Rect(2, 8, 10, 1))

  test("splitTop and splitBottom clamp to the height"):
    assertEquals(r.splitTop(2), (Rect(2, 3, 10, 2), Rect(2, 5, 10, 4)))
    assertEquals(r.splitBottom(2), (Rect(2, 3, 10, 4), Rect(2, 7, 10, 2)))
    assertEquals(r.splitTop(99), (r, Rect(2, 9, 10, 0)))
    assertEquals(r.splitBottom(-1), (r, Rect(2, 9, 10, 0)))

  test("splitLeft and splitRight clamp to the width"):
    assertEquals(r.splitLeft(4), (Rect(2, 3, 4, 6), Rect(6, 3, 6, 6)))
    assertEquals(r.splitRight(4), (Rect(2, 3, 6, 6), Rect(8, 3, 4, 6)))
    assertEquals(r.splitLeft(0), (Rect(2, 3, 0, 6), r))
    assertEquals(r.splitRight(20), (Rect(2, 3, 0, 6), r))

  test("rows and columns cut consecutive bands, clamped at the end"):
    assertEquals(r.rows(Seq(1, 3, 1)), Vector(Rect(2, 3, 10, 1), Rect(2, 4, 10, 3), Rect(2, 7, 10, 1)))
    assertEquals(r.rows(Seq(4, 4, 4)), Vector(Rect(2, 3, 10, 4), Rect(2, 7, 10, 2), Rect(2, 9, 10, 0)))
    assertEquals(r.columns(Seq(3, 7)), Vector(Rect(2, 3, 3, 6), Rect(5, 3, 7, 6)))
    assertEquals(r.columns(Seq(8, 8)), Vector(Rect(2, 3, 8, 6), Rect(10, 3, 2, 6)))
    assertEquals(r.columns(Nil), Vector.empty)
