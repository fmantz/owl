// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.ui.{Rect, Role, ScreenBuffer, Span, Theme}
import ColumnWidth.{Fixed, Flex}

class TableSuite extends munit.FunSuite:
  private val columns = Seq(
    Column("Name", Flex()),
    Column("Size", Fixed(9), Align.Right),
    Column("%", Fixed(4), Align.Right)
  )

  private def row(name: String, size: String, pct: String, nameRole: Role = Role.Normal): Table.Row =
    Seq(Table.cell(name, nameRole), Table.cell(size), Table.cell(pct))

  private val rows = Vector(
    row("..", "", ""),
    row("build/", "412.3 MiB", "62%", Role.Heading),
    row("src/", "120.0 KiB", "1%", Role.Heading),
    row("a-very-long-file-name.txt", "512 B", "0%")
  )

  test("snapshot: header, aligned cells, cut text and the selected row"):
    val buf = ScreenBuffer(32, 7)
    Table.draw(buf, Rect(1, 1, 30, 5), columns, rows.size, ListCursor(1, 0))(rows)
    assertEquals(
      buf.lines,
      Vector(
        " " * 32,
        " Name                 Size    % ",
        " ..                             ",
        " build/          412.3 MiB  62% ",
        " src/            120.0 KiB   1% ",
        " a-very-long-fi…     512 B   0% ",
        " " * 32
      )
    )

  test("styles: heading row, selection across the full width, span roles elsewhere"):
    val buf = ScreenBuffer(30, 5)
    Table.draw(buf, buf.rect, columns, rows.size, ListCursor(1, 0))(rows)
    assertEquals(buf.styleAt(0, 0), Theme(Role.Heading))
    assertEquals(buf.styleAt(4, 0), Theme(Role.Normal))
    assertEquals(buf.styleAt(0, 1), Theme(Role.Normal))
    for x <- 0 until 30 do assertEquals(buf.styleAt(x, 2), Theme(Role.Selection), s"column $x")
    assertEquals(buf.styleAt(0, 3), Theme(Role.Heading))
    assertEquals(buf.styleAt(4, 3), Theme(Role.Normal))
    assertEquals(buf.styleAt(20, 3), Theme(Role.Normal))

  test("a long cell is sanitized and cut to its column"):
    val buf = ScreenBuffer(30, 2)
    val long = row("tab\there-é" + "x" * 100000 + "\u001b", "1 B", "0%")
    Table.draw(buf, buf.rect, columns, 1, ListCursor(0, 0))(Vector(long))
    assertEquals(buf.lines(1), "tab here-éxxxx…       1 B   0%")

  test("without highlight no row is selected"):
    val buf = ScreenBuffer(30, 5)
    Table.draw(buf, buf.rect, columns, rows.size, ListCursor(1, 0), highlight = false)(rows)
    assertEquals(buf.styleAt(10, 2), Theme(Role.Normal))
    assertEquals(buf.styleAt(0, 2), Theme(Role.Heading))

  test("the body scrolls to keep the selection visible"):
    val many = Vector.tabulate(10)(i => row(s"item$i", s"$i B", ""))
    val buf = ScreenBuffer(30, 4)
    Table.draw(buf, buf.rect, columns, many.size, ListCursor(7, 0))(many)
    assertEquals(buf.lines.map(_.take(6)), Vector("Name  ", "item5 ", "item6 ", "item7 "))
    assertEquals(buf.styleAt(0, 3), Theme(Role.Selection))
    Table.draw(buf, buf.rect, columns, many.size, ListCursor(2, 1))(many)
    assertEquals(buf.lines.map(_.take(6)), Vector("Name  ", "item1 ", "item2 ", "item3 "))
    assertEquals(buf.styleAt(0, 2), Theme(Role.Selection))

  test("only the rows on screen are built"):
    val built = collection.mutable.ArrayBuffer.empty[Int]
    val buf = ScreenBuffer(30, 4)
    Table.draw(buf, buf.rect, columns, 100000, ListCursor(50001, 49999)): i =>
      built += i
      row(s"item$i", s"$i B", "")
    assertEquals(built.toVector, Vector(49999, 50000, 50001))
    assertEquals(buf.lines.map(_.take(10)), Vector("Name      ", "item49999 ", "item50000 ", "item50001 "))

  test("an empty table shows the header and blank rows, earlier content is cleared"):
    val buf = ScreenBuffer(30, 3)
    buf.put(0, 2, "garbage", Theme(Role.Selection))
    Table.draw(buf, buf.rect, columns, 0, ListCursor())(_ => fail("no row to build"))
    assertEquals(buf.lines(1), " " * 30)
    assertEquals(buf.lines(2), " " * 30)
    assertEquals(buf.styleAt(0, 2), Theme(Role.Normal))

  test("missing cells are blank, multi-span cells keep their roles, text is sanitized"):
    val buf = ScreenBuffer(30, 3)
    val spans = Seq(Span("→ ", Role.Normal), Span("link", Role.Disabled), Span(" 日", Role.Normal))
    val cells = Vector(Seq(spans), Seq(Table.cell("x\ny")))
    Table.draw(buf, buf.rect, columns, cells.size, ListCursor(1, 0))(cells)
    assertEquals(buf.lines(1), "→ link 日" + " " * 21)
    assert(buf.cell(8, 1).isContinuation)
    assertEquals(buf.lines(2), "xy" + " " * 28)
    assertEquals(buf.styleAt(2, 1), Theme(Role.Disabled))
    assertEquals(buf.styleAt(7, 1), Theme(Role.Normal))

  test("a header-only area and an empty area work"):
    val buf = ScreenBuffer(30, 2)
    Table.draw(buf, Rect(0, 0, 30, 1), columns, rows.size, ListCursor())(rows)
    assertEquals(buf.lines, Vector("Name                 Size    %", " " * 30))
    Table.draw(buf, Rect(0, 1, 0, 0), columns, rows.size, ListCursor())(rows)
    assertEquals(buf.lines(1), " " * 30)

  test("flex columns share the free width by weight"):
    assertEquals(
      Table.widths(Seq(Column("a", Flex(1)), Column("b", Fixed(5)), Column("c", Flex(2))), 20),
      Vector(5, 5, 8)
    )
    assertEquals(Table.widths(Seq(Column("a", Flex()), Column("b", Flex())), 10), Vector(5, 4))
    assertEquals(Table.widths(Seq(Column("a", Flex(0)), Column("b", Flex(-3))), 11), Vector(5, 5))
    assertEquals(Table.widths(Seq(Column("a", Fixed(3))), 10), Vector(3))
    assertEquals(Table.widths(Nil, 10), Vector.empty)

  test("columns past the right edge are cut"):
    val three = Seq(Column("a", Fixed(10)), Column("b", Fixed(10)), Column("c", Fixed(10)))
    assertEquals(Table.widths(three, 25), Vector(10, 10, 3))
    assertEquals(Table.widths(three, 10), Vector(10, 0, 0))
    assertEquals(Table.widths(Seq(Column("a", Fixed(4)), Column("b", Flex())), 3), Vector(3, 0))
    val buf = ScreenBuffer(14, 2)
    val cut = Vector(Seq(Table.cell("abcdefghijkl"), Table.cell("xyz")))
    Table.draw(buf, buf.rect, three, cut.size, ListCursor())(cut)
    assertEquals(buf.lines(1), "abcdefghi… xyz")
