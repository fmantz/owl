// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

class SparklineSuite extends munit.FunSuite:
  test("values are scaled to the largest one"):
    assertEquals(Sparkline.render(Seq(0, 1, 2, 3, 4, 5, 6, 7), 8), "▁▂▃▄▅▆▇█")
    assertEquals(Sparkline.render(Seq(0, 70, 35, 140), 4), "▁▅▃█")
    assertEquals(Sparkline.render(Seq(5, 5, 5), 3), "███")

  test("the newest value is on the right and older values drop out on the left"):
    assertEquals(Sparkline.render(Seq(100, 0, 0, 1, 7), 3), "▁▂█")

  test("fewer values than the width are padded on the left"):
    assertEquals(Sparkline.render(Seq(1, 2), 5), "   ▅█")
    assertEquals(Sparkline.render(Nil, 3), "   ")

  test("zero, negative and NaN values get the lowest block"):
    assertEquals(Sparkline.render(Seq(0, 0, 0), 3), "▁▁▁")
    assertEquals(Sparkline.render(Seq(-4, Double.NaN, 8), 3), "▁▁█")

  test("the result is always exactly the width"):
    for n <- 0 to 10 do assertEquals(Sparkline.render(Seq.tabulate(n)(_.toDouble), 6).length, 6)
    assertEquals(Sparkline.render(Seq(1, 2, 3), 0), "")
    assertEquals(Sparkline.render(Seq(1, 2, 3), -1), "")

  test("a span wider than the width is merged into cells of the largest values, grouped from the newest"):
    assertEquals(Sparkline.render(Seq(7, 0, 0, 0, 0, 0), 3, 6), "█▁▁")
    assertEquals(Sparkline.render(Seq(1, 7, 2, 3, 0, 1), 3, 6), "█▄▂")
    assertEquals(Sparkline.render(Seq(9, 1, 2, 3, 4), 2, 4), "▅█")
    assertEquals(Sparkline.render(Seq(7, 0, 0), 3, 6), " █▁")
    assertEquals(Sparkline.render(Seq(1, 2, 3), 5, 3), "  ▃▆█")
    assertEquals(Sparkline.render(Seq(Double.NaN, 4), 1, 2), "█")
    assertEquals(Sparkline.render(Seq(1, 2), 0, 2), "")
