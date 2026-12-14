// Created by Claude Code
// Checked by Florian Mantz
package owl.ui.widgets

import owl.util.Text

class SpinnerSuite extends munit.FunSuite:
  test("the spinner cycles through four single-cell frames"):
    assertEquals((0 until 4).map(Spinner.frame).toList, List("|", "/", "-", "\\"))
    assertEquals(Spinner.frame(4), Spinner.frame(0))
    assertEquals(Spinner.frame(1001), Spinner.frame(1))
    for t <- 0 until 4 do assertEquals(Text.width(Spinner.frame(t)), 1)

  test("negative and extreme ticks work"):
    assertEquals(Spinner.frame(-1), "\\")
    assertEquals(Spinner.frame(Int.MinValue), Spinner.frame(0))
    assertEquals(Spinner.frame(Int.MaxValue), "\\")
