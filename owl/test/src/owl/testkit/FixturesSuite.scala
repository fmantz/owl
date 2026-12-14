// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

class FixturesSuite extends munit.FunSuite:
  test("reads an embedded fixture as UTF-8"):
    assertEquals(Fixtures.read("hello.txt"), "owl fixture ok\nline 2 · ✓\n")

  test("fails clearly for a missing fixture"):
    val e = intercept[IllegalArgumentException](Fixtures.read("does-not-exist.txt"))
    assert(e.getMessage.contains("fixtures/does-not-exist.txt"), e.getMessage)
