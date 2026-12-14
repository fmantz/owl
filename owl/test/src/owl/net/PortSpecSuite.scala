// Created by Claude Code
// Checked by Florian Mantz
package owl.net

class PortSpecSuite extends munit.FunSuite:
  private def spec(s: String): PortSpec = PortSpec.parse(s).fold(fail(_), identity)
  private def err(s: String): String = PortSpec.parse(s).swap.getOrElse(fail(s"accepted $s"))

  test("a list of ports and ranges, sorted and merged"):
    val s = spec("8000-8100,80,22")
    assertEquals(s, PortSpec.Custom(Vector(PortRange(22, 22), PortRange(80, 80), PortRange(8000, 8100))))
    assertEquals(s.ports.take(3), Vector(22, 80, 8000))
    assertEquals(s.ports.last, 8100)
    assertEquals(s.ports.size, 103)
    assertEquals(s.count, 103)
    assertEquals(s.text, "22,80,8000-8100")
    assertEquals(s.describe, "22,80,8000-8100 (103 ports)")

  test("spaces around entries and range bounds are ignored"):
    assertEquals(spec(" 22 , 80 ,8000 - 8002 "), spec("22,80,8000-8002"))

  test("overlapping, duplicate and adjacent entries are merged and ports deduplicated"):
    val s = spec("20-30,25-40,22,41,50-50,80,80")
    assertEquals(s.text, "20-41,50,80")
    assertEquals(s.ports, (20 to 41).toVector ++ Vector(50, 80))
    assertEquals(s.count, 24)
    assertEquals(spec("100-200,150-160").text, "100-200")

  test("a single port"):
    val s = spec("443")
    assertEquals(s.ports, Vector(443))
    assertEquals(s.describe, "443 (1 port)")
    assertEquals(spec("65535").ports, Vector(65535))
    assertEquals(spec("1").ports, Vector(1))

  test("common is the built-in list, case-insensitive"):
    assertEquals(spec("common"), PortSpec.Common)
    assertEquals(spec(" Common "), PortSpec.Common)
    assertEquals(PortSpec.Common.ports, Services.common)
    assertEquals(PortSpec.Common.count, Services.common.size)
    assertEquals(PortSpec.Common.text, "common")
    assertEquals(PortSpec.Common.describe, s"common (${Services.common.size} ports)")

  test("all is every port from 1 to 65535"):
    assertEquals(spec("ALL"), PortSpec.All)
    val ports = PortSpec.All.ports
    assertEquals(ports.size, 65535)
    assertEquals(ports.head, 1)
    assertEquals(ports.last, 65535)
    assertEquals(PortSpec.All.count, 65535)
    assertEquals(PortSpec.All.describe, "all (1–65535)")

  test("text parses back to the same spec"):
    for s <- List(PortSpec.Common, PortSpec.All, spec("22,80,8000-8100"), spec("1-65535")) do
      assertEquals(PortSpec.parse(s.text), Right(s))

  test("large ranges are counted with grouped digits"):
    assertEquals(spec("1-2000").describe, "1-2000 (2 000 ports)")

  test("errors name the offending entry"):
    assertEquals(err(""), "no ports given; use e.g. 22,80,8000-8100, common or all")
    assertEquals(err("  "), "no ports given; use e.g. 22,80,8000-8100, common or all")
    assertEquals(err("22,ssh"), "invalid port \"ssh\"")
    assertEquals(err("22,0"), "port \"0\" is out of range (1–65535)")
    assertEquals(err("65536"), "port \"65536\" is out of range (1–65535)")
    assertEquals(err("99999999999"), "port \"99999999999\" is out of range (1–65535)")
    assertEquals(err("1-70000"), "port range \"1-70000\" is out of range (1–65535)")
    assertEquals(err("0-10"), "port range \"0-10\" is out of range (1–65535)")
    assertEquals(err("80,100-50"), "port range \"100-50\" starts above its end")
    assertEquals(err("8000-"), "invalid port range \"8000-\"")
    assertEquals(err("-80"), "invalid port range \"-80\"")
    assertEquals(err("1-2-3"), "invalid port range \"1-2-3\"")
    assertEquals(err("22,,80"), "empty entry in port list \"22,,80\"")
    assertEquals(err("22,"), "empty entry in port list \"22,\"")
    assertEquals(err("common,22"), "invalid port \"common\"")
    assertEquals(err("22.5"), "invalid port \"22.5\"")
