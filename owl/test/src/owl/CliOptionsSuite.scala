// Created by Claude Code
// Checked by Florian Mantz
package owl

import owl.app.FeatureId

class CliOptionsSuite extends munit.FunSuite:
  private def ok(args: String*): CliOptions =
    CliOptions.parse(args) match
      case Right(opts) => opts
      case Left(error) => fail(s"expected success for ${args.mkString(" ")}, got: $error")

  private def err(args: String*): String =
    CliOptions.parse(args) match
      case Left(error) => error
      case Right(opts) => fail(s"expected an error for ${args.mkString(" ")}, got: $opts")

  test("no arguments gives the defaults"):
    assertEquals(ok(), CliOptions())
    assertEquals(CliOptions().feature, FeatureId.Files)
    assert(!CliOptions().help)

  test("--feature selects each feature"):
    assertEquals(ok("--feature", "files").feature, FeatureId.Files)
    assertEquals(ok("--feature", "net").feature, FeatureId.Network)
    assertEquals(ok("--feature", "proc").feature, FeatureId.Processes)
    assertEquals(ok("--feature", "rest").feature, FeatureId.Rest)

  test("each value option with a separate value"):
    assertEquals(ok("--path", "/tmp").path, Some("/tmp"))
    assertEquals(ok("--subnet", "192.168.1.0/24").subnet, Some("192.168.1.0/24"))
    assertEquals(ok("--ports", "22,80,8000-8100").ports, Some("22,80,8000-8100"))
    assertEquals(ok("--host", "localhost:8080").host, Some("localhost:8080"))

  test("each value option with --opt=value"):
    assertEquals(ok("--feature=net").feature, FeatureId.Network)
    assertEquals(ok("--path=/var/log").path, Some("/var/log"))
    assertEquals(ok("--subnet=10.0.0.0/8").subnet, Some("10.0.0.0/8"))
    assertEquals(ok("--ports=all").ports, Some("all"))
    assertEquals(ok("--host=api.example.com").host, Some("api.example.com"))

  test("a value may itself contain '='"):
    assertEquals(ok("--path=/tmp/a=b").path, Some("/tmp/a=b"))

  test("options combine and the last one wins"):
    assertEquals(
      ok("--feature", "net", "--subnet=10.0.0.0/24", "--ports", "common", "--feature=proc"),
      CliOptions(feature = FeatureId.Processes, subnet = Some("10.0.0.0/24"), ports = Some("common"))
    )

  test("subnet and ports are kept as raw strings"):
    assertEquals(ok("--subnet", "not-a-cidr", "--ports", "x-y").subnet, Some("not-a-cidr"))

  test("--help and -h"):
    assert(ok("--help").help)
    assert(ok("-h").help)
    assert(ok("--feature", "net", "-h").help)

  test("unknown options are rejected"):
    assertEquals(err("--verbose"), "unknown option: --verbose")
    assertEquals(err("--verbose=1"), "unknown option: --verbose")
    assertEquals(err("-x"), "unknown option: -x")
    assertEquals(err("stray"), "unexpected argument: stray")

  test("missing values are rejected"):
    assertEquals(err("--path"), "missing value for --path")
    assertEquals(err("--path="), "missing value for --path")
    assertEquals(err("--subnet", "--ports", "22"), "missing value for --subnet")

  test("flags take no value"):
    assertEquals(err("--help=yes"), "option --help takes no value")

  test("bad feature names are rejected"):
    val e = err("--feature", "disk")
    assert(e.startsWith("unknown feature: disk"), e)
    assert(e.contains("files, net, proc, rest"), e)
    assert(err("--feature=Files").startsWith("unknown feature: Files"))

  test("usage matches the spec synopsis"):
    assert(
      CliOptions.usage.startsWith(
        "Usage: owl [--feature files|net|proc|rest] [--path <dir>] [--subnet <cidr>] [--ports <spec>] " +
          "[--host <host[:port]>]"
      )
    )
