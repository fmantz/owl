// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

class TargetSuite extends munit.FunSuite:
  private def host(h: String, port: Option[Int] = None): Either[String, Target] = Right(Target.Host(h, port))

  test("host names and IPv4 addresses, with or without a port"):
    assertEquals(Target.parse("localhost"), host("localhost"))
    assertEquals(Target.parse("  LocalHost. "), host("localhost"))
    assertEquals(Target.parse("10.0.0.5"), host("10.0.0.5"))
    assertEquals(Target.parse("api.local:8080"), host("api.local", Some(8080)))
    assertEquals(Target.parse("my-api.example.com:443"), host("my-api.example.com", Some(443)))

  test("IPv6 addresses in brackets take a port; bare ones don't"):
    assertEquals(Target.parse("[::1]:8080"), host("::1", Some(8080)))
    assertEquals(Target.parse("[::1]"), host("::1"))
    assertEquals(Target.parse("::1"), host("::1"))
    assertEquals(Target.parse("[FD00::A]:80"), host("fd00::a", Some(80)))
    assertEquals(Target.parse("[::ffff:10.0.0.1]"), host("::ffff:10.0.0.1"))
    assertEquals(Target.parse("1:2:3:4:5:6:7:8"), host("1:2:3:4:5:6:7:8"))

  test("full http and https URLs become spec URLs"):
    assertEquals(
      Target.parse("http://localhost:8080/openapi.json"),
      Right(Target.SpecUrl("http://localhost:8080/openapi.json"))
    )
    assertEquals(
      Target.parse(" HTTPS://Api.Example.com/v1/spec.yaml?x=1 "),
      Right(Target.SpecUrl("https://Api.Example.com/v1/spec.yaml?x=1"))
    )
    assertEquals(
      Target.parse("http://[::1]:8080/openapi.json"),
      Right(Target.SpecUrl("http://[::1]:8080/openapi.json"))
    )

  test("invalid input is a readable Left"):
    val cases = Vector(
      "" -> "Enter a host",
      "ftp://host/spec" -> "Only http:// and https://",
      "api.local/openapi.json" -> "starts with http:// or https://",
      "host:0" -> "\"0\" is not a port",
      "host:70000" -> "\"70000\" is not a port",
      "host:+80" -> "\"+80\" is not a port",
      "host:" -> "\"\" is not a port",
      "999.1.1.1" -> "invalid IPv4 address",
      "bad_host" -> "\"bad_host\" is not a valid host name",
      "-bad.example" -> "is not a valid host name",
      "a..b" -> "is not a valid host name",
      "[::1" -> "Missing ]",
      "[::1]x" -> "Unexpected \"x\"",
      "[1.2.3.4]" -> "not a valid IPv6 address",
      "1:2:3" -> "not a valid IPv6 address",
      "1::2::3" -> "not a valid IPv6 address",
      "1.2.3.4::" -> "not a valid IPv6 address",
      "http://" -> "has no host",
      "http://ho st/spec" -> "must not contain spaces",
      "http://user@host/spec" -> "user name",
      "http://bad_host/spec" -> "not a valid host name"
    )
    for (input, expected) <- cases do
      val result = Target.parse(input)
      assert(result.swap.exists(_.contains(expected)), s"$input gave $result")

  test("the default target is localhost without a port"):
    assertEquals(Target.default, Target.Host("localhost", None))

  test("show writes the target as it is typed"):
    assertEquals(Target.default.show, "localhost")
    assertEquals(Target.Host("::1", Some(8080)).show, "[::1]:8080")
    assertEquals(Target.Host("api.local", Some(80)).show, "api.local:80")
    assertEquals(Target.SpecUrl("http://h/spec.json").show, "http://h/spec.json")
    for t <- Vector("localhost", "10.0.0.5:8080", "[::1]:8080", "https://h:8443/openapi.yaml") do
      assertEquals(Target.parse(t).map(_.show), Right(t))

  test("loopback means localhost, 127.0.0.0/8 and ::1"):
    assertEquals(
      Vector("localhost", "LOCALHOST", "127.0.0.1", "127.1.2.3", "::1").map(Target.isLoopback),
      Vector.fill(5)(true)
    )
    assertEquals(Vector("10.0.0.5", "api.local", "::2", "128.0.0.1").map(Target.isLoopback), Vector.fill(4)(false))

  test("origin is the host and port of a URL, the port defaulting by scheme"):
    assertEquals(Target.origin("http://api.local:8080/x"), Some(("api.local", 8080)))
    assertEquals(Target.origin("http://api.local/x"), Some(("api.local", 80)))
    assertEquals(Target.origin("https://[::1]/x"), Some(("::1", 443)))
    assertEquals(Target.origin("not a url"), None)
