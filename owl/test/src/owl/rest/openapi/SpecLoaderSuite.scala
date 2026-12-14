// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

class SpecLoaderSuite extends munit.FunSuite:
  test("text starting with { is read as JSON"):
    assertEquals(
      SpecLoader.load("""  {"openapi": "3.0.0", "n": 1}""", "x.json"),
      Right(ujson.Obj("openapi" -> ujson.Str("3.0.0"), "n" -> ujson.Num(1)))
    )

  test("a byte order mark is skipped"):
    assertEquals(SpecLoader.load("\uFEFF{\"a\": true}", ""), Right(ujson.Obj("a" -> ujson.True)))

  test("other text is read as YAML"):
    assertEquals(
      SpecLoader.load("openapi: 3.1.0\ninfo:\n  title: T\n", "spec"),
      Right(ujson.read("""{"openapi":"3.1.0","info":{"title":"T"}}"""))
    )

  test("a flow mapping that is not JSON falls back to YAML"):
    assertEquals(
      SpecLoader.load("{openapi: 3.0.1, paths: {}}", "spec"),
      Right(ujson.read("""{"openapi":"3.0.1","paths":{}}"""))
    )

  test("text declared as JSON is not parsed again as YAML"):
    val loaded = SpecLoader.load("{openapi: 3.0.1, paths: {}}", "spec", json = true)
    assert(loaded.swap.exists(_.startsWith("spec: invalid JSON")), loaded)
    assertEquals(SpecLoader.load("openapi: 3.0.1\n", "spec", json = true), Right(ujson.Obj("openapi" -> "3.0.1")))

  test("JSON nested deeper than MaxDepth is rejected before parsing, also as YAML"):
    def nested(n: Int) = s"""{"a": ${"[" * n}${"]" * n}}"""
    assert(SpecLoader.load(nested(Json.MaxDepth), "spec").isRight)
    for json <- List(true, false) do
      assertEquals(
        SpecLoader.load(nested(Json.MaxDepth + 1), "spec", json),
        Left("spec: nested deeper than 1000 levels")
      )
    assertEquals(SpecLoader.load(s"""{"a": "${"[" * 2000}"}""", "spec"), Right(ujson.Obj("a" -> "[" * 2000)))

  test("errors name the source"):
    val json = SpecLoader.load("""{"openapi": [1, 2""", "http://h/openapi.json")
    assert(json.swap.exists(_.startsWith("http://h/openapi.json: invalid JSON")), json)
    val yaml = SpecLoader.load("a: [1, 2\nb: c: d\n", "http://h/openapi.yaml")
    assert(yaml.swap.exists(_.startsWith("http://h/openapi.yaml: invalid YAML")), yaml)
    assertEquals(SpecLoader.load(" \n ", "spec"), Left("spec: empty document"))
    assertEquals(SpecLoader.load("", ""), Left("empty document"))

  test("the same spec in JSON and YAML loads to the same value"):
    for v <- List("2.0", "3.0", "3.1") do
      val json = SpecLoader.load(owl.testkit.Fixtures.read(s"openapi/petstore-$v.json"), "json")
      val yaml = SpecLoader.load(owl.testkit.Fixtures.read(s"openapi/petstore-$v.yaml"), "yaml")
      assert(json.isRight, json)
      assertEquals(yaml, json, s"petstore-$v")
