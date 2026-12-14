// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.rest.openapi.*
import owl.testkit.Fixtures

class MarkdownExportSuite extends munit.FunSuite:
  private lazy val petstore: ApiSpec =
    SpecLoader
      .load(Fixtures.read("openapi/petstore-3.0.yaml"), "petstore-3.0.yaml")
      .flatMap(OpenApiParser.parse(_, Some("http://localhost:8080/openapi.yaml")))
      .fold(e => fail(e), identity)

  private lazy val petstoreLines: Vector[String] = MarkdownExport.render(petstore).linesIterator.toVector

  private def spec(endpoints: Endpoint*): ApiSpec =
    ApiSpec(SpecVersion.OpenApi30, "Test", "1", None, Vector.empty, endpoints.toVector, None)

  private def get(path: String, tags: String*): Endpoint =
    Endpoint("GET", path, tags.toVector, None, None, None, Vector.empty, None, Vector.empty)

  private def param(name: String, schema: ujson.Value, description: Option[String] = None): Param =
    Param(name, "query", required = false, Schema(schema), description, None, None)

  private def schema(fields: (String, ujson.Value)*): Schema = Schema(ujson.Obj.from(fields))

  /** The lines of the section that starts with the heading `heading`, up to the next heading of any level. */
  private def section(lines: Vector[String], heading: String): Vector[String] =
    val start = lines.indexOf(heading)
    assert(start >= 0, s"no heading $heading")
    lines.drop(start + 1).takeWhile(!_.startsWith("#"))

  /** The content of the first fenced `json` block in `lines`. */
  private def jsonBlock(lines: Vector[String]): String =
    lines.dropWhile(_ != "```json").drop(1).takeWhile(_ != "```").mkString("\n")

  test("tiny spec: full document"):
    val tiny = ApiSpec(
      specVersion = SpecVersion.OpenApi31,
      title = "Tiny API",
      version = "0.1",
      description = Some("Just pets.\n"),
      servers = Vector("https://tiny.example.com", "http://localhost:8080"),
      endpoints = Vector(
        Endpoint(
          method = "GET",
          path = "/pets/{id}",
          tags = Vector("pets"),
          summary = Some("Get a pet"),
          description = Some("Returns one pet."),
          operationId = Some("getPet"),
          params = Vector(
            Param("id", "path", required = true, schema("type" -> "integer"), Some("Pet id"), None, None),
            param("fields", ujson.Obj("type" -> "string"))
          ),
          body = None,
          responses = Vector(
            ApiResponse(
              "200",
              "The pet",
              Some(schema("type" -> "object", Refs.SourceKey -> "#/components/schemas/Pet"))
            ),
            ApiResponse("404", "Not found", None)
          )
        ),
        Endpoint(
          method = "POST",
          path = "/ping",
          tags = Vector.empty,
          summary = None,
          description = Some("Echo"),
          operationId = None,
          params = Vector.empty,
          body = Some(
            RequestBody(
              contentType = "application/json",
              schema = schema("type" -> "object", "properties" -> ujson.Obj("msg" -> ujson.Obj("type" -> "string"))),
              required = true,
              description = None,
              example = None
            )
          ),
          responses = Vector(ApiResponse("204", "Pong", None))
        )
      ),
      sourceUrl = None
    )
    val expected =
      """# Tiny API
        |
        |**Version:** 0.1 · **Format:** OpenAPI 3.1
        |
        |Just pets.
        |
        |**Base URLs:**
        |
        |- https://tiny.example.com
        |- http://localhost:8080
        |
        |## pets
        |
        |### GET /pets/{id}
        |
        |Get a pet
        |
        |Returns one pet.
        |
        |**Parameters**
        |
        || Name | In | Type | Required | Description |
        || --- | --- | --- | --- | --- |
        || `id` | path | `integer` | yes | Pet id |
        || `fields` | query | `string` | no |  |
        |
        |**Responses**
        |
        || Status | Description | Schema |
        || --- | --- | --- |
        || 200 | The pet | `Pet` |
        || 404 | Not found |  |
        |
        |## default
        |
        |### POST /ping
        |
        |Echo
        |
        |_No parameters_
        |
        |**Request body** (`application/json`, required)
        |
        |Schema: `object`
        |
        |```json
        |{
        |  "type": "object",
        |  "properties": {
        |    "msg": {
        |      "type": "string"
        |    }
        |  }
        |}
        |```
        |
        |**Responses**
        |
        || Status | Description | Schema |
        || --- | --- | --- |
        || 204 | Pong |  |
        |""".stripMargin
    assertNoDiff(MarkdownExport.render(tiny), expected)
    assertEquals(MarkdownExport.render(tiny), expected)

  test("petstore 3.0: header with version, description and base URLs"):
    assertEquals(
      petstoreLines.take(13),
      Vector(
        "# Swagger Petstore",
        "",
        "**Version:** 1.0.7 · **Format:** OpenAPI 3.0",
        "",
        "**Source:** http://localhost:8080/openapi.yaml",
        "",
        "A sample pet store server.",
        "Pets can be added, found and removed.",
        "",
        "**Base URLs:**",
        "",
        "- https://api.petstore.example.com/v3",
        "- http://localhost:8080/api/v3"
      )
    )

  test("petstore 3.0: tag sections in first-appearance order, untagged under default"):
    assertEquals(
      petstoreLines.filter(_.startsWith("#")),
      Vector(
        "# Swagger Petstore",
        "## pet",
        "### PUT /pet",
        "### POST /pet",
        "### GET /pet/findByStatus",
        "### GET /pet/{petId}",
        "### DELETE /pet/{petId}",
        "## store",
        "### GET /store/inventory",
        "## default",
        "### GET /health"
      )
    )

  test("petstore 3.0: summary, description and parameter rows"):
    val find = section(petstoreLines, "### GET /pet/findByStatus")
    assert(find.contains("Finds pets by status"))
    assert(find.contains("Multiple status values can be provided with comma separated strings."))
    assert(find.contains("| Name | In | Type | Required | Description |"))
    assert(find.contains("| `status` | query | `string` | no | Status values that need to be considered for filter |"))
    assert(find.contains("| `limit` | query | `integer(int32)` | no | Maximum number of pets to return |"))
    val byId = section(petstoreLines, "### GET /pet/{petId}")
    assert(byId.contains("| `petId` | path | `integer(int64)` | yes | ID of pet |"))
    val delete = section(petstoreLines, "### DELETE /pet/{petId}")
    assert(delete.contains("| `api_key` | header | `string` | no |  |"))
    assert(delete.contains("| `petId` | path | `integer(int64)` | yes | Pet id to delete |"))
    assert(section(petstoreLines, "### GET /health").contains("_No parameters_"))

  test("petstore 3.0: request body as content type, label and resolved JSON schema"):
    val add = section(petstoreLines, "### POST /pet")
    assert(add.contains("**Request body** (`application/json`, required)"))
    assert(add.contains("Pet object that needs to be added to the store"))
    assert(add.contains("Schema: `Pet`"))
    val json = jsonBlock(add)
    assert(!json.contains("x-owl"), json)
    val pet = ujson.read(json)
    assertEquals(pet("required"), ujson.Arr("name", "photoUrls"))
    assertEquals(pet("properties")("category")("properties")("name")("example"), ujson.Str("Dogs"))
    assertEquals(pet("properties")("tags")("items")("type"), ujson.Str("object"))
    assert(json.startsWith("{\n  \"required\": ["), json)
    assert(!section(petstoreLines, "### GET /pet/{petId}").exists(_.startsWith("**Request body**")))

  test("petstore 3.0: responses with status, description and schema label"):
    val add = section(petstoreLines, "### POST /pet")
    assert(add.contains("| Status | Description | Schema |"))
    assert(add.contains("| 200 | Successful operation | `Pet` |"))
    assert(add.contains("| 405 | Invalid input |  |"))
    assert(section(petstoreLines, "### GET /pet/{petId}").contains("| 404 | Pet not found |  |"))
    assert(
      section(petstoreLines, "### GET /pet/findByStatus").contains("| 200 | successful operation | `array<Pet>` |")
    )
    assert(
      section(petstoreLines, "### GET /store/inventory").contains(
        "| 200 | successful operation | `map<integer(int32)>` |"
      )
    )
    assert(section(petstoreLines, "### GET /health").contains("| default | Service is up | `string` |"))

  test("petstore 3.0: the output is deterministic and ends with one newline"):
    val text = MarkdownExport.render(petstore)
    assertEquals(MarkdownExport.render(petstore), text)
    assert(text.endsWith("| default | Service is up | `string` |\n"))
    assert(!text.linesIterator.exists(_.endsWith(" ")), "no trailing spaces")

  test("pipes and line breaks in cells are escaped"):
    val e = get("/search").copy(
      params = Vector(param("q", ujson.Obj("type" -> ujson.Arr("string", "null")), Some("a | b\r\nc\n"))),
      responses = Vector(
        ApiResponse(
          "200",
          "one|two\nthree",
          Some(schema("oneOf" -> ujson.Arr(schema("type" -> "string").json, schema("type" -> "integer").json)))
        )
      )
    )
    val lines = MarkdownExport.render(spec(e)).linesIterator.toVector
    assert(lines.contains("| `q` | query | `string\\|null` | no | a \\| b<br>c |"), lines.mkString("\n"))
    assert(lines.contains("| 200 | one\\|two<br>three | `oneOf<string\\|integer>` |"), lines.mkString("\n"))

  test("headings stay on one line"):
    val e = get("/a\nb", "multi\nline")
    val lines = MarkdownExport.render(spec(e).copy(title = "Two\nLines")).linesIterator.toVector
    assert(lines.contains("# Two Lines"))
    assert(lines.contains("## multi line"))
    assert(lines.contains("### GET /a b"))

  test("an unresolved body schema is shown by its label only"):
    val unresolved = schema("$ref" -> "other.yaml#/Pet", Refs.UnresolvedKey -> true)
    val e = get("/x").copy(body = Some(RequestBody("application/json", unresolved, required = false, None, None)))
    val lines = MarkdownExport.render(spec(e)).linesIterator.toVector
    assert(lines.contains("**Request body** (`application/json`)"))
    assert(lines.contains("Schema: `unresolved: other.yaml#/Pet`"))
    assert(!lines.exists(_.startsWith("```")))

  test("a cyclic ref keeps its $ref in the JSON block, without the marker"):
    val node = schema(
      "type" -> "object",
      "properties" -> ujson.Obj("next" -> ujson.Obj("$ref" -> "#/components/schemas/Node", Refs.CyclicKey -> true)),
      Refs.SourceKey -> "#/components/schemas/Node"
    )
    val e = get("/x").copy(body = Some(RequestBody("application/json", node, required = true, None, None)))
    val lines = MarkdownExport.render(spec(e)).linesIterator.toVector
    assert(lines.contains("Schema: `Node`"))
    assertEquals(
      ujson.read(jsonBlock(lines)),
      ujson.Obj(
        "type" -> "object",
        "properties" -> ujson.Obj("next" -> ujson.Obj("$ref" -> "#/components/schemas/Node"))
      )
    )

  test("a schema inlined many times is written out once, then as its $ref"):
    // L0 refers to L1 twice, L1 to L2 twice, ...: writing out every use would give 2^30 copies
    val levels = (0 until 30).map(i =>
      s"\"L$i\": {\"type\": \"object\", \"properties\": {\"a\": {\"$$ref\": \"#/defs/L${i + 1}\"}, \"b\": {\"$$ref\": \"#/defs/L${i + 1}\"}}}"
    )
    val root =
      ujson.read(s"""{"use": {"$$ref": "#/defs/L0"}, "defs": {${levels.mkString(",")}, "L30": {"type": "string"}}}""")
    val body = Schema(Refs.resolve(root)("use"))
    val e = get("/x").copy(body = Some(RequestBody("application/json", body, required = true, None, None)))
    val json = ujson.read(jsonBlock(MarkdownExport.render(spec(e)).linesIterator.toVector))
    assertEquals(json("properties")("a")("properties")("a")("type"), ujson.Str("object"))
    assertEquals(json("properties")("b"), ujson.Obj("$ref" -> "#/defs/L1"))
    assertEquals(json("properties")("a")("properties")("b"), ujson.Obj("$ref" -> "#/defs/L2"))

  test("an array inlined many times is written out once, then as \"…\""):
    // C40 = [C39, C39], C39 = [C38, C38], ...: writing out every use would give 2^40 copies
    val levels = (1 to 40).map(i => s"\"C$i\": [{\"$$ref\": \"#/defs/C${i - 1}\"}, {\"$$ref\": \"#/defs/C${i - 1}\"}]")
    val root = ujson.read(s"""{"use": {"type": "array", "example": {"$$ref": "#/defs/C40"}},
      "defs": {${levels.mkString(",")}, "C0": [1, 2]}}""")
    val body = Schema(Refs.resolve(root)("use"))
    val e = get("/x").copy(body = Some(RequestBody("application/json", body, required = true, None, None)))
    val example = ujson.read(jsonBlock(MarkdownExport.render(spec(e)).linesIterator.toVector))("example")
    val first = (1 to 40).foldLeft(ujson.Arr(1, 2))((inner, _) => ujson.Arr(inner, "…"))
    assertEquals(example, first)

  test("a very deep body schema is written out to 64 levels, then as \"…\""):
    val deep = (1 to 500).foldLeft[ujson.Value](ujson.Obj("type" -> "string"))((inner, _) => ujson.Obj("a" -> inner))
    val e = get("/x").copy(body = Some(RequestBody("application/json", Schema(deep), required = true, None, None)))
    val json = ujson.read(jsonBlock(MarkdownExport.render(spec(e)).linesIterator.toVector))
    val cut = (1 to 63).foldLeft(json)((node, _) => node("a"))
    assertEquals(cut, ujson.Obj("a" -> "…"))

  test("a huge body schema is cut at 1 MiB, and the walk stops there"):
    // one object shared by both fields on each of 40 levels, without a ref name: 2^40 objects to write out in full
    val shared = (1 to 40).foldLeft[ujson.Value](ujson.Obj("type" -> "string"))((inner, _) =>
      ujson.Obj("a" -> inner, "b" -> inner)
    )
    val e = get("/x").copy(body = Some(RequestBody("application/json", Schema(shared), required = true, None, None)))
    val block = jsonBlock(MarkdownExport.render(spec(e)).linesIterator.toVector)
    assert(block.endsWith("…"), block.takeRight(100))
    assert(block.length > 1024 * 1024 && block.length < 1024 * 1024 + 100, block.length.toString)

  test("write gives the text of render, block by block"):
    val writes = Vector.newBuilder[Int]
    val text = java.io.StringWriter()
    val out = new java.io.Writer:
      def write(cs: Array[Char], off: Int, len: Int): Unit =
        writes += len
        text.write(cs, off, len)
      def flush(): Unit = ()
      def close(): Unit = ()
    val many = spec((1 to 100).map(i => get(s"/items/$i", s"tag$i"))*)
    MarkdownExport.write(many, out)
    assertEquals(text.toString, MarkdownExport.render(many))
    assert(writes.result().max < text.toString.length / 100, (writes.result().max, text.toString.length))

  /** `n` endpoints whose bodies each write out one shared schema of about `size` characters. */
  private def sharedSchema(n: Int, size: Int): ApiSpec =
    val shared = schema("type" -> "string", "description" -> "x" * size, Refs.SourceKey -> "#/components/schemas/Big")
    val body = RequestBody("application/json", shared, required = true, None, None)
    spec((1 to n).map(i => get(s"/items/$i").copy(body = Some(body)))*)

  test("write cuts the document between blocks at the limit, with a note, and says so"):
    val big = sharedSchema(100, 1000)
    val whole = MarkdownExport.render(big)
    assert(whole.length > 100000, whole.length)
    assert(!whole.contains("_Cut at"), "no note below the limit")
    assert(MarkdownExport.write(big, java.io.StringWriter()), "below the limit")

    val out = java.io.StringWriter()
    assert(!MarkdownExport.write(big, out, maxBytes = 10000), "over the limit")
    val note = "\n\n_Cut at 9.8 KiB: the rest of the document is missing._\n"
    val text = out.toString
    assert(text.endsWith(note), text.takeRight(100))
    assert(text.length - note.length <= 10000, text.length)
    assert(whole.startsWith(text.stripSuffix(note) + "\n\n"), "the blocks before the cut are whole")
    assertEquals(text.linesIterator.count(_.startsWith("```")) % 2, 0, "no fence is left open")

  test("write counts the limit in UTF-8 bytes"):
    val wide = spec(get("/x").copy(description = Some("ä" * 1000)))
    assert(MarkdownExport.write(wide, java.io.StringWriter(), maxBytes = 2500))
    assert(!MarkdownExport.write(wide, java.io.StringWriter(), maxBytes = 1500))

  test("write reports each endpoint before it is written, once per tag, and stops when the step throws"):
    val steps = Vector.newBuilder[(Int, Int)]
    MarkdownExport.write(spec(get("/a", "x", "y"), get("/b")), java.io.StringWriter(), step = (d, t) => steps += d -> t)
    assertEquals(steps.result(), Vector((0, 3), (1, 3), (2, 3)))

    val out = java.io.StringWriter()
    intercept[IllegalStateException]:
      MarkdownExport.write(
        spec(get("/a"), get("/b"), get("/c")),
        out,
        step = (done, _) => if done == 1 then throw IllegalStateException("stop")
      )
    assert(out.toString.contains("### GET /a"), out.toString)
    assert(!out.toString.contains("### GET /b"), out.toString)

  test("control and format characters from the spec are left out, line feeds and tabs kept"):
    val e = get("/x\u0007", "t\u009b2J").copy(
      summary = Some("s\u001b]0;evil\u0007um"),
      description = Some("one\u001b[2J\ttwo\nthree\u202eeno\u007f"),
      body = Some(RequestBody("text/plain", schema("description" -> "x\u009by"), required = false, None, None))
    )
    val text = MarkdownExport.render(spec(e).copy(title = "Ti\u001b[31mtle", description = Some("d\u0000e\u200bf")))
    assertEquals(text.linesIterator.next(), "# Ti[31mtle")
    assert(text.contains("\n\ndef\n\n"), text)
    assert(text.contains("## t2J\n\n### GET /x\n\ns]0;evilum\n\none[2J\ttwo\nthreeeno\n\n"), text)
    assert(text.contains("\"description\": \"xy\""), text)
    assert(!text.exists(c => (c < ' ' && c != '\n' && c != '\t') || (c >= '\u007f' && c < '\u00a0')), text)

  test("backticks in the schema get a longer fence"):
    val e = get("/x").copy(
      body = Some(RequestBody("text/plain", schema("description" -> "use ```code```"), required = false, None, None))
    )
    val lines = MarkdownExport.render(spec(e)).linesIterator.toVector
    assert(lines.contains("````json"), lines.mkString("\n"))
    assertEquals(lines.count(_ == "````"), 1)

  test("an endpoint with several tags is listed in each section"):
    val text = MarkdownExport.render(spec(get("/a", "x", "y"), get("/b", "y"), get("/c")))
    val headings = text.linesIterator.filter(_.startsWith("#")).toVector
    assertEquals(
      headings,
      Vector("# Test", "## x", "### GET /a", "## y", "### GET /a", "### GET /b", "## default", "### GET /c")
    )

  test("empty spec: untitled, no version, no base URL, no endpoints"):
    val empty = ApiSpec(SpecVersion.Swagger2, "", "", None, Vector.empty, Vector.empty, None)
    assertEquals(
      MarkdownExport.render(empty),
      "# Untitled API\n\n**Format:** Swagger 2.0\n\n**Base URLs:** _none_\n\n_No endpoints_\n"
    )

  test("an endpoint without responses says so"):
    assert(MarkdownExport.render(spec(get("/x"))).linesIterator.contains("_No responses_"))

  test("defaultFileName slugifies the title"):
    def name(title: String) = MarkdownExport.defaultFileName(spec().copy(title = title))
    assertEquals(name("Swagger Petstore"), "swagger-petstore-api.md")
    assertEquals(name("  My  API -- v2.0 (beta)! "), "my-api-v2-0-beta-api.md")
    assertEquals(name(""), "api-endpoints.md")
    assertEquals(name("   "), "api-endpoints.md")
    assertEquals(name("!!! ??? ---"), "api-endpoints.md")
    assertEquals(name("Café Ünïcode"), "caf-n-code-api.md")

  test("slugify cuts long titles to 64 characters without a trailing dash"):
    assertEquals(MarkdownExport.slugify("a" * 100), "a" * 64)
    assertEquals(MarkdownExport.slugify("a" * 63 + " b"), "a" * 63)
    assertEquals(MarkdownExport.slugify("--Hello__World--"), "hello-world")
