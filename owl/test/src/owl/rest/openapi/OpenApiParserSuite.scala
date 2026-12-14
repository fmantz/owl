// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

import owl.testkit.Fixtures

class OpenApiParserSuite extends munit.FunSuite:
  private def spec(fixture: String, source: Option[String] = None): ApiSpec =
    SpecLoader
      .load(Fixtures.read(s"openapi/$fixture"), fixture)
      .flatMap(OpenApiParser.parse(_, source))
      .fold(e => fail(s"$fixture: $e"), identity)

  private def parse(json: String, source: Option[String] = None): Either[String, ApiSpec] =
    OpenApiParser.parse(ujson.read(json), source)

  private def ok(json: String, source: Option[String] = None): ApiSpec = parse(json, source).fold(fail(_), identity)

  extension (s: ApiSpec)
    def op(method: String, path: String): Endpoint =
      s.endpoints.find(e => e.method == method && e.path == path).getOrElse(fail(s"no $method $path"))
    def routes: Vector[String] = s.endpoints.map(e => s"${e.method} ${e.path}")

  extension (e: Endpoint)
    def param(name: String): Param = e.params.find(_.name == name).getOrElse(fail(s"no param $name"))
    def response(status: String): ApiResponse = e.responses.find(_.status == status).getOrElse(fail(s"no $status"))
    def bodyOrFail: RequestBody = e.body.getOrElse(fail(s"${e.method} ${e.path} has no body"))

  private val local = Some("http://localhost:8080/openapi.yaml")

  // --- OpenAPI 3.0

  test("3.0: version, info and servers"):
    val s = spec("petstore-3.0.yaml", local)
    assertEquals(s.specVersion, SpecVersion.OpenApi30)
    assertEquals(s.title, "Swagger Petstore")
    assertEquals(s.version, "1.0.7")
    assertEquals(s.description, Some("A sample pet store server.\nPets can be added, found and removed."))
    assertEquals(s.servers, Vector("https://api.petstore.example.com/v3", "http://localhost:8080/api/v3"))
    assertEquals(s.sourceUrl, local)

  test("3.0: endpoints in path order, then method order"):
    assertEquals(
      spec("petstore-3.0.yaml").routes,
      Vector(
        "PUT /pet",
        "POST /pet",
        "GET /pet/findByStatus",
        "GET /pet/{petId}",
        "DELETE /pet/{petId}",
        "GET /store/inventory",
        "GET /health"
      )
    )

  test("3.0: tags, summary and operation id"):
    val s = spec("petstore-3.0.yaml")
    val find = s.op("GET", "/pet/findByStatus")
    assertEquals(find.tags, Vector("pet"))
    assertEquals(find.summary, Some("Finds pets by status"))
    assertEquals(find.description, Some("Multiple status values can be provided with comma separated strings."))
    assertEquals(find.operationId, Some("findPetsByStatus"))
    assertEquals(s.op("GET", "/store/inventory").tags, Vector("store"))
    assertEquals(s.op("GET", "/health").tags, Vector.empty)
    assertEquals(s.op("GET", "/health").operationId, None)

  test("3.0: parameters with required flags, defaults and referenced parameters"):
    val find = spec("petstore-3.0.yaml").op("GET", "/pet/findByStatus")
    assertEquals(
      find.params.map(p => (p.name, p.in, p.required)),
      Vector(("status", "query", false), ("limit", "query", false))
    )
    val status = find.param("status")
    assertEquals(status.default, Some(ujson.Str("available")))
    assertEquals(status.schema.typeLabel, "string")
    assertEquals(status.description, Some("Status values that need to be considered for filter"))
    val limit = find.param("limit")
    assertEquals(limit.default, Some(ujson.Num(20)))
    assertEquals(limit.schema.typeLabel, "integer(int32)")
    assertEquals(limit.description, Some("Maximum number of pets to return"))

  test("3.0: path-level parameters are merged, the operation overrides on name and location"):
    val s = spec("petstore-3.0.yaml")
    val get = s.op("GET", "/pet/{petId}")
    assertEquals(get.params.map(p => (p.name, p.in, p.required)), Vector(("petId", "path", true)))
    assertEquals(get.param("petId").description, Some("ID of pet"))
    assertEquals(get.param("petId").schema.typeLabel, "integer(int64)")
    val delete = s.op("DELETE", "/pet/{petId}")
    assertEquals(
      delete.params.map(p => (p.name, p.in, p.required)),
      Vector(("petId", "path", true), ("api_key", "header", false))
    )
    assertEquals(delete.param("petId").description, Some("Pet id to delete"))

  test("3.0: request bodies prefer application/json and resolve their schema"):
    val s = spec("petstore-3.0.yaml")
    val put = s.op("PUT", "/pet").bodyOrFail
    assertEquals(put.contentType, "application/json")
    assertEquals(put.required, true)
    assertEquals(put.description, Some("Pet object that needs to be updated"))
    assertEquals(put.schema.typeLabel, "Pet")
    assertEquals(put.example, Some(ujson.read("""{"id": 10, "name": "doggie", "photoUrls": []}""")))
    val pet = put.schema.json
    assertEquals(pet("required"), ujson.Arr("name", "photoUrls"))
    assertEquals(pet("properties")("category")("properties")("name")("example"), ujson.Str("Dogs"))
    assertEquals(pet("properties")("category")("properties")("name")("pattern"), ujson.Str("^[A-Z]\\w*$"))
    assertEquals(Schema(pet("properties")("tags")).typeLabel, "array<Tag>")
    assertEquals(Schema(pet("properties")("nickname")).typeLabel, "string|null")
    val post = s.op("POST", "/pet").bodyOrFail
    assertEquals(post.contentType, "application/json")
    assertEquals(post.description, Some("Pet object that needs to be added to the store"))
    assertEquals(post.required, true)
    assertEquals(post.schema.typeLabel, "Pet")
    assertEquals(post.example, None)
    assertEquals(s.op("GET", "/pet/findByStatus").body, None)

  test("3.0: responses keep their order and resolve schemas and referenced responses"):
    val s = spec("petstore-3.0.yaml")
    def summary(e: Endpoint) = e.responses.map(r => (r.status, r.description, r.schema.map(_.typeLabel)))
    assertEquals(
      summary(s.op("PUT", "/pet")),
      Vector(("200", "Successful operation", Some("Pet")), ("404", "Pet not found", None))
    )
    assertEquals(
      summary(s.op("POST", "/pet")),
      Vector(("200", "Successful operation", Some("Pet")), ("405", "Invalid input", None))
    )
    assertEquals(
      summary(s.op("GET", "/pet/findByStatus")),
      Vector(("200", "successful operation", Some("array<Pet>")), ("400", "Invalid status value", None))
    )
    assertEquals(
      summary(s.op("GET", "/store/inventory")),
      Vector(("200", "successful operation", Some("map<integer(int32)>")))
    )
    assertEquals(summary(s.op("GET", "/health")), Vector(("default", "Service is up", Some("string"))))

  test("3.0: body skeleton from the schema"):
    val body = spec("petstore-3.0.yaml").op("POST", "/pet").bodyOrFail
    assertEquals(
      Examples.forSchema(body.schema),
      ujson.read("""{
        "id": 10, "name": "doggie", "category": {"id": 1, "name": "Dogs"}, "photoUrls": ["string"],
        "tags": [{"id": 0, "name": "string"}], "status": "available", "nickname": "string", "vaccinated": false, "weight": 0
      }""")
    )

  // --- Swagger 2.0

  test("2.0: version, info and servers from schemes, host and basePath"):
    val s = spec("petstore-2.0.yaml", local)
    assertEquals(s.specVersion, SpecVersion.Swagger2)
    assertEquals(s.title, "Swagger Petstore")
    assertEquals(s.version, "1.0.7")
    assertEquals(s.description, Some("A sample pet store server.\nPets can be added, found and removed."))
    assertEquals(s.servers, Vector("https://petstore.swagger.io/v2", "http://petstore.swagger.io/v2"))

  test("2.0: endpoints in order"):
    assertEquals(
      spec("petstore-2.0.yaml").routes,
      Vector(
        "PUT /pet",
        "POST /pet",
        "GET /pet/findByStatus",
        "GET /pet/{petId}",
        "POST /pet/{petId}",
        "DELETE /pet/{petId}",
        "GET /store/inventory"
      )
    )

  test("2.0: body parameters become the request body, with the consumed content type"):
    val s = spec("petstore-2.0.yaml")
    val post = s.op("POST", "/pet")
    assertEquals(post.params, Vector.empty)
    val body = post.bodyOrFail
    assertEquals(body.contentType, "application/json")
    assertEquals(body.required, true)
    assertEquals(body.description, Some("Pet object that needs to be added to the store"))
    assertEquals(body.schema.typeLabel, "Pet")
    assertEquals(body.schema.json("properties")("category")("properties")("id")("format"), ujson.Str("int64"))
    assertEquals(s.op("PUT", "/pet").bodyOrFail.contentType, "application/json")
    assertEquals(s.op("GET", "/pet/{petId}").body, None)

  test("2.0: non-body parameters get a schema from their own type keywords"):
    val s = spec("petstore-2.0.yaml")
    val find = s.op("GET", "/pet/findByStatus")
    assertEquals(
      find.params.map(p => (p.name, p.in, p.required)),
      Vector(("status", "query", true), ("limit", "query", false))
    )
    assertEquals(find.param("status").schema.typeLabel, "array<string>")
    assertEquals(find.param("status").default, None)
    assertEquals(find.param("limit").schema.typeLabel, "integer(int32)")
    assertEquals(find.param("limit").default, Some(ujson.Num(20)))
    assertEquals(find.param("limit").schema.json("default"), ujson.Num(20))
    assert(find.param("limit").schema.json.obj.get("name").isEmpty)

  test("array query parameters get their style: 3.x style and explode, 2.0 collectionFormat"):
    def styles(version: String, params: String) =
      ok(s"""{$version, "info": {}, "paths": {"/p": {"get": {"parameters": [$params]}}}}""")
        .op("GET", "/p")
        .params
        .map(p => p.name -> p.arrayStyle)
    def q(name: String, extra: String) = s"""{"name": "$name", "in": "query", $extra}"""
    val array = """"schema": {"type": "array", "items": {"type": "string"}}"""
    assertEquals(
      styles(
        """"openapi": "3.0.3"""",
        Vector(
          q("a", array),
          q("b", s"$array, \"explode\": false"),
          q("c", s"$array, \"style\": \"pipeDelimited\""),
          q("d", s"$array, \"style\": \"spaceDelimited\", \"explode\": false"),
          q("e", """"schema": {"type": "string"}"""),
          q("f", """"content": {"application/json": {"schema": {"type": "array"}}}"""),
          s"""{"name": "g", "in": "header", $array}"""
        ).mkString(", ")
      ),
      Vector(
        "a" -> Some(ArrayStyle.Repeat),
        "b" -> Some(ArrayStyle.Joined(",")),
        "c" -> Some(ArrayStyle.Joined("%7C")),
        "d" -> Some(ArrayStyle.Joined("%20")),
        "e" -> None,
        "f" -> None,
        "g" -> None
      )
    )
    val items = """"type": "array", "items": {"type": "string"}"""
    assertEquals(
      styles(
        """"swagger": "2.0"""",
        Vector(
          q("a", items),
          q("b", s"$items, \"collectionFormat\": \"multi\""),
          q("c", s"$items, \"collectionFormat\": \"ssv\""),
          q("d", s"$items, \"collectionFormat\": \"tsv\""),
          q("e", s"$items, \"collectionFormat\": \"pipes\""),
          q("f", """"type": "string"""")
        ).mkString(", ")
      ),
      Vector(
        "a" -> Some(ArrayStyle.Joined(",")),
        "b" -> Some(ArrayStyle.Repeat),
        "c" -> Some(ArrayStyle.Joined("%20")),
        "d" -> Some(ArrayStyle.Joined("%09")),
        "e" -> Some(ArrayStyle.Joined("%7C")),
        "f" -> None
      )
    )

  test("2.0: formData parameters are kept, path-level parameters merged"):
    val s = spec("petstore-2.0.yaml")
    val form = s.op("POST", "/pet/{petId}")
    assertEquals(
      form.params.map(p => (p.name, p.in)),
      Vector(("petId", "path"), ("name", "formData"), ("status", "formData"))
    )
    val body = form.body.getOrElse(fail("no form body"))
    assertEquals((body.contentType, body.required), ("application/x-www-form-urlencoded", false))
    assertEquals(body.schema.json.obj("properties").obj.keys.toVector, Vector("name", "status"))
    val delete = s.op("DELETE", "/pet/{petId}")
    assertEquals(
      delete.params.map(p => (p.name, p.in, p.required)),
      Vector(("petId", "path", true), ("api_key", "header", false))
    )
    assertEquals(delete.param("petId").description, Some("Pet id to delete"))
    assertEquals(delete.param("petId").schema.typeLabel, "integer(int64)")

  test("2.0: response schemas"):
    val s = spec("petstore-2.0.yaml")
    def summary(e: Endpoint) = e.responses.map(r => (r.status, r.description, r.schema.map(_.typeLabel)))
    assertEquals(
      summary(s.op("POST", "/pet")),
      Vector(("200", "Successful operation", Some("Pet")), ("405", "Invalid input", None))
    )
    assertEquals(
      summary(s.op("PUT", "/pet")),
      Vector(("200", "Successful operation", Some("Pet")), ("404", "Pet not found", None))
    )
    assertEquals(summary(s.op("GET", "/pet/findByStatus")).head, ("200", "successful operation", Some("array<Pet>")))
    assertEquals(
      summary(s.op("GET", "/store/inventory")),
      Vector(("200", "successful operation", Some("map<integer(int32)>")))
    )

  test("2.0: a missing host or scheme comes from the source URL"):
    val doc = """{"swagger": "2.0", "info": {"title": "T", "version": "1"}, "basePath": "/v1", "paths": {}}"""
    assertEquals(ok(doc, Some("http://10.0.0.5:3000/v2/api-docs")).servers, Vector("http://10.0.0.5:3000/v1"))
    assertEquals(ok(doc).servers, Vector("/v1"))
    val https = """{"swagger": "2.0", "info": {"title": "T", "version": "1"}, "schemes": ["https"], "paths": {}}"""
    assertEquals(ok(https, Some("http://10.0.0.5:3000/swagger.json")).servers, Vector("https://10.0.0.5:3000"))
    val hostOnly =
      """{"swagger": "2.0", "info": {"title": "T", "version": "1"}, "host": "api.example.com", "basePath": "/", "paths": {}}"""
    assertEquals(ok(hostOnly, Some("https://docs.example.com/swagger.json")).servers, Vector("https://api.example.com"))
    assertEquals(ok(hostOnly).servers, Vector("http://api.example.com"))

  test("2.0: an unquoted YAML version number is accepted"):
    val json = Yaml.toJson("swagger: 2.0\ninfo: {title: T, version: 1}\npaths: {}\n").fold(fail(_), identity)
    val s = OpenApiParser.parse(json, None).fold(fail(_), identity)
    assertEquals(s.specVersion, SpecVersion.Swagger2)
    assertEquals(s.version, "1")

  test("3.0: an unquoted two-part YAML version keeps its text"):
    val json = Yaml.toJson("openapi: 3.0.3\ninfo:\n  title: Petstore\n  version: 1.0\npaths: {}\n")
    val s = OpenApiParser.parse(json.fold(fail(_), identity), None).fold(fail(_), identity)
    assertEquals(s.version, "1.0")

  test("a document nested too deeply is rejected, also when its refs nest it"):
    val tooDeep = Left("invalid spec: nested deeper than 1000 levels")
    val arrays = s"""{"openapi": "3.0.0", "info": {}, "paths": {}, "x": ${"[" * 100000}${"]" * 100000}}"""
    assertEquals(parse(arrays), tooDeep)
    def chain(n: Int) =
      val schemas =
        (0 until n).map(i => s""""S$i": {"properties": {"next": {"$$ref": "#/components/schemas/S${i + 1}"}}}""")
      s"""{"openapi": "3.0.0", "info": {}, "paths": {}, "components": {"schemas": {${schemas.mkString(", ")}}}}"""
    assertEquals(parse(chain(5000)), tooDeep)
    assert(parse(chain(10)).isRight)

  // --- OpenAPI 3.1

  test("3.1: version, info and servers with variables"):
    val s = spec("petstore-3.1.yaml", Some("http://localhost:8080/openapi.json"))
    assertEquals(s.specVersion, SpecVersion.OpenApi31)
    assertEquals(s.title, "Petstore 3.1")
    assertEquals(s.version, "2.0.0")
    assertEquals(s.description, None)
    assertEquals(s.servers, Vector("http://localhost:8080/api"))

  test("3.1: endpoints, webhooks are not endpoints"):
    val s = spec("petstore-3.1.yaml")
    assertEquals(s.routes, Vector("GET /pets", "POST /pets", "GET /pets/{petId}"))
    assertEquals(s.endpoints.map(_.tags), Vector.fill(3)(Vector("pets")))

  test("3.1: examples arrays, type arrays and const"):
    val s = spec("petstore-3.1.yaml")
    val list = s.op("GET", "/pets")
    assertEquals(list.param("limit").example, Some(ujson.Num(25)))
    assertEquals(list.param("limit").schema.typeLabel, "integer(int32)")
    assertEquals(list.param("kind").schema.typeLabel, "string|null")
    assertEquals(list.param("kind").required, false)
    val pet = s.op("GET", "/pets/{petId}").response("200").schema.getOrElse(fail("no schema"))
    assertEquals(Schema(pet.json("properties")("kind")).typeLabel, "const \"dog\"")
    assertEquals(Schema(pet.json("properties")("tag")).typeLabel, "string|null")
    assertEquals(Examples.forSchema(pet), ujson.read("""{"id": 0, "name": "Fido", "kind": "dog", "tag": "string"}"""))

  test("3.1: a $ref with sibling keys keeps the referenced schema and the siblings"):
    val pet = spec("petstore-3.1.yaml").op("GET", "/pets/{petId}").response("200").schema.getOrElse(fail("no schema"))
    assertEquals(pet.typeLabel, "Pet")
    assertEquals(pet.json("description"), ujson.Str("The pet, with its kind fixed to dog"))
    assertEquals(pet.json("required"), ujson.Arr("id", "name"))

  test("3.1: request body examples map and responses"):
    val s = spec("petstore-3.1.yaml")
    val body = s.op("POST", "/pets").bodyOrFail
    assertEquals(body.contentType, "application/json")
    assertEquals(body.required, true)
    assertEquals(body.schema.typeLabel, "NewPet")
    assertEquals(body.example, Some(ujson.read("""{"name": "Rex", "kind": "dog"}""")))
    assertEquals(Examples.forSchema(body.schema), ujson.read("""{"name": "string", "kind": "dog"}"""))
    val list = s.op("GET", "/pets")
    assertEquals(
      list.responses.map(r => (r.status, r.description, r.schema.map(_.typeLabel))),
      Vector(("200", "A paged array of pets", Some("array<Pet>")), ("default", "unexpected error", Some("Error")))
    )
    assertEquals(s.op("POST", "/pets").response("201").schema.map(_.typeLabel), Some("Pet"))

  // --- JSON and YAML

  test("the same spec in JSON and YAML parses to the same model"):
    for v <- List("2.0", "3.0", "3.1") do
      val json = spec(s"petstore-$v.json", local)
      val yaml = spec(s"petstore-$v.yaml", local)
      assertEquals(yaml, json, s"petstore-$v")
      assert(json.endpoints.nonEmpty)

  // --- refs

  test("cyclic refs terminate and are marked"):
    val s = spec("refs-cyclic.yaml")
    assertEquals(s.routes, Vector("GET /tree", "GET /pair"))
    val node = s.op("GET", "/tree").response("200").schema.getOrElse(fail("no schema"))
    assertEquals(node.typeLabel, "Node")
    val parent = Schema(node.json("properties")("parent"))
    assert(parent.isCyclic)
    assertEquals(parent.typeLabel, "Node")
    assertEquals(Schema(node.json("properties")("children")).typeLabel, "array<Node>")
    assertEquals(Examples.forSchema(node), ujson.read("""{"value": "string", "parent": null, "children": [null]}"""))
    val a = s.op("GET", "/pair").response("200").schema.getOrElse(fail("no schema"))
    assertEquals(Schema(a.json("properties")("b")).typeLabel, "B")
    assert(Schema(a.json("properties")("b")("properties")("a")).isCyclic)
    assertEquals(Examples.forSchema(a), ujson.read("""{"name": "string", "b": {"count": 0, "a": null}}"""))

  test("the fingerprint of an endpoint tells a changed one, also for schemas that share refs 2^40 ways"):
    // S40 = allOf [S39, S39], S39 = allOf [S38, S38], ...: comparing the schemas with == would take 2^40 steps
    def deep(leaf: String) =
      val levels = (1 to 40).map(i =>
        s"\"S$i\": {\"allOf\": [{\"$$ref\": \"#/components/schemas/S${i - 1}\"}, {\"$$ref\": \"#/components/schemas/S${i - 1}\"}]}"
      )
      ok(s"""{"openapi": "3.0.3", "paths": {"/deep": {"get": {"responses": {"200": {"description": "ok",
        "content": {"application/json": {"schema": {"$$ref": "#/components/schemas/S40"}}}}}}}},
        "components": {"schemas": {${levels.mkString(",")}, "S0": {"type": "$leaf"}}}}""").op("GET", "/deep")
    val e = deep("string")
    assertEquals(deep("string").fingerprint, e.fingerprint)
    assertNotEquals(deep("integer").fingerprint, e.fingerprint)
    assertNotEquals(e.copy(summary = Some("Changed")).fingerprint, e.fingerprint)
    assertNotEquals(e.copy(responses = e.responses.map(_.copy(status = "201"))).fingerprint, e.fingerprint)

  test("the fingerprints of all endpoints hash a schema they share once, not once per endpoint"):
    val props = (1 to 200).map(i => s"\"p$i\": {\"type\": \"string\"}").mkString(",")
    val paths = (1 to 50).map(i => s"""\"/r$i\": {"get": {"responses": {"200": {"description": "ok",
      "content": {"application/json": {"schema": {"$$ref": "#/components/schemas/Big"}}}}}}}""")
    val json = ujson.read(s"""{"openapi": "3.0.3", "paths": {${paths.mkString(",")}},
      "components": {"schemas": {"Big": {"type": "object", "properties": {$props}}}}}""")
    val fingerprints = Json.Fingerprint()
    val s = OpenApiParser.parse(json, None, fingerprints).fold(fail(_), identity)
    assertEquals(s.endpoints.size, 50)
    // Big, its properties and the 200 property schemas: 50 endpoints each hashing them on their own would be 50 times
    assertEquals(fingerprints.hashed, 202)
    s.endpoints.foreach(e => assertEquals(e.fingerprint, Json.Fingerprint().of(e)))
    assertEquals(s.endpoints.map(_.copy(path = "/same").fingerprint).distinct.size, 1)

  test("external refs are kept and marked unresolved"):
    val s = spec("refs-external.json", Some("http://localhost:9000/openapi.json"))
    assertEquals(s.servers, Vector("http://localhost:9000"))
    val list = s.op("GET", "/pets")
    assertEquals(
      list.params.map(p => (p.name, p.in)),
      Vector(("common.json#/components/parameters/limit", "unresolved"), ("q", "query"))
    )
    assert(list.params.head.schema.isUnresolved)
    assertEquals(list.params.head.schema.typeLabel, "unresolved: common.json#/components/parameters/limit")
    assertEquals(
      list.response("200").schema.map(_.typeLabel),
      Some("array<unresolved: other.yaml#/components/schemas/Pet>")
    )
    val notFound = list.response("404")
    assertEquals(notFound.description, "")
    assertEquals(notFound.schema.map(_.typeLabel), Some("unresolved: common.json#/components/responses/NotFound"))
    val body = s.op("POST", "/pets").bodyOrFail
    assert(body.schema.isUnresolved)
    assertEquals(body.schema.typeLabel, "unresolved: other.yaml#/components/schemas/Pet")
    assertEquals(Examples.forSchema(body.schema), ujson.Null)
    assertEquals(
      s.op("POST", "/pets").response("201").schema.map(_.typeLabel),
      Some("unresolved: #/components/schemas/Missing")
    )

  // --- servers

  test("3.x servers: default /, relative URLs against the source, variables and trailing slashes"):
    def servers(list: String, source: Option[String]) =
      ok(s"""{"openapi": "3.0.0", "info": {"title": "T", "version": "1"}, $list "paths": {}}""", source).servers
    assertEquals(servers("", None), Vector("/"))
    assertEquals(servers("", Some("https://h:8443/docs/openapi.json")), Vector("https://h:8443"))
    assertEquals(servers(""""servers": [{"url": "/api/"}],""", Some("http://h/openapi.json")), Vector("http://h/api"))
    assertEquals(
      servers(""""servers": [{"url": "v1"}],""", Some("http://h/docs/openapi.json")),
      Vector("http://h/docs/v1")
    )
    assertEquals(
      servers(""""servers": [{"url": "//cdn.h/x"}],""", Some("https://h/openapi.json")),
      Vector("https://cdn.h/x")
    )
    assertEquals(servers(""""servers": [{"url": "/api"}],""", None), Vector("/api"))
    assertEquals(
      servers(
        """"servers": [{"url": "{scheme}://h:{port}/", "variables": {"scheme": {"default": "https"}, "port": {"default": "8443"}}}],""",
        None
      ),
      Vector("https://h:8443")
    )

  // --- errors

  test("documents that are not specs are rejected with a reason"):
    assertEquals(parse("""[1, 2]"""), Left("not an OpenAPI document: the top level is not an object"))
    assertEquals(parse("\"<html>Not Found</html>\""), Left("not an OpenAPI document: the top level is not an object"))
    assertEquals(
      parse("""{"name": "package.json", "version": "1.0.0"}"""),
      Left("not an OpenAPI document: no \"openapi\" or \"swagger\" field")
    )
    assertEquals(parse("""{}"""), Left("not an OpenAPI document: no \"openapi\" or \"swagger\" field"))
    val v32 = parse("""{"openapi": "3.2.0", "info": {}, "paths": {}}""")
    assert(v32.swap.exists(_.startsWith("unsupported OpenAPI version 3.2.0")), v32)
    val v2 = parse("""{"openapi": "2.0"}""")
    assert(v2.swap.exists(_.startsWith("unsupported OpenAPI version 2.0")), v2)
    val swagger12 = parse("""{"swagger": "1.2"}""")
    assert(swagger12.swap.exists(_.startsWith("unsupported Swagger version 1.2")), swagger12)
    assertEquals(parse("""{"openapi": "3.0.1", "paths": []}"""), Left("invalid spec: \"paths\" is not an object"))

  test("missing info and paths are tolerated"):
    val s = ok("""{"openapi": "3.0.1"}""")
    assertEquals((s.title, s.version, s.description, s.endpoints), ("", "", None, Vector.empty))
    assertEquals(
      ok("""{"openapi": "3.1.0", "paths": {"/x": {"x-ext": 1, "summary": "no ops"}, "x-meta": {}}}""").endpoints,
      Vector.empty
    )
