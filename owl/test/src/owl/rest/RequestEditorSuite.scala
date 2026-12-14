// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.rest.EditorField.*
import owl.rest.openapi.{ApiSpec, Endpoint, JsonText, OpenApiParser, Param, RequestBody, Schema, SpecLoader}
import owl.testkit.Fixtures
import owl.ui.{Role, Span}

class RequestEditorSuite extends munit.FunSuite:
  private def parse(name: String, url: String): ApiSpec =
    SpecLoader
      .load(Fixtures.read(s"openapi/$name"), url)
      .flatMap(OpenApiParser.parse(_, Some(url)))
      .fold(fail(_), identity)

  private val v3 = parse("petstore-3.0.json", "http://localhost:8080/openapi.json")
  private val v2 = parse("petstore-2.0.json", "http://localhost:8080/swagger.json")
  private val external = parse("refs-external.json", "http://localhost:9000/openapi.json")
  private val base = "https://api.petstore.example.com/v3"

  private def editor(spec: ApiSpec, method: String, path: String): RequestEditor =
    val e = spec.endpoints.find(e => e.method == method && e.path == path).getOrElse(fail(s"no $method $path"))
    RequestEditor.of(spec, e)

  /** Each row as `label=shown value`. */
  private def rows(ed: RequestEditor): Vector[String] = ed.fields.map(f => s"${ed.label(f)}=${ed.display(f).text}")

  test("the base URL is the first server of a 3.x spec, and host + basePath for Swagger 2.0"):
    assertEquals(editor(v3, "GET", "/pet/{petId}").baseUrl, base)
    assertEquals(editor(v2, "GET", "/pet/{petId}").baseUrl, "https://petstore.swagger.io/v2")
    assertEquals(RequestEditor.of(v3.copy(servers = Vector.empty), v3.endpoints.head).baseUrl, "")

  test("parameters are prefilled from defaults, examples and the schema; required ones are marked *"):
    assertEquals(
      rows(editor(v3, "GET", "/pet/findByStatus")),
      Vector(s"Base URL=$base", "Query status=available", "Query limit=20", "Auth=None")
    )
    assertEquals(
      rows(editor(v2, "GET", "/pet/findByStatus")),
      Vector("Base URL=https://petstore.swagger.io/v2", "Query status *=available", "Query limit=20", "Auth=None"),
      "the default of the items of a 2.0 array"
    )
    val delete = editor(v3, "DELETE", "/pet/{petId}")
    assertEquals(rows(delete), Vector(s"Base URL=$base", "Path petId *=(required)", "Header api_key=", "Auth=None"))
    assertEquals(delete.display(Path(0)).role, Role.Disabled)
    assertEquals(delete.headers, Vector(NamedValue("api_key", "")))

  test("each placeholder of the path is a required parameter, declared or not"):
    val e = Endpoint("GET", "/a/{x}/b/{y}/{x}", Vector.empty, None, None, None, Vector.empty, None, Vector.empty)
    assertEquals(RequestEditor.of(v3, e).path, Vector(NamedValue("x", "", true), NamedValue("y", "", true)))

  test("prefill and text turn JSON values into parameter values"):
    def param(default: Option[ujson.Value], example: Option[ujson.Value], schema: String = "{}") =
      Param("p", "query", false, Schema(ujson.read(schema)), None, default, example)
    assertEquals(RequestEditor.prefill(param(Some(ujson.Num(2)), Some(ujson.Num(3)))), "2")
    assertEquals(RequestEditor.prefill(param(None, Some(ujson.Str("rex")))), "rex")
    assertEquals(RequestEditor.prefill(param(None, None, """{"type": "string", "enum": ["a", "b"]}""")), "a")
    assertEquals(RequestEditor.prefill(param(None, None, """{"type": "string"}""")), "", "no skeleton")
    assertEquals(
      Vector(ujson.Num(1.5), ujson.True, ujson.Null, ujson.Arr("a", 2), ujson.Obj("k" -> 1)).map(RequestEditor.text),
      Vector("1.5", "true", "", "a,2", """{"k":1}""")
    )

  test("the body is the example of the spec, or a skeleton of its schema, pretty-printed"):
    val put = editor(v3, "PUT", "/pet")
    assertEquals(put.body, Some("{\n  \"id\": 10,\n  \"name\": \"doggie\",\n  \"photoUrls\": []\n}"))
    assertEquals(put.fields, Vector(BaseUrl, AuthType, Body))
    assertEquals(rows(put).last, """Body *={ "id": 10, "name": "doggie", "photoUrls": [] }""")
    val skeleton = ujson.read("""{"id": 10, "name": "doggie", "category": {"id": 1, "name": "Dogs"},
      "photoUrls": ["string"], "tags": [{"id": 0, "name": "string"}], "status": "available",
      "nickname": "string", "vaccinated": false, "weight": 0}""")
    val post = editor(v3, "POST", "/pet").body.getOrElse(fail("no body"))
    assertEquals(ujson.read(post), skeleton)
    assert(post.startsWith("{\n  \"id\": 10,\n  \"name\": \"doggie\",\n  \"category\": {\n    \"id\": 1,"), post)
    val post2 = editor(v2, "POST", "/pet").body.getOrElse(fail("no body"))
    assertEquals(
      ujson.read(post2),
      ujson.Obj.from(skeleton.obj.filter((k, _) => k != "nickname" && k != "vaccinated" && k != "weight"))
    )

  test("values and bodies whose parts are shared are cut at a bounded length"):
    // each level holds the one below twice: small in memory, but 2^60 leaves when written out
    val array = (1 to 60).foldLeft(ujson.Arr(1, 2))((a, _) => ujson.Arr(a, a))
    val text = RequestEditor.text(array)
    assert(text.startsWith("1,2,1,2,"), text.take(20))
    assert(text.endsWith("…") && text.length <= JsonText.MaxChars + 1, s"${text.length} chars")
    val obj = (1 to 60).foldLeft[ujson.Value](ujson.Obj("a" -> 1))((v, _) => ujson.Obj("l" -> v, "r" -> v))
    val e = Endpoint("POST", "/x", Vector.empty, None, None, None, Vector.empty, None, Vector.empty)
    val body = RequestBody("application/json", Schema.any, required = true, None, Some(obj))
    val shown = RequestEditor.bodyText(e.copy(body = Some(body))).getOrElse(fail("no body"))
    assert(shown.startsWith("{\n  \"l\": {\n    \"l\": {"), shown.take(40))
    assert(shown.endsWith("…") && shown.length <= JsonText.MaxChars + 1, s"${shown.length} chars")

  test("an endpoint without a body has no body row, unless it is a POST, PUT or PATCH"):
    assertEquals(editor(v3, "GET", "/pet/{petId}").body, None)
    assertEquals(editor(v3, "GET", "/pet/{petId}").fields, Vector(BaseUrl, Path(0), AuthType))
    val post = Endpoint("POST", "/x", Vector.empty, None, None, None, Vector.empty, None, Vector.empty)
    val ed = RequestEditor.of(v3, post)
    assertEquals(ed.body, Some(""))
    assertEquals(ed.display(Body), Span("(empty)", Role.Disabled))

  test("the body of a 2.0 formData endpoint is a URL-encoded form of its parameters"):
    val form = editor(v2, "POST", "/pet/{petId}")
    assertEquals(form.body, Some("name=&status="))
    assertEquals(
      form.copy(path = Vector(NamedValue("petId", "7", required = true)), body = Some("name=Rex&status=sold")).request,
      Right(
        HttpRequest(
          "POST",
          "https://petstore.swagger.io/v2/pet/7",
          Vector("Content-Type" -> RequestBody.FormUrlEncoded),
          Some("name=Rex&status=sold")
        )
      )
    )
    val status = Param("status", "formData", false, Schema.any, None, Some(ujson.Str("on hold")), None)
    val e = form.endpoint.copy(params = form.endpoint.params.map(p => if p.name == "status" then status else p))
    assertEquals(RequestEditor.bodyText(e), Some("name=&status=on%20hold"))

  test("a GET or HEAD has no body row even if the spec declares a required body, and can be sent"):
    val body = RequestBody("application/json", Schema.any, required = true, None, Some(ujson.Obj("size" -> 10)))
    for method <- Vector("GET", "HEAD") do
      val e = Endpoint(method, "/_search", Vector.empty, None, None, None, Vector.empty, Some(body), Vector.empty)
      assertEquals(RequestEditor.bodyText(e), None)
      val ed = RequestEditor.of(v3, e)
      assertEquals(ed.fields, Vector(BaseUrl, AuthType))
      assertEquals(ed.request, Right(HttpRequest(method, s"$base/_search", Vector.empty, None)))

  test("the body row shows a bounded one-line start of a large body"):
    val ed = editor(v3, "POST", "/pet").copy(body = Some("{\n  \"photo\": \"" + "A" * 1_000_000 + "\"\n}"))
    val shown = ed.display(Body).text
    assert(shown.startsWith("{ \"photo\": \"AAA"), shown.take(40))
    assert(shown.length <= 1024, s"${shown.length} chars")

  test("editing the path and query parameters and the base URL changes the URL of the request"):
    val ed = editor(v3, "GET", "/pet/{petId}")
    assertEquals(ed.request, Left("Path parameter \"petId\" is required"))
    val filled = ed.withText(Path(0), "42")
    assertEquals(filled.request, Right(HttpRequest("GET", s"$base/pet/42", Vector.empty, None)))
    assertEquals(filled.withText(BaseUrl, "http://h:8080/api/").request.map(_.url), Right("http://h:8080/api/pet/42"))
    val find = editor(v3, "GET", "/pet/findByStatus")
    assertEquals(find.request.map(_.url), Right(s"$base/pet/findByStatus?status=available&limit=20"))
    assertEquals(find.withText(Query(1), "").request.map(_.url), Right(s"$base/pet/findByStatus?status=available"))
    assertEquals(find.withText(Query(7), "x"), find, "no such row")
    assertEquals(find.withText(AuthType, "x"), find, "not a text row")

  test("headers are added, changed and removed; empty ones are not sent"):
    val ed = editor(v3, "DELETE", "/pet/{petId}").withText(Path(0), "1")
    assertEquals(ed.request.map(_.headers), Right(Vector.empty), "api_key is empty")
    val added = ed.addHeader(" X-Trace ", "abc")
    assertEquals((added.headers.last, added.selected), (NamedValue("X-Trace", "abc"), Some(Header(1))))
    assertEquals(added.request.map(_.headers), Right(Vector("X-Trace" -> "abc")))
    val changed = added.setHeader(0, "api_key", "secret")
    assertEquals(changed.request.map(_.headers), Right(Vector("api_key" -> "secret", "X-Trace" -> "abc")))
    val removed = changed.select(Header(0)).removeHeader(0)
    assertEquals((removed.headers.map(_.name), removed.selected), (Vector("X-Trace"), Some(Header(0))))
    assertEquals(removed.removeHeader(5), removed)
    val last = removed.removeHeader(0)
    assertEquals((last.headers, last.selected), (Vector.empty, Some(AuthType)), "the row that follows")

  test("a required header stays required only under its name"):
    val key = Param("X-Key", "header", true, Schema.any, None, None, None)
    val ignored = Param("Accept", "header", true, Schema.any, None, None, None)
    val e = Endpoint("GET", "/k", Vector.empty, None, None, None, Vector(key, ignored), None, Vector.empty)
    val ed = RequestEditor.of(v3, e)
    assertEquals(ed.headers, Vector(NamedValue("X-Key", "", required = true)), "Accept is set by the request")
    assertEquals(ed.label(Header(0)), "Header X-Key *")
    assertEquals(ed.request, Left("Header \"X-Key\" is required"))
    assertEquals(ed.setHeader(0, "x-key", "1").headers.head.required, true)
    assertEquals(ed.setHeader(0, "X-Other", "1").headers.head.required, false)

  test("a parameter with an unresolved $ref gets a warning row that can't be changed and sends nothing"):
    val ed = editor(external, "GET", "/pets")
    assertEquals(
      rows(ed),
      Vector(
        "Base URL=http://localhost:9000",
        "Query q=",
        "Unresolved=common.json#/components/parameters/limit",
        "Auth=None"
      )
    )
    val row = Unresolved(0)
    assertEquals(ed.display(row).role, Role.StatusWarn)
    assertEquals(ed.text(row), "")
    assertEquals(ed.withText(row, "x"), ed)
    assertEquals(ed.request.map(_.url), Right("http://localhost:9000/pets"))

  test("an empty body with an unresolved $ref says so, until the user writes one"):
    val ed = editor(external, "POST", "/pets")
    assertEquals(ed.fields, Vector(BaseUrl, AuthType, Body))
    assertEquals(ed.display(Body), Span("unresolved: other.yaml#/components/schemas/Pet", Role.StatusWarn))
    assertEquals(ed.copy(body = Some("{}")).display(Body), Span("{}"))
    assertEquals(ed.copy(body = Some("")).display(Body).role, Role.StatusWarn)

  test("an unresolved $ref of a body that gets no row is shown in a row of its own"):
    val post = external.endpoints.find(_.method == "POST").getOrElse(fail("no POST"))
    val ed = RequestEditor.of(external, post.copy(method = "GET"))
    assertEquals(ed.body, None)
    assertEquals(rows(ed).filter(_.startsWith("Unresolved")), Vector("Unresolved=other.yaml#/components/schemas/Pet"))

  test("a resolved body shows no unresolved hint when it is emptied"):
    val ed = editor(v3, "POST", "/pet").copy(body = Some(""))
    assertEquals(ed.display(Body), Span("(required)", Role.Disabled))
    val optional = ed.endpoint.copy(body = ed.endpoint.body.map(_.copy(required = false)))
    assertEquals(ed.copy(endpoint = optional).display(Body), Span("(empty)", Role.Disabled))

  test("the auth cycles through none, Bearer and Basic, keeping the values; each sets its Authorization header"):
    val ed = editor(v3, "GET", "/store/inventory")
    assertEquals(ed.fields, Vector(BaseUrl, AuthType))
    val bearer = ed.select(AuthType).cycleAuth
    assertEquals((bearer.authKind, bearer.fields), (AuthKind.Bearer, Vector(BaseUrl, AuthType, AuthToken)))
    assertEquals(bearer.selected, Some(AuthType))
    assertEquals(bearer.request, Left("The Bearer token is empty"))
    val token = bearer.withText(AuthToken, "abc").select(AuthToken)
    assertEquals(token.request.map(_.headers), Right(Vector("Authorization" -> "Bearer abc")))
    val basic = token.cycleAuth.withText(AuthUser, "Aladdin").withText(AuthPassword, "open sesame")
    assertEquals((basic.authKind, basic.selected), (AuthKind.Basic, Some(AuthType)), "the token row went away")
    assertEquals(basic.request.map(_.headers), Right(Vector("Authorization" -> "Basic QWxhZGRpbjpvcGVuIHNlc2FtZQ==")))
    assertEquals(rows(basic).drop(2), Vector("  User=Aladdin", "  Password=•••••••••••"))
    val none = basic.cycleAuth
    assertEquals((none.authKind, none.request.map(_.headers)), (AuthKind.NoAuth, Right(Vector.empty)))
    assertEquals(none.cycleAuth.request.map(_.headers), Right(Vector("Authorization" -> "Bearer abc")), "kept")
    assertEquals(ed.select(BaseUrl).cycleAuth.selected, Some(BaseUrl), "the cursor stays on its row")
