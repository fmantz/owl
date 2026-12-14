// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.rest.openapi.{ArrayStyle, Endpoint, Param, RequestBody, Schema}

class RequestBuilderSuite extends munit.FunSuite:
  private def param(name: String, in: String, required: Boolean = false) =
    Param(name, in, required, Schema.any, None, None, None)

  private def endpoint(
      path: String,
      params: Vector[Param] = Vector.empty,
      body: Option[RequestBody] = None,
      method: String = "GET"
  ) = Endpoint(method, path, Vector.empty, None, None, None, params, body, Vector.empty)

  private val pet = endpoint(
    "/pets/{petId}/photos/{name}",
    Vector(param("petId", "path", true), param("name", "path", true), param("q", "query"), param("limit", "query"))
  )

  private def jsonBody(required: Boolean) = Some(RequestBody("application/json", Schema.any, required, None, None))

  private def build(ep: Endpoint, values: RequestValues, base: String = "http://h/api") =
    RequestBuilder.build(base, ep, values)

  test("path params are substituted URL-encoded, query params encoded in order, empty optional ones skipped"):
    val values = RequestValues(
      pathParams = Map("petId" -> "a b/c", "name" -> "ü?"),
      queryParams = Vector("q" -> "x&y=z", "limit" -> "", "tag" -> "a b", "tag" -> "c+d")
    )
    assertEquals(
      build(pet, values).map(_.url),
      Right("http://h/api/pets/a%20b%2Fc/photos/%C3%BC%3F?q=x%26y%3Dz&tag=a%20b&tag=c%2Bd")
    )
    assertEquals(
      build(pet, values.copy(queryParams = Vector.empty)).map(_.url),
      Right("http://h/api/pets/a%20b%2Fc/photos/%C3%BC%3F")
    )
    assertEquals(RequestBuilder.encode("AZaz09-._~"), "AZaz09-._~")

  test("array query params are repeated or joined as their style says"):
    def tags(style: ArrayStyle, required: Boolean = false) =
      endpoint("/pets", Vector(param("tags", "query", required).copy(arrayStyle = Some(style))))
    val values = RequestValues(queryParams = Vector("tags" -> "a b, c,d&e,", "q" -> "x,y"))
    assertEquals(
      build(tags(ArrayStyle.Repeat), values).map(_.url),
      Right("http://h/api/pets?tags=a%20b&tags=c&tags=d%26e&q=x%2Cy")
    )
    assertEquals(
      build(tags(ArrayStyle.Joined(",")), values).map(_.url),
      Right("http://h/api/pets?tags=a%20b,c,d%26e&q=x%2Cy")
    )
    assertEquals(
      build(tags(ArrayStyle.Joined("%7C")), values).map(_.url),
      Right("http://h/api/pets?tags=a%20b%7Cc%7Cd%26e&q=x%2Cy")
    )
    val blank = RequestValues(queryParams = Vector("tags" -> " , "))
    assertEquals(build(tags(ArrayStyle.Repeat, required = true), blank), Left("Query parameter \"tags\" is required"))
    assertEquals(build(tags(ArrayStyle.Joined(",")), blank).map(_.url), Right("http://h/api/pets"))

  test("a missing or empty required value is reported"):
    assertEquals(
      build(pet, RequestValues(pathParams = Map("name" -> "x"))),
      Left("Path parameter \"petId\" is required")
    )
    assertEquals(
      build(pet, RequestValues(pathParams = Map("petId" -> "1", "name" -> ""))),
      Left("Path parameter \"name\" is required")
    )
    val search = endpoint("/search", Vector(param("q", "query", required = true)))
    assertEquals(
      build(search, RequestValues(queryParams = Vector("q" -> ""))),
      Left("Query parameter \"q\" is required")
    )
    assertEquals(build(search, RequestValues()), Left("Query parameter \"q\" is required"))
    assertEquals(
      build(search, RequestValues(queryParams = Vector("q" -> "x"))).map(_.url),
      Right("http://h/api/search?q=x")
    )

  test("the base URL and the path are joined with exactly one slash"):
    val pets = endpoint("/pets")
    for base <- Vector("http://h/api", "http://h/api/", "  http://h/api//  ") do
      assertEquals(build(pets, RequestValues(), base).map(_.url), Right("http://h/api/pets"), base)
    assertEquals(build(endpoint("/"), RequestValues(), "http://h:8080/").map(_.url), Right("http://h:8080/"))
    assertEquals(build(endpoint("pets"), RequestValues(), "https://h").map(_.url), Right("https://h/pets"))
    assertEquals(RequestBuilder.join("http://h/v1", ""), "http://h/v1")
    assertEquals(build(pets, RequestValues(), " "), Left("The base URL is empty"))
    assertEquals(build(pets, RequestValues(), "h/api"), Left("The base URL must start with http:// or https://"))
    assertEquals(build(pets, RequestValues(), "http://"), Left("The base URL \"http://\" has no host"))

  test("Basic and Bearer auth set the Authorization header and replace one of the user"):
    val pets = endpoint("/pets")
    val own = Vector("Authorization" -> "Token x", "Accept" -> "application/json")
    val basic = build(pets, RequestValues(headers = own, auth = Auth.Basic("Aladdin", "open sesame")))
    assertEquals(
      basic.map(_.headers),
      Right(Vector("Accept" -> "application/json", "Authorization" -> "Basic QWxhZGRpbjpvcGVuIHNlc2FtZQ=="))
    )
    val bearer = build(pets, RequestValues(auth = Auth.Bearer(" abc.def ")))
    assertEquals(bearer.map(_.headers), Right(Vector("Authorization" -> "Bearer abc.def")))
    assertEquals(build(pets, RequestValues(headers = own)).map(_.headers), Right(own))
    assertEquals(build(pets, RequestValues(auth = Auth.Bearer(" "))), Left("The Bearer token is empty"))

  test("a body gets the endpoint's content type unless the user set one"):
    val create = endpoint("/pets", body = jsonBody(required = true), method = "POST")
    val sent = build(create, RequestValues(body = Some("""{"name":"Rex"}""")))
    assertEquals(
      sent,
      Right(
        HttpRequest(
          "POST",
          "http://h/api/pets",
          Vector("Content-Type" -> "application/json"),
          Some("""{"name":"Rex"}""")
        )
      )
    )
    val own = build(create, RequestValues(headers = Vector("content-type" -> "text/plain"), body = Some("x")))
    assertEquals(own.map(_.headers), Right(Vector("content-type" -> "text/plain")))
    val untyped = endpoint("/raw", method = "PUT")
    assertEquals(
      build(untyped, RequestValues(body = Some("[1]"))).map(_.headers),
      Right(Vector("Content-Type" -> "application/json"))
    )
    assertEquals(
      build(untyped, RequestValues(body = Some("  "))).map(r => (r.headers, r.body)),
      Right((Vector.empty, None))
    )
    assertEquals(build(create, RequestValues(body = Some(" \n"))), Left("The request body is required"))
    val optional = endpoint("/pets", body = jsonBody(required = false), method = "PATCH")
    assertEquals(build(optional, RequestValues()).map(r => (r.method, r.body)), Right(("PATCH", None)))

  test("a form body is sent URL-encoded and needs a value for each required formData parameter"):
    val form = endpoint(
      "/pets",
      Vector(param("first name", "formData", required = true), param("status", "formData")),
      Some(RequestBody(RequestBody.FormUrlEncoded, Schema.any, required = true, None, None)),
      "POST"
    )
    assertEquals(
      build(form, RequestValues(body = Some("first%20name=Rex&status="))).map(_.headers),
      Right(Vector("Content-Type" -> RequestBody.FormUrlEncoded))
    )
    assertEquals(
      build(form, RequestValues(body = Some("first%20name=&status=sold"))),
      Left("Form field \"first name\" is required")
    )
    assertEquals(build(form, RequestValues(body = Some(" "))), Left("The request body is required"))
    val own = RequestValues(headers = Vector("Content-Type" -> "text/plain"), body = Some("first name=Rex"))
    assertEquals(build(form, own).map(_.body), Right(Some("first name=Rex")))

  test("a GET or HEAD sends no body, even one the spec requires, and rejects one the user typed"):
    for method <- Vector("GET", "HEAD") do
      val search = endpoint("/_search", body = jsonBody(required = true), method = method)
      assertEquals(
        build(search, RequestValues()).map(r => (r.method, r.headers, r.body)),
        Right((method, Vector.empty, None))
      )
      assertEquals(build(search, RequestValues(body = Some(" "))).map(_.body), Right(None))
      assertEquals(
        build(search, RequestValues(body = Some("{}"))),
        Left(s"$method can't send a body; clear it to send")
      )

  test("headers with a blank name are skipped; invalid names and control characters are rejected"):
    val pets = endpoint("/pets")
    val headers = Vector(" X-Trace " -> " 1 ", "" -> "ignored", "  " -> "")
    assertEquals(build(pets, RequestValues(headers = headers)).map(_.headers), Right(Vector("X-Trace" -> "1")))
    assertEquals(
      build(pets, RequestValues(headers = Vector("Bad Name" -> "1"))),
      Left("\"Bad Name\" is not a valid header name")
    )
    assertEquals(
      build(pets, RequestValues(headers = Vector("X-A" -> "1\r\nX-B: 2"))),
      Left("The value of header \"X-A\" must not contain control characters")
    )

  test("a content type from the spec can't add header lines to the request"):
    def typed(contentType: String) =
      endpoint("/pets", body = Some(RequestBody(contentType, Schema.any, false, None, None)), method = "POST")
    val refused = Left("The value of header \"Content-Type\" must not contain control characters")
    val hostile = typed("application/json\r\nX-Admin: true")
    assertEquals(build(hostile, RequestValues(body = Some("{}"))), refused)
    assertEquals(build(typed("a/b\n\nGET / HTTP/1.1"), RequestValues(body = Some("{}"))), refused)
    assertEquals(
      build(typed("application/json\r\n"), RequestValues(body = Some("{}"))).map(_.headers),
      Right(Vector("Content-Type" -> "application/json"))
    )
    // the value is not used, so it does not matter: without a body, or with the user's own Content-Type
    assertEquals(build(hostile, RequestValues()).map(_.headers), Right(Vector.empty))
    assertEquals(
      build(hostile, RequestValues(headers = Vector("Content-Type" -> "text/plain"), body = Some("x"))).map(_.headers),
      Right(Vector("Content-Type" -> "text/plain"))
    )

  test("a required header parameter needs a value; Accept, Content-Type and Authorization are exempt"):
    val keyed = endpoint(
      "/k",
      Vector(param("X-Key", "header", true), param("Authorization", "header", true), param("accept", "header", true))
    )
    assertEquals(build(keyed, RequestValues()), Left("Header \"X-Key\" is required"))
    assertEquals(build(keyed, RequestValues(headers = Vector("x-key" -> " "))), Left("Header \"X-Key\" is required"))
    assertEquals(
      build(keyed, RequestValues(headers = Vector("x-key" -> "1"))).map(_.headers),
      Right(Vector("x-key" -> "1"))
    )

  test("headerError says why a header can't be sent"):
    assertEquals(RequestBuilder.headerError(" ", "x"), Some("The header name is empty"))
    assertEquals(RequestBuilder.headerError("A B", "x"), Some("\"A B\" is not a valid header name"))
    assertEquals(
      RequestBuilder.headerError("X", "a\nb"),
      Some("The value of header \"X\" must not contain control characters")
    )
    assertEquals(RequestBuilder.headerError(" X-Trace ", "a\tb"), None)
