// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.testkit.FakeHttpClient.response
import owl.ui.{Role, Span}

class ResponseViewSuite extends munit.FunSuite:
  test("a JSON body is pretty-printed with an indent of 2"):
    val resp = response(200, """{"a":1,"b":[true,null],"c":{}}""", "application/json; charset=utf-8")
    assertEquals(
      ResponseView.prettyBody(resp),
      """{
        |  "a": 1,
        |  "b": [
        |    true,
        |    null
        |  ],
        |  "c": {}
        |}""".stripMargin
    )

  test("a body that parses as JSON is pretty-printed whatever the content type says"):
    assertEquals(ResponseView.prettyBody(response(200, " [1, 2]", "text/plain")), "[\n  1,\n  2\n]")
    assertEquals(
      ResponseView.prettyBody(response(400, """{"e":"x"}""", "application/problem+json")),
      "{\n  \"e\": \"x\"\n}"
    )

  test("numbers keep their exact digits"):
    val body = """{"id":12345678901234567890,"price":1.50,"e":1E3}"""
    assertEquals(
      ResponseView.prettyBody(response(200, body)),
      "{\n  \"id\": 12345678901234567890,\n  \"price\": 1.50,\n  \"e\": 1E3\n}"
    )

  test("other text stays as it is, with control characters removed"):
    assertEquals(
      ResponseView.prettyBody(response(200, "hello\tworld\r\nline 2\u0007\n", "text/plain")),
      "hello world\nline 2\n"
    )
    assertEquals(ResponseView.prettyBody(response(200, "{not json", "application/json")), "{not json")
    assertEquals(ResponseView.prettyBody(response(200, "42", "text/plain")), "42")
    assertEquals(ResponseView.prettyBody(response(204, "", "application/json")), "")

  test("strings are sanitized after pretty-printing; wide characters are kept"):
    assertEquals(
      ResponseView.prettyBody(response(200, """{"name":"Zoë","kanji":"名"}""")),
      "{\n  \"name\": \"Zoë\",\n  \"kanji\": \"名\"\n}"
    )

  test("a body longer than MaxShownChars is cut and ends with a truncation note"):
    val line = "x" * 1023
    val body = (line + "\n") * (ResponseView.MaxShownChars / 1024 + 10)
    val lines = ResponseView.bodyLines(response(200, body, "text/plain")).toVector
    assertEquals(lines.size, ResponseView.MaxShownChars / 1024 + 1)
    assertEquals((lines.head, lines.last), (line, s"… truncated (${owl.util.Units.bytes(body.length.toLong)} total)"))

  test("pretty-printing stops at MaxShownChars, so deep nesting can't blow up the indentation"):
    val deep = "[" * 1000 + "]" * 1000
    val lines = ResponseView.bodyLines(response(200, Vector.fill(10)(deep).mkString("[", ",", "]"))).toVector
    assertEquals(lines.take(3), Vector("[", "  [", "    ["))
    assert(lines.last.startsWith("… truncated ("), lines.last)
    assert(lines.iterator.map(_.length + 1).sum <= ResponseView.MaxShownChars + lines.last.length + 1)

  test("a body nested deeper than MaxDepth stays raw text, as pretty-printing would buffer all its indentation"):
    val body = "[" * 100000 + "]" * 100000
    assertEquals(ResponseView.bodyLines(response(200, body)).toVector, Vector(body))

  test("a response truncated by the client ends with a note of the size read; Received keeps no raw body"):
    val resp = response(200, """{"a":1}""").copy(sizeBytes = HttpResponse.MaxBodyBytes.toLong, truncated = true)
    assertEquals(ResponseView.bodyLines(resp).toVector, Vector("{", "  \"a\": 1", "}", "… truncated (over 32.0 MiB)"))
    assertEquals(ResponseView.statusLine(resp).map(_.text).mkString, "200 OK · 1 ms · over 32.0 MiB")
    assertEquals(Received.of(resp).response.body, "")

  test("a response truncated by the client whose full size is known ends with a note of that size"):
    val resp = response(200, "abc", "text/plain")
      .copy(sizeBytes = ResponseView.MaxReadBytes.toLong, truncated = true, fullSizeBytes = Some(12L * 1024 * 1024))
    assertEquals(ResponseView.bodyLines(resp).toVector, Vector("abc", "… truncated (12.0 MiB total)"))
    assertEquals(ResponseView.statusLine(resp).map(_.text).mkString, "200 OK · 1 ms · 12.0 MiB")

  test("isJson accepts JSON media types with parameters"):
    assertEquals(
      Vector("application/json", "Application/JSON; charset=UTF-8", "application/vnd.api+json", "text/json")
        .map(ResponseView.isJson),
      Vector.fill(4)(true)
    )
    assertEquals(Vector("text/plain", "application/jsonl", "text/html").map(ResponseView.isJson), Vector.fill(3)(false))

  test("the status line shows the code and reason in the role of its class, then the duration and the size"):
    def line(code: Int) = ResponseView.statusLine(HttpResponse(code, Vector.empty, "", 1284, 1536))
    assertEquals(line(200).map(_.text).mkString, "200 OK · 1 284 ms · 1.5 KiB")
    assertEquals(
      List(201, 302, 404, 503, 101).map(line(_).head),
      List(
        Span("201 Created", Role.Http2xx),
        Span("302 Found", Role.Http3xx),
        Span("404 Not Found", Role.Http4xx),
        Span("503 Service Unavailable", Role.Http5xx),
        Span("101 Switching Protocols", Role.Normal)
      )
    )
    assertEquals(ResponseView.statusText(299), "299")
    assertEquals(ResponseView.statusLine(HttpResponse(204, Vector.empty, "", 0, 0)).last.text, " · 0 ms · 0 B")

  test("the lines that scroll: the headers collapsed or open, then the body"):
    val r = Received.of(
      response(200, """{"a":1}""").copy(headers = Vector("Content-Type" -> "application/json", "X-Id" -> "7"))
    )
    def text(open: Boolean, from: Int = 0, count: Int = 20) =
      ResponseView.lines(r, open, from, count).map(_.map(_.text).mkString)
    assertEquals(text(false), Vector("→ Headers (2)", "{", "  \"a\": 1", "}"))
    assertEquals(
      text(true),
      Vector("▼ Headers (2)", "  Content-Type: application/json", "  X-Id: 7", "{", "  \"a\": 1", "}")
    )
    assertEquals(text(true, 2, 2), Vector("  X-Id: 7", "{"))
    assertEquals(text(true, 5, 9), Vector("}"))
    assertEquals((ResponseView.lineCount(r, false), ResponseView.lineCount(r, true)), (4, 6))
    assertEquals(ResponseView.lines(r, false, 0, 1).head.head.role, Role.Heading)

    val empty = Received.of(response(204, ""))
    assertEquals(
      ResponseView.lines(empty, false, 0, 5).map(_.map(_.text).mkString),
      Vector("→ Headers (1)", "(empty body)")
    )
    assertEquals(ResponseView.lines(empty, false, 1, 1).head.head.role, Role.Disabled)
    assertEquals(ResponseView.bodyLines(response(200, "a\n\n  \n", "text/plain")).toVector, Vector("a"))
    assertEquals(ResponseView.bodyLines(response(200, "\n")).toVector, Vector.empty)

  test("the body is kept as one text, a line cut out of it when it is shown"):
    val body = ResponseView.bodyLines(response(200, "a\tb\n\nc\u0007\n\n", "text/plain"))
    assertEquals((body.size, body(0), body(1), body(2)), (3, "a b", "", "c"))
    assertEquals(body, ResponseView.bodyLines(response(200, "a b\n\nc", "text/plain")))
    assertNotEquals(body, ResponseView.bodyLines(response(200, "a b\nc", "text/plain")))
    val cut = ResponseView.bodyLines(response(200, "\n").copy(truncated = true))
    assertEquals((cut.size, cut(0).startsWith("… truncated (")), (1, true), "blank lines go before the note")
    assert(ResponseView.bodyLines(response(200, " \n")).isEmpty)
    assertEquals(TextLines.empty.toVector, Vector.empty)

  test("a long body line is cut to what the pane shows of it, not copied whole"):
    val body = ResponseView.bodyLines(response(200, s"ab😀c\n${"x" * 100000}", "text/plain"))
    assertEquals(
      (body.prefix(0, 2), body.prefix(0, 3), body.prefix(0, 4), body.prefix(0, 99)),
      ("ab", "ab", "ab😀", "ab😀c")
    )
    assertEquals((body.prefix(0, 0), body.prefix(1, 5)), ("", "xxxxx"))
    val r = Received.of(response(200, "x" * 100000, "text/plain"))
    assertEquals(ResponseView.lines(r, false, 1, 1, maxChars = 6).map(_.map(_.text).mkString), Vector("xxxxxx"))

  test("the pane scrolls inside its lines"):
    val r = Received.of(response(200, "[1,2]"))
    val pane = ResponsePane(Some(Right(r)))
    assertEquals(pane.lineCount, 5)
    assertEquals((pane.maxScroll(3), pane.scrolledTo(9, 3).scroll, pane.scrolledTo(-2, 3).scroll), (2, 2, 0))
    assertEquals(pane.copy(headersOpen = true).maxScroll(3), 3)
    assertEquals(pane.maxScroll(10), 0)
    assertEquals((ResponsePane().lineCount, ResponsePane(Some(Left("x"))).maxScroll(3)), (0, 0))
