// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import java.io.ByteArrayOutputStream
import java.net.{InetAddress, ServerSocket}
import java.nio.charset.StandardCharsets.UTF_8
import java.util.concurrent.{LinkedBlockingQueue, TimeUnit}

import scala.concurrent.duration.*
import scala.util.control.NonFatal

/** Talks to a one-request HTTP server on 127.0.0.1, so no request leaves the machine. */
class SttpHttpClientSuite extends munit.FunSuite:
  /** Accepts one connection, records the request (head and body) and answers with `reply`. */
  private final class OneShotServer(reply: String):
    private val server = ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"))
    private val received = LinkedBlockingQueue[String]()
    val port: Int = server.getLocalPort

    private val thread = Thread(() => serve())
    thread.setDaemon(true)
    thread.start()

    private def serve(): Unit =
      try
        val socket = server.accept()
        try
          val in = socket.getInputStream
          val head = ByteArrayOutputStream()
          def headText = String(head.toByteArray, UTF_8)
          while !headText.endsWith("\r\n\r\n") do
            val b = in.read()
            if b < 0 then throw IllegalStateException(s"request ended early: $headText")
            head.write(b)
          val length = headText.linesIterator
            .collectFirst { case l if l.toLowerCase.startsWith("content-length:") => l.drop(15).trim.toInt }
            .getOrElse(0)
          val body = Array.fill(length)(in.read().toByte)
          received.put(headText + String(body, UTF_8))
          val out = socket.getOutputStream
          out.write(reply.getBytes(UTF_8))
          out.flush()
        finally socket.close()
      catch case NonFatal(e) => received.put(s"server failed: $e")
      finally server.close()

    /** The request as the server read it. */
    def request(): String = Option(received.poll(10, TimeUnit.SECONDS)).getOrElse("no request")

  private def reply(status: String, headers: Vector[String], body: String): String =
    val length = body.getBytes(UTF_8).length
    (s"HTTP/1.1 $status" +: headers :+ s"Content-Length: $length" :+ "Connection: close")
      .mkString("", "\r\n", "\r\n\r\n") +
      body

  test("a GET sends the headers and returns status, headers, body, size and duration"):
    val server =
      OneShotServer(reply("201 Created", Vector("Content-Type: application/json", "X-Reply: yes"), """{"ok":"✓"}"""))
    val url = s"http://127.0.0.1:${server.port}/pets/a%20b%2Fc?q=x%26y%3Dz"
    val result =
      SttpHttpClient.send(HttpRequest("GET", url, Vector("X-Test" -> "1", "Accept" -> "*/*"), None), 10.seconds)
    val request = server.request()
    assert(request.startsWith("GET /pets/a%20b%2Fc?q=x%26y%3Dz HTTP/1.1\r\n"), request)
    assert(request.contains("\r\nX-Test: 1\r\n"), request)
    result match
      case Left(error) => fail(error)
      case Right(resp) =>
        assertEquals((resp.status, resp.body, resp.sizeBytes), (201, """{"ok":"✓"}""", 12L))
        assertEquals((resp.contentType, resp.header("x-reply")), (Some("application/json"), Some("yes")))
        assert(resp.durationMillis >= 0, resp.durationMillis)

  test("a POST sends its body; an error status is a Right"):
    val server = OneShotServer(reply("422 Unprocessable Entity", Vector("Content-Type: text/plain"), "bad pet"))
    val body = """{"name":"Rex"}"""
    val req = HttpRequest(
      "POST",
      s"http://127.0.0.1:${server.port}/pets",
      Vector("Content-Type" -> "application/json"),
      Some(body)
    )
    val result = SttpHttpClient.send(req, 10.seconds)
    val request = server.request()
    assert(request.startsWith("POST /pets HTTP/1.1\r\n"), request)
    assert(request.contains("\r\nContent-Type: application/json\r\n"), request)
    assert(request.endsWith("\r\n\r\n" + body), request)
    assertEquals(result.map(r => (r.status, r.body)), Right((422, "bad pet")))

  test("a refused connection and invalid requests are readable Lefts"):
    val closed =
      val s = ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"))
      try s.getLocalPort
      finally s.close()
    assertEquals(SttpHttpClient.send(HttpRequest.get(s"http://127.0.0.1:$closed/x"), 5.seconds), Left("cannot connect"))
    assertEquals(
      SttpHttpClient.send(HttpRequest("GE T", "http://127.0.0.1/", Vector.empty, None), 1.second),
      Left("\"GE T\" is not an HTTP method")
    )
    assertEquals(
      SttpHttpClient.send(HttpRequest("GET", "http://127.0.0.1/", Vector.empty, Some("x")), 1.second),
      Left("GET can't send a body")
    )
    assertEquals(
      SttpHttpClient.send(HttpRequest("GET", "http://127.0.0.1/", Vector("X" -> "a\r\nY: b"), None), 1.second),
      Left("The value of header \"X\" must not contain control characters")
    )
    assertEquals(
      SttpHttpClient.send(HttpRequest("GET", "http://127.0.0.1/", Vector("X\r\nY" -> "a"), None), 1.second),
      Left("\"X\r\nY\" is not a valid header name")
    )

  test("a redirect to http is followed, one to file:// is a Left and the file is not read"):
    val target = OneShotServer(reply("200 OK", Vector.empty, "moved here"))
    val moved = OneShotServer(reply("302 Found", Vector(s"Location: http://127.0.0.1:${target.port}/new"), ""))
    val followed = SttpHttpClient.send(HttpRequest.get(s"http://127.0.0.1:${moved.port}/old"), 10.seconds)
    assert(target.request().startsWith("GET /new HTTP/1.1\r\n"))
    assertEquals(followed.map(r => (r.status, r.body)), Right((200, "moved here")))

    val secret = java.nio.file.Files.createTempFile("owl-redirect", ".txt")
    try
      java.nio.file.Files.writeString(secret, "secret")
      val server = OneShotServer(reply("302 Found", Vector(s"Location: ${secret.toUri}"), ""))
      val result = SttpHttpClient.send(HttpRequest.get(s"http://127.0.0.1:${server.port}/"), 10.seconds)
      server.request()
      assert(result.left.exists(_.startsWith("redirect to an unsupported URL file:")), result)
    finally java.nio.file.Files.delete(secret)

  test("a line break at the end of a header value is not sent"):
    val server = OneShotServer(reply("200 OK", Vector.empty, ""))
    val headers = Vector("X-Test" -> "1\r\n", "X-After" -> "2")
    val result = SttpHttpClient.send(HttpRequest("GET", s"http://127.0.0.1:${server.port}/", headers, None), 10.seconds)
    val request = server.request()
    assert(request.contains("\r\nX-Test: 1\r\n"), request)
    // the server reads up to the first empty line, which a line break left in the value would put before this
    assert(request.contains("\r\nX-After: 2\r\n"), request)
    assertEquals(result.map(_.status), Right(200))

  test("a request that waits for a silent server does not hold up the garbage collector"):
    val server = ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"))
    val sender = Thread(() =>
      val _ = SttpHttpClient.send(HttpRequest.get(s"http://127.0.0.1:${server.getLocalPort}/x"), 20.seconds)
    )
    sender.setDaemon(true)
    sender.start()
    try
      val millis = Vector.fill(3):
        Thread.sleep(300) // now it is inside curl_multi_poll, which waits a second at a time
        val started = System.nanoTime()
        System.gc()
        (System.nanoTime() - started) / 1000000L
      // the first one is left out, as the first poll only starts once curl is set up; without @blocking the others take
      // about 700 ms
      assert(millis.tail.min < 300, s"collections took $millis ms")
    finally server.close() // resets the connection, which ends the send
    sender.join(10000)
    assert(!sender.isAlive)

  test("an endless body is read only up to MaxBodyBytes, then the transfer stops"):
    val server = ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"))
    val thread = Thread { () =>
      try
        val socket = server.accept()
        try
          val out = socket.getOutputStream
          out.write("HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nConnection: close\r\n\r\n".getBytes(UTF_8))
          val chunk = ("x" * 1023 + "\n").getBytes(UTF_8)
          while true do out.write(chunk) // until the client closes the connection
        finally socket.close()
      catch case NonFatal(_) => ()
      finally server.close()
    }
    thread.setDaemon(true)
    thread.start()
    SttpHttpClient.send(HttpRequest.get(s"http://127.0.0.1:${server.getLocalPort}/stream"), 20.seconds) match
      case Left(error) => fail(error)
      case Right(resp) =>
        assertEquals((resp.status, resp.truncated), (200, true))
        assertEquals((resp.body.length, resp.sizeBytes), (HttpResponse.MaxBodyBytes, HttpResponse.MaxBodyBytes.toLong))

  test("a send keeps at most maxBytes and takes the full size from Content-Length"):
    val server = OneShotServer(reply("200 OK", Vector("Content-Type: text/plain"), "é" * 500000))
    SttpHttpClient.send(HttpRequest.get(s"http://127.0.0.1:${server.port}/big"), 10.seconds, 100001) match
      case Left(error) => fail(error)
      case Right(resp) =>
        assertEquals((resp.status, resp.truncated, resp.fullSizeBytes), (200, true, Some(1000000L)))
        assertEquals((resp.body, resp.sizeBytes), ("é" * 50000, 100001L))

  test("announcedSize is the Content-Length of an unencoded body only"):
    assertEquals(SttpHttpClient.announcedSize(Vector("content-length" -> " 1234 ")), Some(1234L))
    assertEquals(SttpHttpClient.announcedSize(Vector("Content-Length" -> "-1")), None)
    assertEquals(SttpHttpClient.announcedSize(Vector("Content-Length" -> "x")), None)
    assertEquals(SttpHttpClient.announcedSize(Vector.empty), None)
    assertEquals(
      SttpHttpClient.announcedSize(Vector("Content-Encoding" -> "gzip", "Content-Length" -> "12")),
      None,
      "curl decodes the body, so it is larger"
    )
    assertEquals(
      SttpHttpClient.announcedSize(Vector("Content-Encoding" -> "identity", "Content-Length" -> "12")),
      Some(12L)
    )

  test("readCapped reads at most one chunk past max, into a buffer no larger than that"):
    val big = SttpHttpClient.readCapped(java.io.ByteArrayInputStream(Array.fill(1 << 20)(1.toByte)), 10)
    assertEquals((big.size, big.bytes.length), (64 * 1024, 64 * 1024))
    val capped = SttpHttpClient.readCapped(java.io.ByteArrayInputStream(Array.fill(1 << 20)(1.toByte)), 200000)
    assert(capped.size > 200000 && capped.size <= 200000 + 64 * 1024, capped.size)
    assert(capped.bytes.length <= 200000 + 64 * 1024, capped.bytes.length)
    val small = SttpHttpClient.readCapped(java.io.ByteArrayInputStream(Array[Byte](1, 2)), 10)
    assertEquals(small.bytes.take(small.size).toVector, Vector[Byte](1, 2))

  test("curl's error codes become readable reasons"):
    def describe(msg: String) = SttpHttpClient.describe(RuntimeException(msg), 3.seconds)
    assertEquals(describe("Command failed with status OPERATION_TIMEDOUT"), "no response within 3000 ms")
    assertEquals(describe("curl transfer failed with CURLcode 28"), "no response within 3000 ms")
    assertEquals(describe("Request to http://h/ failed: no HTTP response received (CURLcode 7)"), "cannot connect")
    assertEquals(describe("Command failed with status COULDNT_RESOLVE_HOST"), "cannot resolve the host")
    assertEquals(describe("Command failed with status PARTIAL_FILE"), "partial file")
    assertEquals(SttpHttpClient.describe(RuntimeException("outer", RuntimeException("inner")), 1.second), "inner")

  test("utf8Prefix keeps at most max bytes and never cuts a character"):
    val bytes = "aé€".getBytes(UTF_8) // 1 + 2 + 3 bytes
    val expected = Vector("", "a", "a", "aé", "aé", "aé", "aé€", "aé€")
    assertEquals((0 to 7).map(HttpResponse.utf8Prefix(bytes, bytes.length, _)), expected)
    assertEquals((0 to 7).map(HttpResponse.utf8Prefix(bytes :+ 'x'.toByte, bytes.length, _)), expected)
