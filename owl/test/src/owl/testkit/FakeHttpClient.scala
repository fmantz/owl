// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import java.nio.charset.StandardCharsets
import java.util.concurrent.ConcurrentLinkedQueue

import scala.concurrent.duration.FiniteDuration
import scala.jdk.CollectionConverters.*

import owl.rest.{HttpClient, HttpRequest, HttpResponse}

/** An [[HttpClient]] that answers from `responses` by URL and with `default` for every other URL. Like the real client
  * it keeps at most `maxBytes` of a body and marks the response truncated. It records the requests in the order they
  * were sent.
  */
final class FakeHttpClient(
    responses: Map[String, Either[String, HttpResponse]],
    default: Either[String, HttpResponse] = Right(FakeHttpClient.notFound)
) extends HttpClient:
  private val log = ConcurrentLinkedQueue[(HttpRequest, Int)]()

  def send(req: HttpRequest, timeout: FiniteDuration, maxBytes: Int): Either[String, HttpResponse] =
    log.add(req -> maxBytes)
    responses.getOrElse(req.url, default).map { resp =>
      val bytes = resp.body.getBytes(StandardCharsets.UTF_8)
      if bytes.length <= maxBytes then resp
      else
        val body = String(bytes, 0, maxBytes, StandardCharsets.UTF_8)
        resp.copy(body = body, sizeBytes = maxBytes.toLong, truncated = true)
    }

  def requests: Vector[HttpRequest] = log.asScala.toVector.map(_._1)

  /** The `maxBytes` of each request, in the order sent. */
  def limits: Vector[Int] = log.asScala.toVector.map(_._2)

  def urls: Vector[String] = requests.map(_.url)

object FakeHttpClient:
  /** A response with `status`, `body` and a `Content-Type` header. */
  def response(status: Int, body: String, contentType: String = "application/json"): HttpResponse =
    HttpResponse(status, Vector("Content-Type" -> contentType), body, 1, body.getBytes(StandardCharsets.UTF_8).length)

  def ok(body: String, contentType: String = "application/json"): Either[String, HttpResponse] =
    Right(response(200, body, contentType))

  val notFound: HttpResponse = response(404, "Not Found", "text/plain")
