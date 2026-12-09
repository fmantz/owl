// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import java.io.InputStream
import java.nio.charset.StandardCharsets

import scala.concurrent.duration.FiniteDuration
import scala.scalanative.unsafe.{extern, toSize, CInt, CLong}
import scala.util.control.NonFatal

import sttp.capabilities.Effect
import sttp.client4.*
import sttp.client4.curl.CurlBackend
import sttp.client4.wrappers.{DelegateBackend, FollowRedirectsBackend}
import sttp.model.{Header, Method, Uri}
import sttp.monad.MonadError
import sttp.shared.Identity

/** A request as owl sends it; `url` is absolute and already encoded. */
final case class HttpRequest(method: String, url: String, headers: Vector[(String, String)], body: Option[String])

object HttpRequest:
  /** A GET of `url` without headers. */
  def get(url: String): HttpRequest = HttpRequest("GET", url, Vector.empty, None)

/** A response: the status code, the headers in the order received, the body decoded as UTF-8, the time from sending to
  * the full body and the body's size in bytes. A body larger than the limit of the send is not read further: `body`
  * holds only its first bytes up to the limit, `sizeBytes` is the limit and `truncated` is set; `fullSizeBytes` is then
  * the size the server announced in `Content-Length`, if it did for an unencoded body.
  */
final case class HttpResponse(
    status: Int,
    headers: Vector[(String, String)],
    body: String,
    durationMillis: Long,
    sizeBytes: Long,
    truncated: Boolean = false,
    fullSizeBytes: Option[Long] = None
):
  /** The value of the first header called `name`, ignoring case. */
  def header(name: String): Option[String] = headers.collectFirst { case (n, v) if n.equalsIgnoreCase(name) => v }

  def contentType: Option[String] = header("Content-Type")

  /** True for a 2xx status. */
  def isSuccess: Boolean = status >= 200 && status < 300

object HttpResponse:
  /** The most bytes of a body that a response keeps unless the send asks for fewer. */
  val MaxBodyBytes: Int = 32 * 1024 * 1024

  /** At most the first `max` of the first `length` bytes of `bytes` decoded as UTF-8, cut before a character that does
    * not fit whole.
    */
  private[rest] def utf8Prefix(bytes: Array[Byte], length: Int, max: Int): String =
    var end = length.min(max)
    if end < length then while end > 0 && (bytes(end) & 0xc0) == 0x80 do end -= 1
    String(bytes, 0, end, StandardCharsets.UTF_8)

/** Sends HTTP requests; called from many threads at once. */
trait HttpClient:
  /** Sends `req` and waits at most `timeout` for the whole response, of whose body it keeps at most `maxBytes`. Every
    * failure without a response, such as a refused connection or a timeout, is a readable Left; an error status is a
    * Right. Never throws.
    */
  def send(
      req: HttpRequest,
      timeout: FiniteDuration,
      maxBytes: Int = HttpResponse.MaxBodyBytes
  ): Either[String, HttpResponse]

/** Sends with libcurl through sttp's `CurlBackend`. Each call has a backend of its own, so threads never share one.
  * Redirects are followed, to http and https URLs only. The body is read as a stream and the transfer stops after
  * `maxBytes`.
  */
object SttpHttpClient extends HttpClient:
  /** What curl's error codes mean, for the codes a REST client meets. */
  private val CurlErrors = Map(
    "COULDNT_RESOLVE_HOST" -> "cannot resolve the host",
    "COULDNT_CONNECT" -> "cannot connect",
    "GOT_NOTHING" -> "empty reply from the server",
    "WEIRD_SERVER_REPLY" -> "the reply is not HTTP",
    "SSL_CONNECT_ERROR" -> "TLS handshake failed",
    "PEER_FAILED_VERIFICATION" -> "TLS certificate not trusted",
    "SSL_CACERT" -> "TLS certificate not trusted",
    "SEND_ERROR" -> "sending failed",
    "RECV_ERROR" -> "receiving failed",
    "URL_MALFORMAT" -> "malformed URL",
    "UNSUPPORTED_PROTOCOL" -> "unsupported protocol",
    "BAD_CONTENT_ENCODING" -> "cannot decode the compressed body",
    "TOO_MANY_REDIRECTS" -> "too many redirects"
  )

  /** The names of the codes above, for the streaming transfer, which reports curl's codes as numbers. */
  private val CurlCodes = Map(
    1 -> "UNSUPPORTED_PROTOCOL",
    3 -> "URL_MALFORMAT",
    6 -> "COULDNT_RESOLVE_HOST",
    7 -> "COULDNT_CONNECT",
    8 -> "WEIRD_SERVER_REPLY",
    18 -> "PARTIAL_FILE",
    28 -> "OPERATION_TIMEDOUT",
    35 -> "SSL_CONNECT_ERROR",
    47 -> "TOO_MANY_REDIRECTS",
    52 -> "GOT_NOTHING",
    55 -> "SEND_ERROR",
    56 -> "RECV_ERROR",
    60 -> "PEER_FAILED_VERIFICATION",
    61 -> "BAD_CONTENT_ENCODING",
    77 -> "SSL_CACERT"
  )

  /** `CURL_GLOBAL_ALL`: initialises TLS as well. */
  private val CurlGlobalAll: CLong = 3.toSize

  /** Sets up libcurl's global state. Call it once, before any thread sends: sttp never calls `curl_global_init`, and
    * the implicit one in the first `curl_easy_init` is not thread-safe before libcurl 7.84, so the threads of a
    * discovery could race on it. A failure is not reported here, since every later request reports it.
    */
  def init(): Unit = CurlC.curl_global_init(CurlGlobalAll): Unit

  private val CurlStatus = "Command failed with status ([A-Z0-9_]+)".r
  private val CurlNumber = "CURLcode (\\d+)".r.unanchored

  def send(req: HttpRequest, timeout: FiniteDuration, maxBytes: Int): Either[String, HttpResponse] =
    for
      method <- Method.safeApply(req.method).left.map(_ => s"\"${req.method}\" is not an HTTP method")
      uri <- Uri.parse(req.url).left.map(e => s"invalid URL ${req.url}: $e")
      // curl turns a GET or HEAD with a body into a POST
      _ <- Either.cond(
        req.body.isEmpty || !(method.is(Method.GET) || method.is(Method.HEAD)),
        (),
        s"$method can't send a body"
      )
      // the last check before curl, which would send a line break in a header as it is
      headers <- RequestBuilder.checkHeaders(req.headers)
      resp <- perform(req.copy(headers = headers), method, uri, timeout, maxBytes)
    yield resp

  private def perform(req: HttpRequest, method: Method, uri: Uri, timeout: FiniteDuration, maxBytes: Int) =
    val started = System.nanoTime()
    try
      // basicRequest asks for gzip and deflate, which curl then decodes; a header of the caller replaces that
      val start = if req.headers.exists(_._1.equalsIgnoreCase("Accept-Encoding")) then emptyRequest else basicRequest
      val withHeaders = req.headers.foldLeft(start.method(method, uri)) { case (r, (name, value)) =>
        r.header(Header(name, value), DuplicateHeaderBehavior.Add)
      }
      // a stream, so curl gets no further than the limit: closing it after readCapped ends the transfer
      val request = req.body
        .fold(withHeaders)(withHeaders.body(_))
        .readTimeout(timeout)
        .response(asInputStreamAlways(readCapped(_, maxBytes)))
      val backend = FollowRedirectsBackend(HttpOnlyBackend(CurlBackend(false)))
      val resp =
        try request.send(backend)
        finally backend.close()
      val read = resp.body
      val truncated = read.size > maxBytes
      val headers = resp.headers.map(h => h.name -> h.value).toVector
      Right(
        HttpResponse(
          status = resp.code.code,
          headers = headers,
          body = HttpResponse.utf8Prefix(read.bytes, read.size, maxBytes),
          durationMillis = (System.nanoTime() - started) / 1000000L,
          sizeBytes = read.size.min(maxBytes).toLong,
          truncated = truncated,
          fullSizeBytes = if truncated then announcedSize(headers).filter(_ > maxBytes) else None
        )
      )
    catch case NonFatal(e) => Left(describe(e, timeout))

  /** Sends only to http and https URLs. Below the redirects, so a `Location` such as `file:///etc/passwd` never reaches
    * curl, which would follow every protocol it supports.
    */
  private[rest] final class HttpOnlyBackend(delegate: SyncBackend) extends DelegateBackend(delegate) with SyncBackend:
    override def monad: MonadError[Identity] = delegate.monad

    def send[T](request: GenericRequest[T, Any & Effect[Identity]]): Response[T] =
      if request.uri.scheme.exists(s => s.equalsIgnoreCase("http") || s.equalsIgnoreCase("https")) then
        delegate.send(request)
      else throw IllegalArgumentException(s"redirect to an unsupported URL ${request.uri}")

  /** The size of the body in `Content-Length`, unless the body is encoded: curl decodes it, so the length on the wire
    * is not its size.
    */
  private[rest] def announcedSize(headers: Vector[(String, String)]): Option[Long] =
    def value(name: String) = headers.collectFirst { case (n, v) if n.equalsIgnoreCase(name) => v.trim }
    if value("Content-Encoding").exists(e => !e.equalsIgnoreCase("identity")) then None
    else value("Content-Length").flatMap(_.toLongOption).filter(_ >= 0)

  /** The first `size` bytes of `bytes` are the body as read. */
  private[rest] final class ReadBody(val bytes: Array[Byte], val size: Int)

  private val Chunk = 64 * 1024

  /** The bytes of `in` up to `max` and at most one chunk more, so that more than `max` bytes means the body is longer.
    * The buffer never grows past that, and it is not copied to a trimmed array.
    */
  private[rest] def readCapped(in: InputStream, max: Int): ReadBody =
    var buf = new Array[Byte](Chunk)
    var size = 0
    var n = 0
    while size <= max && {
        if buf.length - size < Chunk then buf = java.util.Arrays.copyOf(buf, (buf.length * 2).min(max + Chunk))
        n = in.read(buf, size, Chunk)
        n >= 0
      }
    do size += n
    ReadBody(buf, size)

  /** A readable reason for a failed request. */
  private[rest] def describe(e: Throwable, timeout: FiniteDuration): String =
    val root = Iterator.iterate(e)(_.getCause).takeWhile(_ != null).toVector.last
    val message = Option(root.getMessage).filter(_.nonEmpty).getOrElse(root.toString)
    message match
      case CurlStatus(code)   => reason(code, timeout)
      case CurlNumber(number) => CurlCodes.get(number.toInt).fold(message)(reason(_, timeout))
      case other              => other

  private def reason(code: String, timeout: FiniteDuration): String =
    if code == "OPERATION_TIMEDOUT" then s"no response within ${timeout.toMillis} ms"
    else CurlErrors.getOrElse(code, code.toLowerCase.replace('_', ' '))

/** libcurl functions sttp has no binding for. */
@extern
private object CurlC:
  /** Initialises what `flags` name of libcurl's global state; `CURLE_OK`, 0, on success. Not thread-safe. */
  def curl_global_init(flags: CLong): CInt = extern
