// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import java.nio.charset.StandardCharsets
import java.util.Base64

import scala.util.matching.Regex

import owl.rest.openapi.{ArrayStyle, Endpoint, RequestBody, Urls}

/** How a request authenticates; kept in memory only. */
enum Auth:
  case None
  case Bearer(token: String)
  case Basic(user: String, password: String)

/** What the user filled in for one request. Query params keep their order, a name may repeat, and the value of an array
  * param lists its items comma-separated; headers with a blank name are skipped.
  */
final case class RequestValues(
    pathParams: Map[String, String] = Map.empty,
    queryParams: Vector[(String, String)] = Vector.empty,
    headers: Vector[(String, String)] = Vector.empty,
    body: Option[String] = None,
    auth: Auth = Auth.None
)

/** Turns an endpoint and the user's values into an [[HttpRequest]]. */
object RequestBuilder:
  private val Placeholder = "\\{([^{}]+)\\}".r

  /** Characters that are a header name (RFC 9110 token) besides letters and digits. */
  private val TokenChars = "!#$%&'*+-.^_`|~"

  private val HexDigits = "0123456789ABCDEF"

  /** Header parameters a spec declares in vain (OpenAPI 3.x ignores them): the request sets these itself. */
  val IgnoredHeaderParams: Set[String] = Set("accept", "content-type", "authorization")

  /** The methods the HTTP client can't send with a body ([[SttpHttpClient.send]]), even if the spec declares one. */
  val NoBodyMethods: Set[String] = Set("GET", "HEAD")

  /** The request for `endpoint` on `baseUrl`:
    *   - each `{name}` of the path is replaced by its URL-encoded value, which must not be empty;
    *   - the query params are URL-encoded; an empty value is skipped, but a required query param needs one; an array
    *     param's comma-separated items are sent as its spec says, e.g. `tags=a&tags=b` or `tags=a,b`;
    *   - the base URL and the path are joined with one `/`;
    *   - a required header parameter needs a header with a value, except those of [[IgnoredHeaderParams]];
    *   - Bearer and Basic auth replace an `Authorization` header of the user;
    *   - a body gets the endpoint's content type (default `application/json`) unless the user set `Content-Type`; the
    *     spec's value must be a valid header value like the user's; a blank body is no body, which a required one must
    *     not be; a URL-encoded form body needs a value for each required formData parameter;
    *   - a method of [[NoBodyMethods]] sends no body, even if the spec requires one.
    */
  def build(baseUrl: String, endpoint: Endpoint, values: RequestValues): Either[String, HttpRequest] =
    for
      base <- checkBase(baseUrl)
      path <- fillPath(endpoint.path, values.pathParams)
      query <- queryString(endpoint, values.queryParams)
      headers <- checkHeaders(values.headers)
      _ <- requiredHeaders(endpoint, headers)
      auth <- authHeader(values.auth)
      body <- bodyOf(endpoint, values.body)
      contentType <- contentTypeHeader(endpoint, headers, body)
    yield
      val userHeaders = if auth.isEmpty then headers else headers.filterNot(_._1.equalsIgnoreCase("Authorization"))
      HttpRequest(endpoint.method, join(base, path) + query, userHeaders ++ auth ++ contentType, body)

  /** `s` percent-encoded as UTF-8, keeping only the unreserved characters `A–Z a–z 0–9 - . _ ~`, so it is safe in a
    * path segment and in a query name or value.
    */
  def encode(s: String): String =
    val sb = StringBuilder()
    for b <- s.getBytes(StandardCharsets.UTF_8) do
      val c = (b & 0xff).toChar
      if (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || "-._~".contains(c) then sb += c
      else sb += '%' += HexDigits(c >> 4) += HexDigits(c & 0xf)
    sb.result()

  /** `base` and `path` with exactly one `/` between them; an empty path leaves `base` as it is. */
  def join(base: String, path: String): String =
    val b = Urls.trimSlash(base)
    if path.isEmpty then b else b + "/" + path.dropWhile(_ == '/')

  private def checkBase(baseUrl: String): Either[String, String] =
    val base = baseUrl.trim
    val lower = base.toLowerCase
    if base.isEmpty then Left("The base URL is empty")
    else if !(lower.startsWith("http://") || lower.startsWith("https://")) then
      Left("The base URL must start with http:// or https://")
    else if Urls.parse(base).isEmpty then Left(s"The base URL \"$base\" has no host")
    else if base.exists(c => c.isWhitespace || c.isControl) then Left("The base URL must not contain spaces")
    else Right(base)

  private def fillPath(path: String, values: Map[String, String]): Either[String, String] =
    Placeholder.findAllMatchIn(path).map(_.group(1)).find(n => values.get(n).forall(_.isEmpty)) match
      case Some(name) => Left(s"Path parameter \"$name\" is required")
      case _          => Right(Placeholder.replaceAllIn(path, m => Regex.quoteReplacement(encode(values(m.group(1))))))

  /** The query params as names with encoded values: the value of an array parameter of `endpoint` is split at commas
    * into its trimmed items, which are sent as its [[Param.arrayStyle]] says; empty values and items are left out.
    */
  private def queryString(endpoint: Endpoint, params: Vector[(String, String)]): Either[String, String] =
    def arrayStyle(name: String) = endpoint.params.find(p => p.in == "query" && p.name == name).flatMap(_.arrayStyle)
    val filled = params
      .filter(_._1.trim.nonEmpty)
      .flatMap: (name, value) =>
        def items = value.split(',').toVector.map(_.trim).filter(_.nonEmpty).map(encode)
        arrayStyle(name) match
          case None                         => Option.when(value.nonEmpty)(name -> encode(value)).toVector
          case Some(ArrayStyle.Repeat)      => items.map(name -> _)
          case Some(ArrayStyle.Joined(sep)) => Option.when(items.nonEmpty)(name -> items.mkString(sep)).toVector
    endpoint.params.find(p => p.in == "query" && p.required && !filled.exists(_._1 == p.name)) match
      case Some(p) => Left(s"Query parameter \"${p.name}\" is required")
      case _ => Right(if filled.isEmpty then "" else filled.map((n, v) => s"${encode(n)}=$v").mkString("?", "&", ""))

  /** Why `name` and `value` (both trimmed) can't be sent as a header, if they can't: the name must be an RFC 9110
    * token, the value free of control characters other than tab.
    */
  def headerError(name: String, value: String): Option[String] =
    val (n, v) = (name.trim, value.trim)
    if n.isEmpty then Some("The header name is empty")
    else if !n.forall(c => (c.isLetterOrDigit && c < 128) || TokenChars.contains(c)) then
      Some(s"\"$n\" is not a valid header name")
    else if v.exists(c => c.isControl && c != '\t') then
      Some(s"The value of header \"$n\" must not contain control characters")
    else None

  /** `headers` trimmed and without those with a blank name, or why one of them can't be sent. */
  private[rest] def checkHeaders(headers: Vector[(String, String)]): Either[String, Vector[(String, String)]] =
    val named = headers.map((n, v) => (n.trim, v.trim)).filter(_._1.nonEmpty)
    named.flatMap((n, v) => headerError(n, v)).headOption.toLeft(named)

  private def requiredHeaders(endpoint: Endpoint, headers: Vector[(String, String)]): Either[String, Unit] =
    def present(name: String) = headers.exists((n, v) => n.equalsIgnoreCase(name) && v.nonEmpty)
    endpoint.params
      .find(p => p.in == "header" && p.required && !IgnoredHeaderParams(p.name.toLowerCase) && !present(p.name))
      .map(p => s"Header \"${p.name}\" is required")
      .toLeft(())

  /** The `Content-Type` that `body` needs from the endpoint; it comes from the spec, so it is not to be trusted. */
  private def contentTypeHeader(
      endpoint: Endpoint,
      headers: Vector[(String, String)],
      body: Option[String]
  ): Either[String, Option[(String, String)]] =
    if body.isEmpty || headers.exists(_._1.equalsIgnoreCase("Content-Type")) then Right(None)
    else checkHeaders(Vector("Content-Type" -> endpoint.body.fold("application/json")(_.contentType))).map(_.headOption)

  private def authHeader(auth: Auth): Either[String, Option[(String, String)]] = auth match
    case Auth.None          => Right(None)
    case Auth.Bearer(token) =>
      val t = token.trim
      if t.isEmpty then Left("The Bearer token is empty")
      else if t.exists(_.isControl) then Left("The Bearer token must not contain control characters")
      else Right(Some("Authorization" -> s"Bearer $t"))
    case Auth.Basic(user, password) =>
      val credentials = Base64.getEncoder.encodeToString(s"$user:$password".getBytes(StandardCharsets.UTF_8))
      Right(Some("Authorization" -> s"Basic $credentials"))

  private def bodyOf(endpoint: Endpoint, body: Option[String]): Either[String, Option[String]] =
    val text = body.filter(_.trim.nonEmpty)
    if NoBodyMethods(endpoint.method) then
      if text.nonEmpty then Left(s"${endpoint.method} can't send a body; clear it to send") else Right(None)
    else if text.isEmpty && endpoint.body.exists(_.required) then Left("The request body is required")
    else formFieldError(endpoint, text).toLeft(text)

  /** Why the URL-encoded form `body` can't be sent, if it lacks a value for a required formData parameter. */
  private def formFieldError(endpoint: Endpoint, body: Option[String]): Option[String] =
    val filled = body.fold(Set.empty[String]): b =>
      b.split('&')
        .iterator
        .map(_.split("=", 2))
        .collect { case Array(name, value) if value.trim.nonEmpty => name.trim }
        .toSet
    endpoint.params
      .find(p => p.in == "formData" && p.required && !filled(encode(p.name)) && !filled(p.name))
      .filter(_ => body.nonEmpty && endpoint.body.exists(_.contentType == RequestBody.FormUrlEncoded))
      .map(p => s"Form field \"${p.name}\" is required")
