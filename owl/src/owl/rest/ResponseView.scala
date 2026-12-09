// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import scala.util.control.NonFatal

import owl.ui.{Role, Span, Theme}
import owl.util.{Text, Units}

/** A response made ready for the response pane: the response without its body, and the body as display lines, see
  * [[ResponseView.bodyLines]]. A `dropped` body was let go to save memory, see [[RestState.KeptResponses]].
  */
final case class Received(response: HttpResponse, body: TextLines, dropped: Boolean = false):
  /** This response without its body, which is shown as dropped. */
  def withoutBody: Received = copy(body = TextLines.empty, dropped = true)

object Received:
  def of(response: HttpResponse): Received = Received(response.copy(body = ""), ResponseView.bodyLines(response))

/** Lines kept as one text, joined by `\n`, and the offsets where they end: a long body costs a few objects, not one per
  * line. A line is cut out of the text when it is shown.
  */
final class TextLines private (private val text: String, private val ends: Array[Int]):
  def size: Int = ends.length
  def isEmpty: Boolean = ends.isEmpty

  /** Line `i`. */
  def apply(i: Int): String = prefix(i, Int.MaxValue)

  /** The first `maxChars` chars of line `i`, without the first half of a surrogate pair at the cut: what a pane can
    * show of a long line, without copying all of it.
    */
  def prefix(i: Int, maxChars: Int): String =
    val start = if i == 0 then 0 else ends(i - 1) + 1
    val end =
      if ends(i) - start <= maxChars.max(0) then ends(i)
      else if maxChars > 0 && text.charAt(start + maxChars - 1).isHighSurrogate then start + maxChars - 1
      else start + maxChars.max(0)
    text.substring(start, end)

  def toVector: Vector[String] = Vector.tabulate(size)(apply)

  override def equals(that: Any): Boolean = that match
    case t: TextLines => text == t.text && java.util.Arrays.equals(ends, t.ends)
    case _            => false
  override def hashCode: Int = text.hashCode
  override def toString: String = s"TextLines($size lines)"

object TextLines:
  val empty: TextLines = TextLines("", Array.emptyIntArray)

  /** The lines of `text` that end at `ends`. */
  private[rest] def apply(text: String, ends: Array[Int]): TextLines = new TextLines(text, ends)

/** The response pane of a request editor: the result of the last send, a response or why there is none; whether the
  * headers are shown; and `scroll`, the first line shown of the headers and the body.
  */
final case class ResponsePane(
    result: Option[Either[String, Received]] = None,
    headersOpen: Boolean = false,
    scroll: Int = 0
):
  def received: Option[Received] = result.flatMap(_.toOption)

  /** The number of lines that scroll, see [[ResponseView.lines]]. */
  def lineCount: Int = received.fold(0)(ResponseView.lineCount(_, headersOpen))

  /** The largest scroll offset in a view `view` lines high. */
  def maxScroll(view: Int): Int = (lineCount - view.max(1)).max(0)

  /** The pane scrolled to `to`, kept inside the lines of a view `view` lines high. */
  def scrolledTo(to: Int, view: Int): ResponsePane = copy(scroll = to.min(maxScroll(view)).max(0))

/** Response text made ready for the response pane. */
object ResponseView:
  /** The reason phrases of the common status codes. */
  private val Reasons = Map(
    100 -> "Continue",
    101 -> "Switching Protocols",
    200 -> "OK",
    201 -> "Created",
    202 -> "Accepted",
    204 -> "No Content",
    206 -> "Partial Content",
    301 -> "Moved Permanently",
    302 -> "Found",
    303 -> "See Other",
    304 -> "Not Modified",
    307 -> "Temporary Redirect",
    308 -> "Permanent Redirect",
    400 -> "Bad Request",
    401 -> "Unauthorized",
    403 -> "Forbidden",
    404 -> "Not Found",
    405 -> "Method Not Allowed",
    406 -> "Not Acceptable",
    408 -> "Request Timeout",
    409 -> "Conflict",
    410 -> "Gone",
    413 -> "Content Too Large",
    415 -> "Unsupported Media Type",
    422 -> "Unprocessable Content",
    429 -> "Too Many Requests",
    500 -> "Internal Server Error",
    501 -> "Not Implemented",
    502 -> "Bad Gateway",
    503 -> "Service Unavailable",
    504 -> "Gateway Timeout"
  )

  /** At most this many characters of the body are shown. */
  val MaxShownChars: Int = 8 * 1024 * 1024

  /** The body line of a response whose body was dropped to save memory. */
  val DroppedText: String = "(dropped to save memory: [Ctrl+S] sends again)"

  /** The most bytes of a response body read for the pane: as many as [[MaxShownChars]], since a character of UTF-8 has
    * at least one byte.
    */
  val MaxReadBytes: Int = MaxShownChars

  /** The body as lines joined by `\n`: JSON pretty-printed with an indent of 2, other text as it is, each line run
    * through [[Text.sanitize]]. A body counts as JSON if its content type says so or it starts with `{` or `[`, and it
    * parses and nests no deeper than [[openapi.Json.MaxDepth]]; numbers keep their exact digits. Only the first
    * [[MaxShownChars]] characters are kept.
    */
  def prettyBody(resp: HttpResponse): String = shown(resp).joined()

  /** [[prettyBody]] as lines, without the empty lines at the end; an empty body has none. A body cut short at
    * [[MaxShownChars]] ends with `… truncated (12.3 MiB total)`, one the client stopped reading without knowing its
    * full size with `… truncated (over 8.0 MiB)`.
    */
  def bodyLines(resp: HttpResponse): TextLines =
    val lines = shown(resp)
    lines.result(
      Option.when(lines.full || resp.truncated)(
        s"${Text.Ellipsis} truncated (${size(resp)}${if sizeKnown(resp) then " total" else ""})"
      )
    )

  private def sizeKnown(resp: HttpResponse): Boolean = !resp.truncated || resp.fullSizeBytes.nonEmpty

  /** The size of the body, `over 8.0 MiB` if the client stopped reading it without knowing its full size. */
  private def size(resp: HttpResponse): String =
    resp.fullSizeBytes.fold(
      if resp.truncated then s"over ${Units.bytes(resp.sizeBytes)}" else Units.bytes(resp.sizeBytes)
    )(Units.bytes)

  /** The lines of [[prettyBody]], and whether they were cut at [[MaxShownChars]]; built in one pass, without the whole
    * pretty-printed text.
    */
  private def shown(resp: HttpResponse): Lines =
    val body = resp.body
    val tryJson = resp.contentType.exists(isJson) || body.dropWhile(_.isWhitespace).headOption.exists("{[".contains(_))
    // reformatTo renders the parsed tokens directly, so `12345678901234567890` and `1.50` stay as they are
    def collect(write: Lines => Unit): Option[Lines] =
      val lines = Lines(MaxShownChars)
      try
        write(lines)
        Some(lines)
      catch
        case Lines.Full  => Some(lines)
        case NonFatal(_) => Option.when(lines.full)(lines) // not JSON, unless the parser wrapped the stop
    // reformatTo buffers the indentation of all open levels before it writes, so a deeply nested body stays raw text
    val pretty = tryJson && openapi.Json.nestingWithin(body, openapi.Json.MaxDepth)
    val json = if pretty then collect(ujson.reformatTo(body, _, indent = 2)) else None
    json.orElse(collect(_.write(body))).get

  /** A writer that splits what it gets into sanitized lines, joined in one text, and stops with [[Lines.Full]] after
    * `max` characters.
    */
  private final class Lines(max: Int) extends java.io.Writer:
    private val text = java.lang.StringBuilder()
    private val ends = Array.newBuilder[Int]
    private val line = java.lang.StringBuilder()
    private var chars = 0
    private var count = 0
    // the number of lines up to the last that is not blank, and where it ends in `text`
    private var filled = 0
    private var filledEnd = 0
    var full = false

    private def endLine(): Unit =
      val sane = Text.sanitize(line.toString)
      line.setLength(0)
      if count > 0 then text.append('\n')
      text.append(sane)
      ends += text.length
      count += 1
      if sane.trim.nonEmpty then
        filled = count
        filledEnd = text.length

    private def put(c: Char): Unit =
      if chars >= max then
        full = true
        throw Lines.Full
      chars += 1
      if c == '\n' then endLine() else line.append(c)

    override def write(c: Int): Unit = put(c.toChar)
    override def write(s: String, off: Int, len: Int): Unit = for i <- off until off + len do put(s.charAt(i))
    def write(cs: Array[Char], off: Int, len: Int): Unit = for i <- off until off + len do put(cs(i))
    def flush(): Unit = ()
    def close(): Unit = ()

    /** All the lines joined by `\n`. */
    def joined(): String =
      endLine()
      text.toString

    /** The lines up to the last that is not blank, then `note` if there is one. */
    def result(note: Option[String]): TextLines =
      endLine()
      text.setLength(filledEnd)
      val kept = ends.result().take(filled)
      note.fold(TextLines(text.toString, kept)): n =>
        if filled > 0 then text.append('\n')
        text.append(n)
        TextLines(text.toString, kept :+ text.length)

  private object Lines:
    object Full extends scala.util.control.ControlThrowable

  /** True for `application/json`, `application/problem+json` and the like, with or without parameters. */
  def isJson(contentType: String): Boolean =
    val media = contentType.takeWhile(_ != ';').trim.toLowerCase
    media.endsWith("/json") || media.endsWith("+json")

  /** `200 OK` for a known code, else just the code. */
  def statusText(code: Int): String = Reasons.get(code).fold(code.toString)(r => s"$code $r")

  /** The status in its role (see [[Theme.httpStatus]]), then the duration and the size: `200 OK · 42 ms · 1.2 KiB`. */
  def statusLine(resp: HttpResponse): Vector[Span] =
    Vector(
      Span(statusText(resp.status), Theme.httpStatus(resp.status)),
      Span(s" · ${Units.grouped(resp.durationMillis)} ms · ${size(resp)}")
    )

  /** The number of [[lines]]: the headers heading, the headers if `headersOpen`, and the body (at least one line). */
  def lineCount(r: Received, headersOpen: Boolean): Int =
    1 + (if headersOpen then r.response.headers.size else 0) + r.body.size.max(1)

  /** The lines `from` until `from + count` of the scrolling part of the pane: the heading `→ Headers (3)`, or
    * `▼ Headers (3)` and the headers below it if `headersOpen`; then the body, `(empty body)`, or [[DroppedText]]. A
    * body line is cut to its first `maxChars` chars, so a long one costs no more than the pane shows of it.
    */
  def lines(
      r: Received,
      headersOpen: Boolean,
      from: Int,
      count: Int,
      maxChars: Int = Int.MaxValue
  ): Vector[Vector[Span]] =
    val headers = r.response.headers
    val heading = Vector(Span(s"${if headersOpen then "▼" else "→"} Headers (${headers.size})", Role.Heading))
    def header(i: Int) =
      val (name, value) = headers(i)
      Vector(Span(s"  ${Text.sanitize(name)}: ", Role.Heading), Span(Text.sanitize(value)))
    val shownHeaders = if headersOpen then headers.size else 0
    def line(i: Int): Vector[Span] =
      if i == 0 then heading
      else if i <= shownHeaders then header(i - 1)
      else if r.dropped then Vector(Span(DroppedText, Role.Disabled))
      else if r.body.isEmpty then Vector(Span("(empty body)", Role.Disabled))
      else Vector(Span(r.body.prefix(i - 1 - shownHeaders, maxChars)))
    (from.max(0) until (from.max(0) + count).min(lineCount(r, headersOpen))).toVector.map(line)
