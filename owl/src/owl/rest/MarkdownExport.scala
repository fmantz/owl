// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import scala.collection.immutable.VectorBuilder
import scala.collection.mutable

import owl.rest.openapi.{ApiResponse, ApiSpec, Endpoint, JsonText, Param, Refs, RequestBody}
import owl.util.{Text, Units}

/** Renders an [[ApiSpec]] as a GitHub-flavoured Markdown document (pipe tables, fenced code blocks). */
object MarkdownExport:
  /** The section of the endpoints without a tag. */
  val DefaultTag = "default"

  /** The file name when the title gives no slug. */
  val FallbackFileName = "api-endpoints.md"

  private val MaxSlug = 64

  /** The levels of a body schema written out; deeper objects and arrays are written as `"…"`. */
  private val MaxSchemaDepth = 64

  /** The length at which a body schema's JSON is cut: 1 MiB. */
  private val MaxSchemaChars = 1024 * 1024

  /** The size in UTF-8 at which the document is cut: 256 MiB. Every endpoint writes out the schema of its body, so a
    * spec of a few MiB whose endpoints all refer to one large schema could otherwise ask for hundreds of GiB.
    */
  val MaxDocumentBytes: Long = 256L * 1024 * 1024

  /** The keys [[Refs.resolve]] adds to a schema; they are not part of the spec. */
  private val MarkerKeys = Set(Refs.SourceKey, Refs.CyclicKey, Refs.UnresolvedKey)

  /** The whole document: the title, version, description and base URLs, then one `## tag` section per tag in order of
    * first appearance (an endpoint with several tags is listed in each), with untagged endpoints under `## default`.
    * The same spec always gives the same text.
    */
  def render(spec: ApiSpec): String =
    val out = java.io.StringWriter()
    write(spec, out)
    out.toString

  /** Writes what [[render]] gives to `out` block by block, so the whole document is never in memory at once. Before
    * each endpoint, `step` gets the number of endpoints written and their total, an endpoint with several tags counting
    * once per tag; it may throw to stop the writing. The first block that would take the document over `maxBytes` and
    * all after it are left out, and a note ends the document instead. Returns false in that case. Control and format
    * characters from the spec are left out (see [[visible]]).
    */
  def write(
      spec: ApiSpec,
      out: java.io.Writer,
      maxBytes: Long = MaxDocumentBytes,
      step: (Int, Int) => Unit = (_, _) => ()
  ): Boolean =
    val groups = grouped(spec.endpoints)
    val total = groups.iterator.map(_._2.size).sum
    var done = 0
    val sections =
      groups.iterator.flatMap((tag, endpoints) =>
        Iterator(s"## ${oneLine(tag)}") ++ endpoints.iterator.flatMap { e =>
          step(done, total)
          done += 1
          endpoint(e)
        }
      )
    val blocks =
      (header(spec).iterator ++ (if groups.isEmpty then Iterator("_No endpoints_") else sections)).map(visible)
    def append(block: String): Unit =
      out.write("\n\n")
      out.write(block)
    val title = blocks.next()
    out.write(title)
    var size = utf8Size(title)
    val complete = blocks.forall { block =>
      size += 2 + utf8Size(block)
      val fits = size <= maxBytes
      if fits then append(block)
      fits
    }
    if !complete then append(s"_Cut at ${Units.bytes(maxBytes)}: the rest of the document is missing._")
    out.write("\n")
    complete

  /** `s` without the characters a terminal acts on when the file is shown, e.g. with `cat`, or that make the text read
    * as something else: control characters other than line feed and tab, and format characters such as bidi overrides.
    */
  private def visible(s: String): String =
    if s.forall(c => (c >= ' ' && c < '\u007f') || c == '\n' || c == '\t') then s
    else
      val sb = java.lang.StringBuilder(s.length)
      var i = 0
      while i < s.length do
        val cp = s.codePointAt(i)
        if cp == '\n' || cp == '\t' || (!Text.isControl(cp) && Character.getType(cp) != Character.FORMAT) then
          sb.appendCodePoint(cp)
        i += Character.charCount(cp)
      sb.toString

  private def utf8Size(s: String): Long = s.getBytes(java.nio.charset.StandardCharsets.UTF_8).length.toLong

  /** `<slug of the title>-api.md`, e.g. `swagger-petstore-api.md`; [[FallbackFileName]] when the slug is empty. */
  def defaultFileName(spec: ApiSpec): String =
    val slug = slugify(spec.title)
    if slug.isEmpty then FallbackFileName else slug + "-api.md"

  /** `s` in lower case, each run of characters other than ASCII letters and digits turned into one `-`, without leading
    * or trailing dashes and cut to 64 characters.
    */
  def slugify(s: String): String =
    val words = s.split("[^A-Za-z0-9]+").filter(_.nonEmpty).map(_.map(_.toLower))
    words.mkString("-").take(MaxSlug).stripSuffix("-")

  private def header(spec: ApiSpec): Vector[String] =
    val title = oneLine(spec.title)
    val version = Option.when(spec.version.strip.nonEmpty)(s"**Version:** ${oneLine(spec.version)}").toVector
    val servers =
      if spec.servers.isEmpty then "**Base URLs:** _none_"
      else spec.servers.map(url => s"- ${oneLine(url)}").mkString("**Base URLs:**\n\n", "\n", "")
    Vector(
      s"# ${if title.isEmpty then "Untitled API" else title}",
      (version :+ s"**Format:** ${spec.specVersion.label}").mkString(" · ")
    ) ++ spec.sourceUrl.map(url => s"**Source:** ${oneLine(url)}") ++ paragraph(spec.description) :+ servers

  /** The endpoints by tag, the tags in order of first appearance: an endpoint with several tags is in each group, one
    * without a tag under [[DefaultTag]]. The REST feature's endpoint tree uses the same grouping.
    */
  def grouped(endpoints: Vector[Endpoint]): Vector[(String, Vector[Endpoint])] =
    val groups = mutable.LinkedHashMap.empty[String, VectorBuilder[Endpoint]]
    endpoints.foreach { e =>
      val tags = e.tags.filter(_.strip.nonEmpty).distinct
      (if tags.isEmpty then Vector(DefaultTag) else tags).foreach(groups.getOrElseUpdate(_, VectorBuilder()) += e)
    }
    groups.iterator.map((tag, ops) => tag -> ops.result()).toVector

  private def endpoint(e: Endpoint): Vector[String] =
    Vector(s"### ${e.method} ${oneLine(e.path)}") ++ paragraph(e.summary) ++ paragraph(e.description) ++
      parameters(e.params) ++ e.body.toVector.flatMap(body) ++ responses(e.responses)

  private def parameters(params: Vector[Param]): Vector[String] =
    if params.isEmpty then Vector("_No parameters_")
    else
      val rows = params.map { p =>
        Vector(
          codeCell(p.name),
          cell(p.in),
          codeCell(p.schema.typeLabel),
          if p.required then "yes" else "no",
          cell(p.description.getOrElse(""))
        )
      }
      Vector("**Parameters**", table(Vector("Name", "In", "Type", "Required", "Description"), rows))

  /** The content type, the description and the schema: its type label, and the resolved schema as JSON unless it is an
    * unresolved `$ref`. A schema inlined more than once is written out the first time and as its `$ref` after that; the
    * JSON stops at [[MaxSchemaDepth]] levels and is cut at [[MaxSchemaChars]].
    */
  private def body(b: RequestBody): Vector[String] =
    val head = s"**Request body** (${code(oneLine(b.contentType))}${if b.required then ", required" else ""})"
    val label = s"Schema: ${code(b.schema.typeLabel)}"
    val schema =
      if b.schema.isUnresolved then Vector(label)
      else Vector(label, fenced("json", JsonText.bounded(MaxSchemaChars)(writeSchema(b.schema.json, _))))
    head +: (paragraph(b.description).toVector ++ schema)

  private def responses(responses: Vector[ApiResponse]): Vector[String] =
    if responses.isEmpty then Vector("_No responses_")
    else
      val rows =
        responses.map(r => Vector(cell(r.status), cell(r.description), r.schema.fold("")(s => codeCell(s.typeLabel))))
      Vector("**Responses**", table(Vector("Status", "Description", "Schema"), rows))

  private def table(head: Vector[String], rows: Vector[Vector[String]]): String =
    def row(cells: Vector[String]) = cells.mkString("| ", " | ", " |")
    (row(head) +: row(head.map(_ => "---")) +: rows.map(row)).mkString("\n")

  /** Text for a table cell: `|` escaped and line breaks as `<br>`, so the cell stays on its row. */
  private def cell(s: String): String = lineBreaks(s).strip.replace("|", "\\|").replace("\n", "<br>")

  /** A code span in a table cell; GFM takes `\|` as a pipe inside code spans too. */
  private def codeCell(s: String): String = code(oneLine(s).replace("|", "\\|"))

  /** `s` as a code span, with a backtick fence longer than any backtick run in it. */
  private def code(s: String): String =
    if s.isEmpty then ""
    else
      val ticks = "`" * (longestRun(s, '`') + 1)
      val pad = if s.startsWith("`") || s.endsWith("`") then " " else ""
      ticks + pad + s + pad + ticks

  private def fenced(lang: String, content: String): String =
    val fence = "`" * (longestRun(content, '`') + 1).max(3)
    s"$fence$lang\n$content\n$fence"

  private def longestRun(s: String, c: Char): Int =
    s.foldLeft((0, 0)) { case ((best, run), ch) => if ch == c then (best.max(run + 1), run + 1) else (best, 0) }._1

  /** Text for a single line, such as a heading: line breaks become spaces. */
  private def oneLine(s: String): String = lineBreaks(s).replace('\n', ' ').strip

  private def paragraph(s: Option[String]): Option[String] = s.map(lineBreaks(_).strip).filter(_.nonEmpty)

  private def lineBreaks(s: String): String = s.replace("\r\n", "\n").replace('\r', '\n')

  /** `json` as JSON indented by two spaces, without the markers of [[Refs.resolve]], each inlined schema written out
    * only where it is first met and as `{"$ref": ...}` after that. [[Refs.resolve]] shares one value between all uses
    * of a ref, so writing out every use would grow exponentially with the nesting of schemas that refer to each other.
    * A shared array (a ref to an array) carries no ref name, so it is written out where it is first met and as `"…"`
    * after that. Objects and arrays below [[MaxSchemaDepth]] levels are `"…"` too. The JSON goes straight to `out`,
    * with no copy of the schema built first, so a writer that stops at a length stops the walk there too.
    */
  private def writeSchema(json: ujson.Value, out: java.io.Writer): Unit =
    val written = collection.mutable.HashSet.empty[String]
    val arrays = java.util.Collections.newSetFromMap(java.util.IdentityHashMap[ujson.Arr, java.lang.Boolean]())
    def items(open: String, close: String, depth: Int, entries: Iterator[() => Unit]): Unit =
      out.write(open)
      if entries.hasNext then
        val indent = "\n" + "  " * (depth + 1)
        entries.zipWithIndex.foreach { (entry, i) =>
          out.write(if i == 0 then indent else "," + indent)
          entry()
        }
        out.write("\n" + "  " * depth)
      out.write(close)
    def walk(node: ujson.Value, depth: Int): Unit = node match
      case _: (ujson.Obj | ujson.Arr) if depth >= MaxSchemaDepth => ujson.writeTo(ujson.Str("…"), out)
      case o: ujson.Obj                                          =>
        o.value.get(Refs.SourceKey) match
          case Some(ujson.Str(ref)) if !written.add(ref) => walk(ujson.Obj("$ref" -> ujson.Str(ref)), depth)
          case _                                         =>
            val fields = o.value.iterator.filterNot((k, _) => MarkerKeys(k))
            items(
              "{",
              "}",
              depth,
              fields.map((k, v) =>
                () =>
                  ujson.writeTo(ujson.Str(k), out)
                  out.write(": ")
                  walk(v, depth + 1)
              )
            )
      case a: ujson.Arr =>
        if a.value.isEmpty || arrays.add(a) then
          items("[", "]", depth, a.value.iterator.map(v => () => walk(v, depth + 1)))
        else ujson.writeTo(ujson.Str("…"), out)
      case other => ujson.writeTo(other, out)
    walk(json, 0)
