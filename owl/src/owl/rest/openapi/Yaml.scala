// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

import scala.util.control.NoStackTrace
import scala.util.control.NonFatal

import org.virtuslab.yaml.*

/** Converts a YAML document to the JSON value it denotes, so YAML specs go through the same code as JSON ones. */
object Yaml:
  /** Ints beyond this magnitude don't survive a Double and stay strings. */
  private val MaxSafeInt = 9007199254740992L // 2^53

  /** What the aliases of a document may add when they are expanded, see [[Budget]]. */
  private[openapi] val MaxExpansion = 4_000_000

  /** Parses the first document of `text`.
    *
    * Scalars map by their resolved tag: int and float to numbers, bool, null, everything else (including quoted
    * scalars) to strings. Non-null `openapi`, `swagger`, `info.title` and `info.version` stay strings as written.
    * Mapping keys always become strings (`200:` gives `"200"`) and keep document order. Aliases are expanded, up to
    * [[MaxExpansion]]: a tiny document can otherwise denote more than memory holds.
    */
  def toJson(text: String): Either[String, ujson.Value] =
    try
      val src = Source.of(text)
      src.text.asNode match
        case Right(node) => Right(convert(node, src, Nil, Budget(MaxExpansion + 2L * text.length)))
        case Left(err)   => Left(s"invalid YAML: ${firstLine(err.msg)}")
    catch case NonFatal(e) => Left(s"invalid YAML: ${firstLine(String.valueOf(e.getMessage))}")

  /** The `text` scala-yaml parses, with every `\\` replaced by `pair`, a character the document lacks. scala-yaml 0.3.3
    * takes the `\"` of a double-quoted scalar that ends in `\\"` for an escaped quote and runs on into the next lines,
    * which can't happen without `\\`. [[text]] puts the backslashes back.
    */
  private final case class Source(text: String, pair: Option[Char])

  private object Source:
    def of(text: String): Source =
      val free =
        if !text.contains("\\\\") then None
        else (0xe000 to 0xf8ff).iterator.map(_.toChar).find(c => text.indexOf(c) < 0)
      free.fold(Source(text, None))(c => Source(text.replace("\\\\", c.toString), Some(c)))

  /** Fields OpenAPI types as strings, by their key path reversed: kept as written, so `version: 1.0` stays "1.0". */
  private val StringFields: Set[List[String]] =
    Set(List("openapi"), List("swagger"), List("title", "info"), List("version", "info"))

  /** Thrown where a document expands to more than its [[Budget]]. */
  private final class TooLarge extends RuntimeException("too large after expanding aliases") with NoStackTrace

  /** What converting a document may still produce: one for each node and one for each character of a scalar or key, as
    * aliases copy long ones as well. A document without aliases needs less than twice its length.
    */
  private final class Budget(var left: Long):
    def spend(n: Int): Unit =
      left -= n
      if left < 0 then throw TooLarge()

    /** `s`, paid for. */
    def spent(s: String): String =
      spend(s.length)
      s

  /** `path` holds the mapping keys from the root to `node`, innermost first; sequence items add `-`, a key that is no
    * scalar `?`. Throws [[Json.TooDeep]] below [[Json.MaxDepth]] levels and [[TooLarge]] past `budget`.
    */
  private def convert(node: Node, src: Source, path: List[String], budget: Budget): ujson.Value =
    budget.spend(1)
    node match
      case _ if path.lengthCompare(Json.MaxDepth) > 0                       => throw Json.TooDeep()
      case s: Node.ScalarNode if s.tag != Tag.nullTag && StringFields(path) => ujson.Str(text(s, src, budget))
      case s: Node.ScalarNode                                               => scalar(text(s, src, budget), s.tag)
      case s: Node.SequenceNode => ujson.Arr.from(s.nodes.map(convert(_, src, "-" :: path, budget)))
      case m: Node.MappingNode  =>
        ujson.Obj.from(ordered(m.mappings.toVector).map { (kn, vn) =>
          val k = key(kn, src, path, budget)
          k -> convert(vn, src, k :: path, budget)
        })

  /** Mapping entries in document order: by the key's start offset when every key has a position. */
  private def ordered(entries: Vector[(Node, Node)]): Vector[(Node, Node)] =
    if entries.forall(_._1.pos.isDefined) then entries.sortBy(_._1.pos.fold(0)(_.start.offset))
    else entries

  private def key(node: Node, src: Source, path: List[String], budget: Budget): String = node match
    case s: Node.ScalarNode => text(s, src, budget)
    case other              => budget.spent(ujson.write(convert(other, src, "?" :: path, budget)))

  /** The scalar's content. scala-yaml 0.3.3 hands plain and folded scalars over escaped (`\` doubled, line breaks as
    * the two characters `\n`) and double-quoted ones with their escapes unprocessed. A `Node` doesn't carry the style,
    * so it is read from the source at the node's position. The pair character of `src` is an escaped backslash in a
    * double-quoted scalar and two backslashes in any other.
    */
  private def text(s: Node.ScalarNode, src: Source, budget: Budget): String =
    val style = s.pos.fold('\'')(r => indicator(src.text, r.start.offset))
    val value = style match
      case '"'        => unescapeDoubleQuoted(s.value)
      case '\'' | '|' => s.value
      case _          => unescapePlain(s.value)
    budget.spent(src.pair.fold(value)(c => value.replace(c.toString, if style == '"' then "\\" else "\\\\")))

  /** The first character of the scalar at `offset`, after its tag and anchor if it has them. */
  private def indicator(src: String, offset: Int): Char =
    var i = offset
    while i < src.length && (src.charAt(i) == '!' || src.charAt(i) == '&') do
      while i < src.length && !src.charAt(i).isWhitespace do i += 1
      while i < src.length && src.charAt(i).isWhitespace do i += 1
    if i >= 0 && i < src.length then src.charAt(i) else ' '

  /** Undoes scala-yaml's escaping of plain and folded scalars. */
  private def unescapePlain(value: String): String =
    if value.indexOf('\\') < 0 then value
    else
      val out = StringBuilder()
      var i = 0
      while i < value.length do
        val c = value.charAt(i)
        if c == '\\' && i + 1 < value.length then
          out += (if value.charAt(i + 1) == 'n' then '\n' else value.charAt(i + 1))
          i += 2
        else
          out += c
          i += 1
      out.result()

  /** Processes the escapes of a YAML double-quoted scalar; an unknown escape is kept as written. */
  private def unescapeDoubleQuoted(value: String): String =
    if value.indexOf('\\') < 0 then value
    else
      val out = StringBuilder()
      var i = 0
      while i < value.length do
        val c = value.charAt(i)
        if c != '\\' || i + 1 >= value.length then
          out += c
          i += 1
        else
          val simple = value.charAt(i + 1) match
            case '0'  => Some("\u0000")
            case 'a'  => Some("\u0007")
            case 'b'  => Some("\b")
            case 't'  => Some("\t")
            case '\t' => Some("\t")
            case 'n'  => Some("\n")
            case 'v'  => Some("\u000b")
            case 'f'  => Some("\f")
            case 'r'  => Some("\r")
            case 'e'  => Some("\u001b")
            case ' '  => Some(" ")
            case '"'  => Some("\"")
            case '/'  => Some("/")
            case '\\' => Some("\\")
            case 'N'  => Some("\u0085")
            case '_'  => Some("\u00a0")
            case 'L'  => Some("\u2028")
            case 'P'  => Some("\u2029")
            case _    => None
          val hexLength = value.charAt(i + 1) match
            case 'x' => 2
            case 'u' => 4
            case 'U' => 8
            case _   => 0
          simple match
            case Some(s) =>
              out ++= s
              i += 2
            case None =>
              val code =
                if hexLength == 0 || i + 2 + hexLength > value.length then None
                else
                  try Some(Integer.parseInt(value.substring(i + 2, i + 2 + hexLength), 16))
                  catch case _: NumberFormatException => None
              code.filter(Character.isValidCodePoint) match
                case Some(cp) =>
                  out.appendAll(Character.toChars(cp))
                  i += 2 + hexLength
                case None =>
                  out += c
                  i += 1
      out.result()

  private def scalar(value: String, tag: Tag): ujson.Value =
    if tag == Tag.nullTag then ujson.Null
    else if tag == Tag.boolean then ujson.Bool(value.equalsIgnoreCase("true"))
    else if tag == Tag.int then integer(value).fold(ujson.Str(value))(n => ujson.Num(n.toDouble))
    else if tag == Tag.float then
      value.toDoubleOption.filter(d => !d.isNaN && !d.isInfinite).fold(ujson.Str(value))(ujson.Num(_))
    else ujson.Str(value)

  /** A YAML core-schema int (`-12`, `+7`, `0o17`, `0x1F`) that a Double holds exactly. */
  private def integer(value: String): Option[Long] =
    val parsed =
      try
        if value.startsWith("0x") then Some(java.lang.Long.parseLong(value.drop(2), 16))
        else if value.startsWith("0o") then Some(java.lang.Long.parseLong(value.drop(2), 8))
        else Some(java.lang.Long.parseLong(value))
      catch case _: NumberFormatException => None
    parsed.filter(n => n <= MaxSafeInt && n >= -MaxSafeInt)

  private def firstLine(msg: String): String =
    msg.linesIterator.map(_.trim).find(_.nonEmpty).getOrElse("unknown error")
