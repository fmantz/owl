// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

import scala.util.control.NonFatal

/** Reads the text of a spec document, JSON or YAML, into a JSON value. */
object SpecLoader:
  /** Parses `text` as JSON when it starts with `{` (falling back to YAML unless `json`), otherwise as YAML. JSON nested
    * deeper than [[Json.MaxDepth]] is rejected before parsing.
    *
    * `hint` names the source (URL or file name) and prefixes error messages; it may be empty. `json` says the source
    * declares JSON, e.g. by its content type, so that text starting with `{` is not parsed a second time as YAML.
    */
  def load(text: String, hint: String, json: Boolean = false): Either[String, ujson.Value] =
    val body = text.stripPrefix("\uFEFF")
    val parsed =
      if body.forall(_.isWhitespace) then Left("empty document")
      else if body.dropWhile(_.isWhitespace).startsWith("{") then
        // checked first, as both parsers hold every open level in memory; a YAML flow mapping nests by the same brackets
        if !Json.nestingWithin(body, Json.MaxDepth) then Left(Json.TooDeep().getMessage)
        else
          val asJson = readJson(body)
          if json then asJson else asJson.left.flatMap(e => Yaml.toJson(body).left.map(_ => e))
      else Yaml.toJson(body)
    parsed.left.map(e => if hint.isEmpty then e else s"$hint: $e")

  private def readJson(text: String): Either[String, ujson.Value] =
    try Right(ujson.read(text))
    catch case NonFatal(e) => Left(s"invalid JSON: ${String.valueOf(e.getMessage)}")
