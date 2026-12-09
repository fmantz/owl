// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

import Json.*

/** Builds an [[ApiSpec]] from a Swagger 2.0, OpenAPI 3.0 or 3.1 document. */
object OpenApiParser:
  /** HTTP methods in the order endpoints are listed within a path. */
  val Methods: Vector[String] = Vector("get", "put", "post", "delete", "options", "head", "patch", "trace")

  /** Schema keywords of a Swagger 2.0 non-body parameter, which has no `schema` of its own. */
  private val ParamSchemaKeys = Set(
    "type",
    "format",
    "items",
    "enum",
    "default",
    "minimum",
    "maximum",
    "exclusiveMinimum",
    "exclusiveMaximum",
    "minLength",
    "maxLength",
    "pattern",
    "minItems",
    "maxItems",
    "uniqueItems",
    "multipleOf"
  )

  /** Parses a spec document; `sourceUrl` is where it was fetched from and resolves relative server URLs. */
  def parse(json: ujson.Value, sourceUrl: Option[String]): Either[String, ApiSpec] =
    parse(json, sourceUrl, Json.Fingerprint())

  /** [[parse]], hashing the endpoints' fingerprints with `fingerprints`, one memo shared by all of them. */
  private[openapi] def parse(
      json: ujson.Value,
      sourceUrl: Option[String],
      fingerprints: Json.Fingerprint
  ): Either[String, ApiSpec] = json match
    case root: ujson.Obj =>
      for
        version <- detect(root)
        doc <- resolved(root)
        found <- endpoints(doc, version)
      yield
        found.foreach(_.fingerprintWith(fingerprints)) // here, in the job that parses, not later on the UI thread
        val info = doc.at("info").getOrElse(ujson.Obj())
        ApiSpec(
          specVersion = version,
          title = info.textAt("title").getOrElse(""),
          version = info.textAt("version").getOrElse(""),
          description = text(info, "description"),
          servers = servers(doc, version, sourceUrl),
          endpoints = found,
          sourceUrl = sourceUrl
        )
    case _ => Left("not an OpenAPI document: the top level is not an object")

  private def resolved(root: ujson.Obj): Either[String, ujson.Value] =
    try Right(Refs.resolve(root))
    catch case e: Json.TooDeep => Left(s"invalid spec: ${e.getMessage}")

  private def detect(root: ujson.Obj): Either[String, SpecVersion] =
    val supported = "owl reads Swagger 2.0, OpenAPI 3.0 and 3.1"
    (root.at("swagger").flatMap(scalarText), root.at("openapi").flatMap(scalarText)) match
      case (Some("2.0" | "2"), _) => Right(SpecVersion.Swagger2)
      case (Some(other), _)       => Left(s"unsupported Swagger version $other; $supported")
      case (None, Some(v)) if v == "3" || v == "3.0" || v.startsWith("3.0.") => Right(SpecVersion.OpenApi30)
      case (None, Some(v)) if v == "3.1" || v.startsWith("3.1.")             => Right(SpecVersion.OpenApi31)
      case (None, Some(v)) => Left(s"unsupported OpenAPI version $v; $supported")
      case (None, None)    => Left("not an OpenAPI document: no \"openapi\" or \"swagger\" field")

  private def endpoints(doc: ujson.Value, version: SpecVersion): Either[String, Vector[Endpoint]] =
    doc.at("paths") match
      case None | Some(ujson.Null) => Right(Vector.empty)
      case Some(paths: ujson.Obj)  =>
        Right(paths.entries.filterNot(_._1.startsWith("x-")).flatMap { (path, item) =>
          val shared = item.arrAt("parameters")
          Methods.flatMap(m => item.objAt(m).map(endpoint(doc, version, m, path, _, shared)))
        })
      case Some(_) => Left("invalid spec: \"paths\" is not an object")

  private def endpoint(
      doc: ujson.Value,
      version: SpecVersion,
      method: String,
      path: String,
      op: ujson.Obj,
      shared: Vector[ujson.Value]
  ): Endpoint =
    val all = mergeParams(shared, op.arrAt("parameters"))
    val swagger = version == SpecVersion.Swagger2
    val (bodyParams, others) = if swagger then all.partition(_.textAt("in").contains("body")) else (Vector.empty, all)
    val params = others.flatMap(param(swagger, _))
    val body =
      if swagger then bodyParams.headOption.map(swaggerBody(doc, op, _)).orElse(formBody(doc, op, params))
      else op.at("requestBody").flatMap(openApiBody)
    Endpoint(
      method = method.toUpperCase,
      path = path,
      tags = op.arrAt("tags").flatMap(scalarText),
      summary = text(op, "summary"),
      description = text(op, "description"),
      operationId = text(op, "operationId"),
      params = params,
      body = body,
      responses = responses(swagger, op)
    )

  /** Path-level parameters followed by the operation's own; an operation parameter replaces the path-level one with the
    * same name and location in place.
    */
  private def mergeParams(shared: Vector[ujson.Value], own: Vector[ujson.Value]): Vector[ujson.Value] =
    def key(p: ujson.Value) = (p.textAt("name").orElse(p.textAt("$ref")), p.textAt("in"))
    own.foldLeft(shared) { (acc, p) =>
      acc.indexWhere(key(_) == key(p)) match
        case -1 => acc :+ p
        case i  => acc.updated(i, p)
    }

  private def param(swagger: Boolean, p: ujson.Value): Option[Param] =
    if unresolved(p) then Some(Param(p.textAt("$ref").getOrElse("?"), "unresolved", false, Schema(p), None, None, None))
    else
      for
        name <- p.textAt("name")
        in <- p.textAt("in")
      yield
        val schema =
          p.at("schema")
            .orElse(media(p).flatMap(_._2.at("schema")))
            .map(Schema(_))
            .getOrElse(if swagger then Schema(ujson.Obj.from(p.entries.filter(e => ParamSchemaKeys(e._1))))
            else Schema.any)
        Param(
          name = name,
          in = in,
          required = in == "path" || p.flag("required"),
          schema = schema,
          description = text(p, "description"),
          default = p.at("default").orElse(schema.json.at("default")),
          example = p
            .at("example")
            .orElse(firstExample(p.at("examples")))
            .orElse(p.at("x-example"))
            .orElse(schema.json.at("example"))
            .orElse(schema.json.arrAt("examples").headOption),
          arrayStyle = arrayStyle(swagger, p, in, schema)
        )

  /** How query parameter `p` is sent if `schema` is an array: by the 3.x `style` (default `form`) and `explode`
    * (default true for `form`), or the 2.0 `collectionFormat` (default `csv`). `None` for other parameters, and for a
    * 3.x one with `content` instead of a `schema`, whose value is sent as it is.
    */
  private def arrayStyle(swagger: Boolean, p: ujson.Value, in: String, schema: Schema): Option[ArrayStyle] =
    if in != "query" || !Schema.typeNames(schema.json).contains("array") || (!swagger && p.at("schema").isEmpty) then
      None
    else if swagger then
      Some(p.textAt("collectionFormat") match
        case Some("multi") => ArrayStyle.Repeat
        case Some("ssv")   => ArrayStyle.Joined("%20")
        case Some("tsv")   => ArrayStyle.Joined("%09")
        case Some("pipes") => ArrayStyle.Joined("%7C")
        case _             => ArrayStyle.Joined(","))
    else
      val style = p.textAt("style").getOrElse("form")
      Some(
        if p.boolAt("explode").getOrElse(style == "form") then ArrayStyle.Repeat
        else
          style match
            case "spaceDelimited" => ArrayStyle.Joined("%20")
            case "pipeDelimited"  => ArrayStyle.Joined("%7C")
            case _                => ArrayStyle.Joined(",")
      )

  /** The `consumes` of a 2.0 operation, else of the document. */
  private def swaggerConsumes(doc: ujson.Value, op: ujson.Obj): Vector[String] =
    (if op.at("consumes").isDefined then op.arrAt("consumes") else doc.arrAt("consumes")).flatMap(_.strOpt)

  private def swaggerBody(doc: ujson.Value, op: ujson.Obj, p: ujson.Value): RequestBody =
    RequestBody(
      contentType = preferred(swaggerConsumes(doc, op)).getOrElse("application/json"),
      schema = p.at("schema").fold(Schema.any)(Schema(_)),
      required = p.flag("required"),
      description = text(p, "description"),
      example = p.at("x-example")
    )

  /** The form that sends the formData `params` of a 2.0 operation: URL-encoded unless only `multipart/form-data` is
    * consumed; required if any of them is.
    */
  private def formBody(doc: ujson.Value, op: ujson.Obj, params: Vector[Param]): Option[RequestBody] =
    val fields = params.filter(_.in == "formData")
    Option.when(fields.nonEmpty):
      val consumes = swaggerConsumes(doc, op).map(_.toLowerCase)
      val multipart = "multipart/form-data"
      RequestBody(
        contentType =
          if consumes.contains(multipart) && !consumes.contains(RequestBody.FormUrlEncoded) then multipart
          else RequestBody.FormUrlEncoded,
        schema = Schema(
          ujson.Obj.from(
            Vector(
              "type" -> ujson.Str("object"),
              "properties" -> ujson.Obj.from(fields.map(p => p.name -> p.schema.json))
            )
              ++ Option.when(fields.exists(_.required))(
                "required" -> ujson.Arr.from(fields.filter(_.required).map(p => ujson.Str(p.name)))
              )
          )
        ),
        required = fields.exists(_.required),
        description = None,
        example = None
      )

  private def openApiBody(rb: ujson.Value): Option[RequestBody] =
    if unresolved(rb) then Some(RequestBody("application/json", Schema(rb), false, None, None))
    else
      media(rb).map { (contentType, m) =>
        RequestBody(
          contentType = contentType,
          schema = m.at("schema").fold(Schema.any)(Schema(_)),
          required = rb.flag("required"),
          description = text(rb, "description"),
          example = m.at("example").orElse(firstExample(m.at("examples")))
        )
      }

  private def responses(swagger: Boolean, op: ujson.Obj): Vector[ApiResponse] =
    op.objAt("responses").fold(Vector.empty)(_.entries).filterNot(_._1.startsWith("x-")).map { (status, r) =>
      val schema =
        if unresolved(r) then Some(Schema(r))
        else if swagger then r.at("schema").map(Schema(_))
        else media(r).flatMap(_._2.at("schema")).map(Schema(_))
      ApiResponse(status, r.textAt("description").fold("")(_.stripTrailing), schema)
    }

  /** The preferred entry of a 3.x `content` map: `application/json`, else any JSON type, else the first. */
  private def media(holder: ujson.Value): Option[(String, ujson.Value)] =
    val content = holder.objAt("content").fold(Vector.empty)(_.entries)
    preferred(content.map(_._1)).flatMap(ct => content.find(_._1 == ct))

  private def preferred(contentTypes: Vector[String]): Option[String] =
    contentTypes
      .find(_ == "application/json")
      .orElse(contentTypes.find(_.toLowerCase.contains("json")))
      .orElse(contentTypes.headOption)

  /** The first value of a 3.1 `examples` array or of a 3.x map of Example Objects. */
  private def firstExample(examples: Option[ujson.Value]): Option[ujson.Value] = examples match
    case Some(a: ujson.Arr) => a.value.headOption
    case Some(o: ujson.Obj) => o.value.valuesIterator.flatMap(_.at("value")).nextOption()
    case _                  => None

  private def unresolved(v: ujson.Value): Boolean = v.flag(Refs.UnresolvedKey) || v.flag(Refs.CyclicKey)

  private def text(v: ujson.Value, key: String): Option[String] = v.textAt(key).map(_.stripTrailing).filter(_.nonEmpty)

  private def servers(doc: ujson.Value, version: SpecVersion, source: Option[String]): Vector[String] =
    if version == SpecVersion.Swagger2 then swaggerServers(doc, source)
    else
      val listed = doc.arrAt("servers").flatMap(s => s.textAt("url").map(substitute(_, s.at("variables"))))
      (if listed.isEmpty then Vector("/") else listed).map(Urls.resolve(_, source)).distinct

  /** `host` + `basePath` for each of `schemes`; a missing host or scheme is taken from the source URL. */
  private def swaggerServers(doc: ujson.Value, source: Option[String]): Vector[String] =
    val src = source.flatMap(Urls.parse)
    val basePath = doc.textAt("basePath").filter(_.nonEmpty).fold("")(p => if p.startsWith("/") then p else "/" + p)
    val schemes = doc.arrAt("schemes").flatMap(_.strOpt) match
      case Vector() => Vector(src.fold("http")(_.scheme))
      case listed   => listed
    doc.textAt("host").orElse(src.map(_.authority)) match
      case Some(host) => schemes.map(s => Urls.trimSlash(s"$s://$host$basePath")).distinct
      case None       => Vector(Urls.trimSlash(basePath))

  /** Replaces each `{name}` in a 3.x server URL by the variable's default. */
  private def substitute(url: String, variables: Option[ujson.Value]): String =
    variables.fold(Vector.empty)(_.entries).foldLeft(url) { case (acc, (name, v)) =>
      v.textAt("default").fold(acc)(d => acc.replace(s"{$name}", d))
    }
