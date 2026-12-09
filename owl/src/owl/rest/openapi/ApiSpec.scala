// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

/** The spec dialects owl reads. */
enum SpecVersion:
  case Swagger2, OpenApi30, OpenApi31

  /** E.g. `OpenAPI 3.0`. */
  def label: String = this match
    case Swagger2  => "Swagger 2.0"
    case OpenApi30 => "OpenAPI 3.0"
    case OpenApi31 => "OpenAPI 3.1"

/** A parsed spec, reduced to what the REST client shows and sends.
  *
  * @param servers
  *   absolute base URLs where the source URL allowed resolving them, without a trailing `/`
  * @param endpoints
  *   in document order of the paths, then get, put, post, delete, options, head, patch, trace
  */
final case class ApiSpec(
    specVersion: SpecVersion,
    title: String,
    version: String,
    description: Option[String],
    servers: Vector[String],
    endpoints: Vector[Endpoint],
    sourceUrl: Option[String]
)

/** One operation. `method` is upper case (`GET`); `params` include the path-level ones. */
final case class Endpoint(
    method: String,
    path: String,
    tags: Vector[String],
    summary: Option[String],
    description: Option[String],
    operationId: Option[String],
    params: Vector[Param],
    body: Option[RequestBody],
    responses: Vector[ApiResponse]
):
  /** A 64-bit hash of all of the endpoint, to tell cheaply whether it changed between two parses of a spec. Its schemas
    * share one value between all uses of a ref ([[Refs.resolve]]), so `==` walks every use, which can take exponential
    * time; this hashes each shared value once. [[OpenApiParser]] computes it, so it is not computed on the UI thread.
    */
  def fingerprint: Long = if fingerprintKnown then fingerprintValue else fingerprintWith(Json.Fingerprint())

  /** [[fingerprint]], hashed with `memo` unless known already. [[OpenApiParser]] passes one memo for all the endpoints
    * of a spec: they share most of their schemas, which are then hashed once per spec, not once per endpoint.
    */
  private[openapi] def fingerprintWith(memo: Json.Fingerprint): Long = synchronized {
    if !fingerprintKnown then
      fingerprintValue = memo.of(this)
      fingerprintKnown = true
    fingerprintValue
  }

  @volatile private var fingerprintKnown = false
  private var fingerprintValue = 0L

/** A path, query, header, cookie or (Swagger 2.0) formData parameter.
  *
  * An external `$ref` parameter is kept with its ref as `name`, `in` = `unresolved` and an unresolved schema.
  * `arrayStyle` is how a query parameter of type array is sent; `None` for any other parameter.
  */
final case class Param(
    name: String,
    in: String,
    required: Boolean,
    schema: Schema,
    description: Option[String],
    default: Option[ujson.Value],
    example: Option[ujson.Value],
    arrayStyle: Option[ArrayStyle] = None
)

/** How the items of an array query parameter are sent: [[Repeat]] as `name=a&name=b`, [[Joined]] once with the encoded
  * items joined by `separator` as it stands in the URL, e.g. `name=a,b`.
  */
enum ArrayStyle:
  case Repeat
  case Joined(separator: String)

/** The request body in its preferred media type (`application/json` when offered). The body of a Swagger 2.0 operation
  * with formData parameters is a form ([[RequestBody.FormUrlEncoded]] unless it only consumes `multipart/form-data`)
  * whose schema is an object of those parameters.
  */
final case class RequestBody(
    contentType: String,
    schema: Schema,
    required: Boolean,
    description: Option[String],
    example: Option[ujson.Value]
)

object RequestBody:
  val FormUrlEncoded = "application/x-www-form-urlencoded"

/** One response; `status` is the key as written: `200`, `4XX` or `default`. */
final case class ApiResponse(status: String, description: String, schema: Option[Schema])
