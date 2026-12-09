// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.rest.openapi.{ApiSpec, Endpoint, Examples, JsonText, Param, RequestBody}
import owl.ui.{Role, Span}
import owl.ui.widgets.{ListCursor, TextArea, TextInput}

/** A row of the request editor. The index of a path or query parameter or a header is its place in its list. */
enum EditorField:
  case BaseUrl
  case Path(index: Int)
  case Query(index: Int)
  case Header(index: Int)
  case Unresolved(index: Int)
  case AuthType, AuthToken, AuthUser, AuthPassword
  case Body

/** How a request authenticates, without the values; see [[RequestEditor.auth]]. */
enum AuthKind(val label: String):
  case NoAuth extends AuthKind("None")
  case Bearer extends AuthKind("Bearer token")
  case Basic extends AuthKind("Basic")

  /** The next kind, after the last the first again: none, Bearer, Basic. */
  def next: AuthKind = AuthKind.fromOrdinal((ordinal + 1) % AuthKind.values.length)

/** A named value of the editor: a path or query parameter or a header; a `required` one is marked `*`. */
final case class NamedValue(name: String, value: String, required: Boolean = false)

/** What the editor edits in place: a one-line `field` in `input`, or the body in `area`. */
enum Editing:
  case Field(field: EditorField, input: TextInput)
  case Body(area: TextArea)

/** The request editor of one endpoint, kept in memory only: the base URL, the path and query parameters, the headers,
  * the `$ref`s that could not be resolved, the auth (the values of every kind are kept while `[t]` cycles through them)
  * and the body, which is `None` for an endpoint that takes none. `cursor` is on the selected row of [[fields]];
  * `editing` is the row edited in place, and `response` the pane with the result of the last send.
  */
final case class RequestEditor(
    endpoint: Endpoint,
    baseUrl: String,
    path: Vector[NamedValue] = Vector.empty,
    query: Vector[NamedValue] = Vector.empty,
    headers: Vector[NamedValue] = Vector.empty,
    unresolved: Vector[String] = Vector.empty,
    body: Option[String] = None,
    authKind: AuthKind = AuthKind.NoAuth,
    token: String = "",
    user: String = "",
    password: String = "",
    cursor: ListCursor = ListCursor(),
    editing: Option[Editing] = None,
    response: ResponsePane = ResponsePane()
):
  import EditorField.*

  /** The rows in order: the base URL, the path parameters, the query parameters, the headers, the unresolved `$ref`s,
    * the auth kind and its values, and the body if the endpoint takes one.
    */
  def fields: Vector[EditorField] =
    val auth = authKind match
      case AuthKind.NoAuth => Vector(AuthType)
      case AuthKind.Bearer => Vector(AuthType, AuthToken)
      case AuthKind.Basic  => Vector(AuthType, AuthUser, AuthPassword)
    Vector(BaseUrl) ++ path.indices.map(Path(_)) ++ query.indices.map(Query(_)) ++ headers.indices.map(Header(_)) ++
      unresolved.indices.map(Unresolved(_)) ++ auth ++ body.map(_ => Body)

  /** The row under the cursor. */
  def selected: Option[EditorField] = fields.lift(cursor.selected)

  /** The cursor on row `f`, if there is one; the caller fits the view. */
  def select(f: EditorField): RequestEditor = fields.indexOf(f) match
    case -1 => this
    case i  => copy(cursor = cursor.copy(selected = i))

  def auth: Auth = authKind match
    case AuthKind.NoAuth => Auth.None
    case AuthKind.Bearer => Auth.Bearer(token)
    case AuthKind.Basic  => Auth.Basic(user, password)

  /** The values to build the request from; headers without a value are left out. */
  def values: RequestValues = RequestValues(
    pathParams = path.map(p => p.name -> p.value).toMap,
    queryParams = query.map(p => p.name -> p.value),
    headers = headers.filter(_.value.trim.nonEmpty).map(h => h.name -> h.value),
    body = body,
    auth = auth
  )

  /** The request to send, or why there is none; see [[RequestBuilder.build]]. */
  def request: Either[String, HttpRequest] = RequestBuilder.build(baseUrl, endpoint, values)

  /** The text of row `f`, e.g. as a text input starts with it; empty for the auth kind, the body and an unresolved
    * `$ref`.
    */
  def text(f: EditorField): String = f match
    case BaseUrl                         => baseUrl
    case Path(i)                         => path.lift(i).fold("")(_.value)
    case Query(i)                        => query.lift(i).fold("")(_.value)
    case Header(i)                       => headers.lift(i).fold("")(_.value)
    case AuthToken                       => token
    case AuthUser                        => user
    case AuthPassword                    => password
    case AuthType | Body | Unresolved(_) => ""

  /** `value` as the text of the one-line row `f`. */
  def withText(f: EditorField, value: String): RequestEditor = f match
    case BaseUrl                          => copy(baseUrl = value)
    case Path(i) if path.isDefinedAt(i)   => copy(path = path.updated(i, path(i).copy(value = value)))
    case Query(i) if query.isDefinedAt(i) => copy(query = query.updated(i, query(i).copy(value = value)))
    case AuthToken                        => copy(token = value)
    case AuthUser                         => copy(user = value)
    case AuthPassword                     => copy(password = value)
    case _                                => this

  /** True for a required row: a path parameter, a required query parameter, header or body. */
  def required(f: EditorField): Boolean = f match
    case Path(i)   => path.lift(i).exists(_.required)
    case Query(i)  => query.lift(i).exists(_.required)
    case Header(i) => headers.lift(i).exists(_.required)
    case Body      => endpoint.body.exists(_.required)
    case _         => false

  /** The label of row `f`, e.g. `Base URL`, `Path petId *`, `Query limit`, `Header api_key`, `Auth`, `Token`. */
  def label(f: EditorField): String =
    val text = f match
      case BaseUrl       => "Base URL"
      case Path(i)       => "Path " + path.lift(i).fold("")(_.name)
      case Query(i)      => "Query " + query.lift(i).fold("")(_.name)
      case Header(i)     => "Header " + headers.lift(i).fold("")(_.name)
      case Unresolved(_) => "Unresolved"
      case AuthType      => "Auth"
      case AuthToken     => "  Token"
      case AuthUser      => "  User"
      case AuthPassword  => "  Password"
      case Body          => "Body"
    if required(f) then text + " *" else text

  /** The value of row `f` as the list shows it: the text, the password as `•`s, the auth kind, the body on one line, an
    * unresolved `$ref` in [[Role.StatusWarn]]; `(required)` or, for the body, `(empty)` in [[Role.Disabled]] where
    * nothing is filled in, but `unresolved: <ref>` in [[Role.StatusWarn]] for a body the spec has only as such a
    * `$ref`.
    */
  def display(f: EditorField): Span =
    def missing = if required(f) then Span("(required)", Role.Disabled) else Span("")
    f match
      case AuthType      => Span(authKind.label)
      case Unresolved(i) => Span(unresolved.lift(i).getOrElse(""), Role.StatusWarn)
      case AuthPassword  => if password.isEmpty then missing else Span("•" * password.length)
      case Body          =>
        body.map(RestView.oneLine(_, RequestEditor.MaxShownBody)).filter(_.nonEmpty) match
          case Some(b) => Span(b)
          case None    =>
            endpoint.body.flatMap(_.schema.unresolvedRef) match
              case Some(ref) => Span(s"unresolved: $ref", Role.StatusWarn)
              case None      => if required(f) then missing else Span("(empty)", Role.Disabled)
      case _ => if text(f).isEmpty then missing else Span(text(f))

  /** The next auth kind. The cursor stays on its row, or goes to the auth row if its row went away. */
  def cycleAuth: RequestEditor =
    val next = copy(authKind = authKind.next)
    selected.filter(next.fields.contains).fold(next.select(AuthType))(next.select)

  /** A new header after the others, selected. */
  def addHeader(name: String, value: String): RequestEditor =
    copy(headers = headers :+ NamedValue(name.trim, value)).select(Header(headers.size))

  /** Header `i` renamed to `name` with `value`; it stays required only under its old name. */
  def setHeader(i: Int, name: String, value: String): RequestEditor =
    if !headers.isDefinedAt(i) then this
    else
      val old = headers(i)
      val n = name.trim
      copy(headers = headers.updated(i, NamedValue(n, value, old.required && n.equalsIgnoreCase(old.name))))

  /** Header `i` removed; the cursor stays at its place, on the row that follows. */
  def removeHeader(i: Int): RequestEditor =
    if !headers.isDefinedAt(i) then this
    else
      val next = copy(headers = headers.patch(i, Nil, 1))
      next.copy(cursor = next.cursor.clamp(next.fields.size))

object RequestEditor:
  /** The methods that get a body row even when the spec declares no body. */
  val BodyMethods: Set[String] = Set("POST", "PUT", "PATCH")

  /** The chars of the body that its row shows at most, far more than any terminal is wide. */
  private val MaxShownBody = 1024

  private val Placeholder = "\\{([^{}]+)\\}".r

  /** The editor of `e` from `spec`, prefilled:
    *   - the base URL is the first server of the spec;
    *   - each `{name}` of the path is a required path parameter, the query parameters follow the spec, and the header
    *     parameters are headers (but not those of [[RequestBuilder.IgnoredHeaderParams]]); each starts with
    *     [[prefill]];
    *   - the body is [[bodyText]];
    *   - the unresolved rows are the `$ref`s of the parameters that could not be resolved, and that of the body if it
    *     gets no row.
    */
  def of(spec: ApiSpec, e: Endpoint): RequestEditor =
    def declared(in: String) = e.params.filter(_.in == in)
    val path = Placeholder
      .findAllMatchIn(e.path)
      .map(_.group(1))
      .toVector
      .distinct
      .map: name =>
        NamedValue(name, declared("path").find(_.name == name).fold("")(prefill), required = true)
    val headers = declared("header").filterNot(p => RequestBuilder.IgnoredHeaderParams(p.name.toLowerCase))
    val body = bodyText(e)
    RequestEditor(
      endpoint = e,
      baseUrl = spec.servers.headOption.getOrElse(""),
      path = path,
      query = declared("query").map(p => NamedValue(p.name, prefill(p), p.required)),
      headers = headers.map(p => NamedValue(p.name, prefill(p), p.required)),
      unresolved =
        declared("unresolved").map(_.name) ++ e.body.filter(_ => body.isEmpty).flatMap(_.schema.unresolvedRef),
      body = body
    )

  /** The start value of `p`: its default, its example, or a value its schema states ([[Examples.declared]]), as
    * [[text]]; empty without any.
    */
  def prefill(p: Param): String = p.default.orElse(p.example).orElse(Examples.declared(p.schema)).fold("")(text)

  /** A JSON value as a parameter value: strings without quotes, whole numbers without `.0`, arrays comma-separated,
    * `null` as nothing, objects as JSON; cut at [[JsonText.MaxChars]] like [[JsonText.write]].
    */
  def text(v: ujson.Value): String = JsonText.bounded(): out =>
    def put(v: ujson.Value): Unit = v match
      case ujson.Str(s)                                    => out.write(s)
      case ujson.Num(d) if d.isWhole && math.abs(d) < 1e15 => out.write(d.toLong.toString)
      case ujson.Null                                      => ()
      case a: ujson.Arr                                    =>
        a.value.iterator.zipWithIndex.foreach { (item, i) =>
          if i > 0 then out.write(',')
          put(item)
        }
      case other => ujson.writeTo(other, out)
    put(v)

  /** The start body of `e`: the example of its body as it is if it is a string, else pretty-printed with an indent of 2
    * and cut at [[JsonText.MaxChars]]; without one, for a JSON body, a skeleton of the schema ([[Examples.forSchema]]),
    * and for a URL-encoded form, its formData parameters, each with its URL-encoded [[prefill]] (`name=&status=`).
    * Empty for other media types, and for the methods of [[BodyMethods]] without a body in the spec; `None` for every
    * other endpoint without one, and for the methods of [[RequestBuilder.NoBodyMethods]], which can't send one.
    */
  def bodyText(e: Endpoint): Option[String] = e.body match
    case _ if RequestBuilder.NoBodyMethods(e.method)                                 => None
    case Some(b) if b.example.isEmpty && b.contentType == RequestBody.FormUrlEncoded =>
      Some(
        e.params
          .filter(_.in == "formData")
          .map(p => s"${RequestBuilder.encode(p.name)}=${RequestBuilder.encode(prefill(p))}")
          .mkString("&")
      )
    case Some(b) =>
      val value = b.example.orElse(Option.when(ResponseView.isJson(b.contentType))(Examples.forSchema(b.schema)))
      Some(value match
        case Some(ujson.Str(s))      => s
        case Some(ujson.Null) | None => ""
        case Some(v)                 => JsonText.write(v, indent = 2))
    case None => Option.when(BodyMethods(e.method))("")
