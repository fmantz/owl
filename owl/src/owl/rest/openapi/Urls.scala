// Created by Claude Code
// Checked by Florian Mantz
package owl.rest.openapi

/** Minimal URL handling for spec servers: no percent-decoding, no normalisation beyond trailing slashes. */
private[rest] object Urls:
  /** The pieces of an absolute URL needed to resolve relative ones; `dir` starts and ends with `/`. */
  final case class Parts(scheme: String, authority: String, dir: String):
    def origin: String = s"$scheme://$authority"

  /** Splits an absolute URL such as `http://localhost:8080/docs/openapi.json`. */
  def parse(url: String): Option[Parts] =
    val sep = url.indexOf("://")
    if sep <= 0 then None
    else
      val rest = url.drop(sep + 3)
      val end = rest.indexWhere(c => c == '/' || c == '?' || c == '#') match
        case -1 => rest.length
        case n  => n
      val path = rest.drop(end).takeWhile(c => c != '?' && c != '#')
      val dir = path.take(path.lastIndexOf('/') + 1)
      Option.when(end > 0)(Parts(url.take(sep), rest.take(end), if dir.isEmpty then "/" else dir))

  /** `url` made absolute against `source` (`/api` against `http://h:8080/openapi.json` gives `http://h:8080/api`),
    * without a trailing `/`. Without a usable source a relative URL stays relative.
    */
  def resolve(url: String, source: Option[String]): String =
    val u = url.trim
    val absolute =
      if u.contains("://") then u
      else
        source.flatMap(parse) match
          case None                          => u
          case Some(p) if u.startsWith("//") => s"${p.scheme}:$u"
          case Some(p) if u.startsWith("/")  => p.origin + u
          case Some(p)                       => p.origin + p.dir + (if u == "." then "" else u.stripPrefix("./"))
    trimSlash(absolute)

  /** Drops trailing slashes, but keeps a lone `/` (and turns an empty URL into it). */
  def trimSlash(url: String): String =
    var end = url.length
    while end > 0 && url.charAt(end - 1) == '/' do end -= 1
    if end == 0 then "/" else url.take(end)
