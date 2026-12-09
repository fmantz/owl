// Created by Claude Code
// Checked by Florian Mantz
package owl.rest

import owl.net.Ipv4
import owl.rest.openapi.Urls

/** What the REST feature looks for specs on: a host, or the URL of one spec. */
enum Target:
  /** A host name (lower case) or an IP address, IPv6 without brackets. Without a port, discovery tries several. */
  case Host(host: String, port: Option[Int])

  /** The full `http://` or `https://` URL of a spec document. */
  case SpecUrl(url: String)

  /** The target as it is typed: `localhost`, `api.local:8080`, `[::1]:8080` or the URL. */
  def show: String = this match
    case Host(host, port) => Target.authority(host, port)
    case SpecUrl(url)     => url

object Target:
  /** Discovery on this machine. */
  val default: Target = Host("localhost", None)

  /** Parses what the user typed: a host or IP address with an optional port (`localhost`, `10.0.0.5`, `api.local:8080`,
    * `[::1]:8080`, also a bare `::1`), or a full `http(s)://` URL, which becomes a [[SpecUrl]].
    */
  def parse(s: String): Either[String, Target] =
    val text = s.trim
    val lower = text.toLowerCase
    if text.isEmpty then Left("Enter a host, host:port or spec URL")
    else if lower.startsWith("http://") || lower.startsWith("https://") then specUrl(text)
    else if text.contains("://") then Left("Only http:// and https:// URLs are supported")
    else if text.exists(c => c == '/' || c == '?' || c == '#') then Left("A spec URL starts with http:// or https://")
    else hostPort(text)

  /** `host` with an optional `:port`, an IPv6 address in brackets: `localhost`, `[::1]:8080`. */
  def authority(host: String, port: Option[Int]): String =
    val h = if host.contains(':') then s"[$host]" else host
    port.fold(h)(p => s"$h:$p")

  /** True for `localhost` and the loopback addresses `127.0.0.0/8` and `::1`. */
  def isLoopback(host: String): Boolean =
    val h = host.toLowerCase.stripSuffix(".")
    h == "localhost" || h == "::1" || Ipv4.parse(h).exists(_.isLoopback)

  /** The host and port of an absolute `http(s)://` URL, the port defaulting to 80 or 443. */
  private[rest] def origin(url: String): Option[(String, Int)] =
    for
      parts <- Urls.parse(url)
      found <- hostPort(parts.authority).toOption.collect { case h: Host => h }
      port <- found.port.orElse(defaultPort(parts.scheme))
    yield (found.host, port)

  private def defaultPort(scheme: String): Option[Int] = scheme.toLowerCase match
    case "http"  => Some(80)
    case "https" => Some(443)
    case _       => None

  private def specUrl(text: String): Either[String, Target] =
    if text.exists(c => c.isWhitespace || c.isControl) then Left("A URL must not contain spaces")
    else
      Urls.parse(text) match
        case None        => Left(s"\"$text\" has no host")
        case Some(parts) =>
          val url = parts.scheme.toLowerCase + text.drop(parts.scheme.length)
          if parts.authority.contains('@') then Left("A URL with a user name is not supported")
          else hostPort(parts.authority).map(_ => SpecUrl(url))

  private def hostPort(text: String): Either[String, Target] =
    if text.startsWith("[") then
      text.indexOf(']') match
        case -1    => Left("Missing ] after the IPv6 address")
        case close =>
          val rest = text.drop(close + 1)
          for
            ip <- ipv6(text.substring(1, close))
            p <-
              if rest.isEmpty then Right(None)
              else if rest.startsWith(":") then port(rest.drop(1)).map(Some(_))
              else Left(s"Unexpected \"$rest\" after the IPv6 address")
          yield Host(ip, p)
    else if text.count(_ == ':') > 1 then ipv6(text).map(Host(_, None))
    else
      val (h, p) = text.indexOf(':') match
        case -1 => (text, None)
        case i  => (text.take(i), Some(text.drop(i + 1)))
      for
        name <- hostName(h)
        num <- p.fold(Right(None))(port(_).map(Some(_)))
      yield Host(name, num)

  private def port(s: String): Either[String, Int] =
    Option
      .when(s.nonEmpty && s.length <= 5 && s.forall(c => c >= '0' && c <= '9'))(s.toInt)
      .filter(n => n >= 1 && n <= 65535)
      .toRight(s"\"$s\" is not a port (1–65535)")

  /** A DNS name of letters, digits, `-` and `.`, lower-cased; a name of digits and dots must be an IPv4 address. */
  private def hostName(s: String): Either[String, String] =
    val name = s.stripSuffix(".").toLowerCase
    val labels = name.split("\\.", -1).toVector
    def validLabel(l: String) =
      l.nonEmpty && l.length <= 63 && !l.startsWith("-") && !l.endsWith("-") &&
        l.forall(c => (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-')
    if name.isEmpty then Left("The host is empty")
    else if name.forall(c => (c >= '0' && c <= '9') || c == '.') then Ipv4.parse(name).map(_.format)
    else if name.length > 253 || !labels.forall(validLabel) then Left(s"\"$s\" is not a valid host name")
    else Right(name)

  /** An IPv6 address of up to eight groups of 1–4 hex digits with at most one `::`, the last two groups optionally as
    * an IPv4 address; lower-cased.
    */
  private def ipv6(s: String): Either[String, String] =
    val addr = s.toLowerCase
    // the number of groups in `part`, which ends the address if `isEnd`
    def groups(part: String, isEnd: Boolean): Option[Int] =
      if part.isEmpty then Some(0)
      else
        val gs = part.split(":", -1).toVector
        val (init, last) = (gs.init, gs.last)
        val lastCount =
          if isEnd && last.contains('.') then Option.when(Ipv4.parse(last).isRight)(2)
          else Option.when(hexGroup(last))(1)
        lastCount.filter(_ => init.forall(hexGroup)).map(_ + init.size)
    val halves = addr.split("::", -1).toVector
    val valid = addr.contains(':') && (halves match
      case Vector(all)        => groups(all, isEnd = true).contains(8)
      case Vector(head, tail) => groups(head, isEnd = false).zip(groups(tail, isEnd = true)).exists(_ + _ <= 7)
      case _                  => false)
    Either.cond(valid, addr, s"\"$s\" is not a valid IPv6 address")

  private def hexGroup(g: String): Boolean =
    g.nonEmpty && g.length <= 4 && g.forall(c => (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))
