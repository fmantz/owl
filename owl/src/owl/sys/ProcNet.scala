// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import owl.net.{Ipv4, Services}

import scala.collection.mutable

/** The byte counters of one network interface since it came up, from `/proc/net/dev`. */
final case class IfCounters(name: String, rxBytes: Long, txBytes: Long)

/** The socket tables of `/proc/net`. */
enum Proto:
  case Tcp, Tcp6, Udp, Udp6

  /** The file name of the table, e.g. `tcp6`. */
  def table: String = toString.toLowerCase

  /** The name shown in the UI, e.g. `TCP6`. */
  def label: String = toString.toUpperCase

  def isUdp: Boolean = this == Udp || this == Udp6

  def isV6: Boolean = this == Tcp6 || this == Udp6

/** A socket address: the IP in its usual text form (`127.0.0.1`, `::1`, `::ffff:10.0.0.1`) and the port, 0 for none.
  */
final case class SockAddr(ip: String, port: Int):
  def isV6: Boolean = ip.contains(':')

  /** True for the any-address `0.0.0.0` or `::`. */
  def isWildcard: Boolean = ip == "0.0.0.0" || ip == "::"

  /** True for `127.0.0.0/8`, `::1` and IPv4-mapped `::ffff:127.x.x.x`. */
  def isLoopback: Boolean = ip.startsWith("127.") || ip == "::1" || ip.startsWith("::ffff:127.")

  /** `ip:port` with an IPv6 address in brackets and port 0 as `*`, e.g. `127.0.0.1:8080` or `[::]:*`. */
  def format: String =
    val host = if isV6 then s"[$ip]" else ip
    val p = if port == 0 then "*" else port.toString
    s"$host:$p"

  override def toString: String = format

/** A socket of one of the [[Proto]] tables. `state` is a name such as `LISTEN`, `ESTABLISHED`, `UNCONN` or `ESTAB`. */
final case class Conn(proto: Proto, local: SockAddr, remote: SockAddr, state: String):
  /** The service of the remote port if [[Services]] knows it, else that of the local port: a connection to port 443 is
    * `https`, and so is a socket listening on 443.
    */
  def service: Option[String] =
    def known(port: Int) = if port == 0 then None else Services.name(port, proto.isUdp)
    known(remote.port).orElse(known(local.port))

  /** True for a server waiting for peers: a TCP socket in LISTEN or an unconnected UDP socket. */
  def isListening: Boolean = state == "LISTEN" || state == "UNCONN"

/** Parsers of the `/proc/net` tables and helpers they share. */
object ProcNet:
  private val TcpStates = Vector(
    "ESTABLISHED",
    "SYN_SENT",
    "SYN_RECV",
    "FIN_WAIT1",
    "FIN_WAIT2",
    "TIME_WAIT",
    "CLOSE",
    "CLOSE_WAIT",
    "LAST_ACK",
    "LISTEN",
    "CLOSING"
  )

  /** The whitespace-separated fields of every line after the header, skipping blank lines. */
  def rows(text: String): Vector[Vector[String]] =
    text.linesIterator.drop(1).map(fields).filter(_.nonEmpty).toVector

  /** The fields of `line` between runs of whitespace, scanned by hand as the socket tables can have many lines. */
  def fields(line: String): Vector[String] =
    val out = Vector.newBuilder[String]
    var i = 0
    while i < line.length do
      while i < line.length && line.charAt(i).isWhitespace do i += 1
      val start = i
      while i < line.length && !line.charAt(i).isWhitespace do i += 1
      if i > start then out += line.substring(start, i)
    out.result()

  /** A hex number of 1 to 8 digits as 32 bits, e.g. `0003` is 3 and `FFFFFFFF` is -1; an optional `0x` is skipped. */
  def hex32(s: String): Option[Int] =
    hexFrom(s, if s.startsWith("0x") || s.startsWith("0X") then 2 else 0)

  /** An IPv4 address as the kernel writes it, 8 hex digits, first octet last: `0101A8C0` is 192.168.1.1. */
  def ipv4(hex: String): Option[Ipv4] =
    if hex.length != 8 then None else hex32(hex).map(n => Ipv4(Integer.reverseBytes(n)))

  /** An IPv6 address as the kernel writes it, 32 hex digits as four 32-bit words each in little-endian byte order, in
    * its compressed text form (RFC 5952): `00000000000000000000000001000000` is `::1`. IPv4-mapped addresses come out
    * as `::ffff:a.b.c.d`. Scanned in a plain loop, as a busy host can have many different remote addresses.
    */
  def ipv6(hex: String): Option[String] =
    if hex.length != 32 then None
    else
      val groups = new Array[Int](8)
      var word = 0
      var valid = true
      var i = 0
      while valid && i < 32 do
        val d = hexDigit(hex.charAt(i))
        valid = d >= 0
        word = word << 4 | d
        i += 1
        if i % 8 == 0 then
          val w = Integer.reverseBytes(word)
          groups(i / 4 - 2) = w >>> 16
          groups(i / 4 - 1) = w & 0xffff
      Option.when(valid)(formatIpv6(groups))

  /** The interfaces of `/proc/net/dev` in table order with their byte counters. The two header lines and malformed
    * lines are skipped; a counter may follow the colon without a space, as older kernels write it.
    */
  def parseDev(text: String): Vector[IfCounters] =
    text.linesIterator.flatMap { line =>
      val colon = line.indexOf(':')
      val name = if colon < 0 then "" else line.substring(0, colon).trim
      val fields = line.substring(colon + 1).trim.split("\\s+")
      if name.isEmpty || name.exists(_.isWhitespace) || fields.length < 16 then None
      else
        for
          rx <- fields(0).toLongOption
          tx <- fields(8).toLongOption
          if rx >= 0 && tx >= 0
        yield IfCounters(name, rx, tx)
    }.toVector

  /** The sockets of the table of `proto` (the text of e.g. `/proc/net/tcp6`) in table order. Addresses must have the
    * length of the protocol's family; the header and malformed lines are skipped. A state code without a name keeps its
    * two hex digits. Each address is converted once and its text shared by all its sockets, as most sockets of a table
    * repeat a few addresses.
    */
  def parseSockets(text: String, proto: Proto): Vector[Conn] =
    val out = Vector.newBuilder[Conn]
    val ips = mutable.HashMap.empty[String, String]
    val lines = text.linesIterator
    if lines.hasNext then lines.next()
    for line <- lines do socket(line, proto, ips).foreach(out += _)
    out.result()

  /** The ports of the TCP sockets in LISTEN on a wildcard or loopback address, from the texts of `/proc/net/tcp` and
    * `/proc/net/tcp6`: the servers reachable on localhost, deduplicated and ascending.
    */
  def listeningTcpPorts(tcp: String, tcp6: String): Vector[Int] =
    (parseSockets(tcp, Proto.Tcp) ++ parseSockets(tcp6, Proto.Tcp6))
      .filter(c => c.state == "LISTEN" && (c.local.isWildcard || c.local.isLoopback))
      .map(_.local.port)
      .distinct
      .sorted

  /** The name of a socket state code: the TCP states, and for UDP `UNCONN` (7) and `ESTAB` (1). */
  private def stateName(code: Int, proto: Proto): Option[String] =
    if proto.isUdp then
      code match
        case 0x01 => Some("ESTAB")
        case 0x07 => Some("UNCONN")
        case _    => None
    else TcpStates.lift(code - 1)

  /** The socket of a line of the table of `proto`, from its fields 1 to 3: the local and the remote address and the
    * state, with the addresses converted through `ips`. The line is scanned by hand and the other fields are not cut
    * out, as a busy host has many sockets.
    */
  private def socket(line: String, proto: Proto, ips: mutable.HashMap[String, String]): Option[Conn] =
    val n = line.length
    var i = 0
    var field = 0
    var local, remote, st: String = null
    while field < 4 && i < n do
      while i < n && line.charAt(i).isWhitespace do i += 1
      val start = i
      while i < n && !line.charAt(i).isWhitespace do i += 1
      if i > start then
        field match
          case 1 => local = line.substring(start, i)
          case 2 => remote = line.substring(start, i)
          case 3 => st = line.substring(start, i)
          case _ => ()
        field += 1
    if st == null then None
    else
      for
        l <- sockAddr(local, proto, ips)
        r <- sockAddr(remote, proto, ips)
        code <- fixedHex(st, 2)
      yield Conn(proto, l, r, stateName(code, proto).getOrElse(st.toUpperCase))

  /** `ADDR:PORT` with the address in the kernel's hex of the protocol's family and a 4-digit hex port. */
  private def sockAddr(s: String, proto: Proto, ips: mutable.HashMap[String, String]): Option[SockAddr] =
    val colon = s.indexOf(':')
    if colon < 0 || s.indexOf(':', colon + 1) >= 0 then None
    else
      val addr = s.substring(0, colon)
      for
        ip <- ipText(addr, proto, ips)
        p <- fixedHex(s.substring(colon + 1), 4)
      yield SockAddr(ip, p)

  /** The text of the kernel's hex `addr`, kept in `ips` once converted. */
  private def ipText(addr: String, proto: Proto, ips: mutable.HashMap[String, String]): Option[String] =
    ips
      .get(addr)
      .orElse:
        val ip = if proto.isV6 then ipv6(addr) else ipv4(addr).map(_.format)
        ip.foreach(ips(addr) = _)
        ip

  /** The eight 16-bit groups in lower-case hex without leading zeros, the longest run of at least two zero groups (the
    * first of equals) as `::`.
    */
  private def formatIpv6(groups: Array[Int]): String =
    if (groups(0) | groups(1) | groups(2) | groups(3) | groups(4)) == 0 && groups(5) == 0xffff then
      "::ffff:" + Ipv4(groups(6) << 16 | groups(7)).format
    else
      var runStart = -1
      var runLength = 1
      var i = 0
      while i < groups.length do
        val start = i
        while i < groups.length && groups(i) == 0 do i += 1
        if i - start > runLength then
          runStart = start
          runLength = i - start
        if i == start then i += 1
      val out = new java.lang.StringBuilder(39)
      i = 0
      while i < groups.length do
        if i == runStart then
          out.append("::")
          i += runLength
        else
          if i > 0 && i != runStart + runLength then out.append(':')
          out.append(Integer.toHexString(groups(i)))
          i += 1
      out.toString

  /** Exactly `digits` hex digits, no prefix. */
  private def fixedHex(s: String, digits: Int): Option[Int] =
    if s.length == digits then hexFrom(s, 0) else None

  /** The 1 to 8 hex digits of `s` from index `from` on as 32 bits, in a plain loop without an `Option` per digit. */
  private def hexFrom(s: String, from: Int): Option[Int] =
    val count = s.length - from
    if count < 1 || count > 8 then None
    else
      var n = 0L
      var i = from
      while i < s.length && n >= 0 do
        val d = hexDigit(s.charAt(i))
        n = if d < 0 then -1L else n << 4 | d
        i += 1
      Option.when(n >= 0)(n.toInt)

  /** The value of an ASCII hex digit, or -1. */
  private def hexDigit(c: Char): Int =
    if c >= '0' && c <= '9' then c - '0'
    else if c >= 'a' && c <= 'f' then c - 'a' + 10
    else if c >= 'A' && c <= 'F' then c - 'A' + 10
    else -1
