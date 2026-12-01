// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import java.nio.charset.StandardCharsets
import java.nio.file.{AccessDeniedException, FileSystemException, Files, NoSuchFileException}

import scala.util.Using
import scala.util.control.NonFatal

import owl.sys.{ProcNetFibTrie, ProcNetRoute}

/** The kernel's network tables as the Network feature reads them. Nothing here throws. */
trait NetSource:
  /** The text of `/proc/net/arp`, the ARP cache. */
  def arpTable(): Either[String, String]

  /** The text of `/proc/net/route`, the IPv4 routing table. */
  def routeTable(): Either[String, String]

  /** `read` applied to the lines of `/proc/net/fib_trie`, the routing tables as a trie, which hold this machine's own
    * addresses. The lines are read as `read` consumes them, and only while it runs, as the file can be huge.
    */
  def fibTrie[A](read: Iterator[String] => A): Either[String, A]

object NetSource:
  /** The primary interface and its subnet (see [[ProcNetRoute.primarySubnet]]), checked with [[Cidr.scannable]]. */
  def detectSubnet(src: NetSource): Either[String, (String, Cidr)] =
    for
      (iface, subnet) <- primarySubnet(src)
      checked <- Cidr.scannable(subnet).left.map(err => s"$iface: $err")
    yield (iface, checked)

  /** This machine's own address on the primary interface, the one of the default route: the first non-loopback address
    * of [[ProcNetFibTrie.localAddresses]] inside the interface's subnet, which need not be [[Cidr.scannable]]. Without
    * one, as on a cloud VM with a `/32` address and an on-link gateway, the first one outside the connected subnets of
    * the other interfaces.
    */
  def ownAddress(src: NetSource): Either[String, Ipv4] =
    for
      text <- src.routeTable()
      routes = ProcNetRoute.parse(text)
      default <- ProcNetRoute.defaultRoute(routes).toRight("no default route, so no subnet to scan")
      subnet = ProcNetRoute.connectedSubnet(routes, default.iface, default.gateway)
      others = routes
        .filter(r => r.iface != default.iface && r.isConnected)
        .flatMap(r => Cidr.withMask(r.dest, r.mask).toOption)
      found <- src.fibTrie(lines => pickOwn(ProcNetFibTrie.localAddresses(lines), subnet, others))
      own <- found.toRight(s"no local address${subnet.fold("")(c => s" in $c")} on ${default.iface}")
    yield own

  /** The first of `addrs` inside `subnet`, else the first outside all of `others`; loopback addresses never. */
  private def pickOwn(addrs: Iterator[Ipv4], subnet: Option[Cidr], others: Vector[Cidr]): Option[Ipv4] =
    val candidates = addrs.filterNot(_.isLoopback)
    def onPrimary(ip: Ipv4) = !others.exists(_.contains(ip))
    subnet match
      case None    => candidates.find(onPrimary)
      case Some(c) =>
        var fallback = Option.empty[Ipv4]
        candidates
          .find { ip =>
            if fallback.isEmpty && onPrimary(ip) then fallback = Some(ip)
            c.contains(ip)
          }
          .orElse(fallback)

  /** The primary interface and its subnet, unchecked. */
  private def primarySubnet(src: NetSource): Either[String, (String, Cidr)] =
    for
      text <- src.routeTable()
      routes = ProcNetRoute.parse(text)
      default <- ProcNetRoute.defaultRoute(routes).toRight("no default route, so no subnet to scan")
      subnet <- ProcNetRoute
        .connectedSubnet(routes, default.iface, default.gateway)
        .toRight(s"no connected subnet on ${default.iface}")
    yield (default.iface, subnet)

/** The real tables, read from `dir` (normally `/proc/net`). */
final class ProcNetSource(dir: os.Path = os.root / "proc" / "net") extends NetSource:
  def arpTable(): Either[String, String] = ProcNetSource.read(dir / "arp")

  def routeTable(): Either[String, String] = ProcNetSource.read(dir / "route")

  def fibTrie[A](read: Iterator[String] => A): Either[String, A] = ProcNetSource.readLines(dir / "fib_trie")(read)

object ProcNetSource:
  /** The text of the file at `path`, or a Left such as `cannot read /proc/net/arp: Permission denied`. */
  def read(path: os.Path): Either[String, String] =
    try Right(os.read(path))
    catch case NonFatal(e) => Left(s"cannot read $path: ${reason(e)}")

  /** `read` applied to the lines of the file at `path`, read one by one as `read` consumes them; a Left as [[read]]. */
  def readLines[A](path: os.Path)(read: Iterator[String] => A): Either[String, A] =
    try
      Using.resource(Files.newBufferedReader(path.toNIO, StandardCharsets.UTF_8)): in =>
        Right(read(Iterator.continually(in.readLine()).takeWhile(_ != null)))
    catch case NonFatal(e) => Left(s"cannot read $path: ${reason(e)}")

  private def reason(e: Throwable): String = e match
    case _: NoSuchFileException                             => "No such file or directory"
    case _: AccessDeniedException                           => "Permission denied"
    case e: FileSystemException if e.getReason != null      => e.getReason
    case e if e.getMessage != null && e.getMessage.nonEmpty => e.getMessage
    case e                                                  => e.toString
