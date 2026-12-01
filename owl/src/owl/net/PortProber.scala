// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import scala.util.control.NonFatal

import owl.sys.Posix

/** The outcome of one TCP connect. */
enum ProbeResult:
  /** The host accepted the connection. */
  case Open

  /** The host answered with a reset: it is alive, but nothing listens on the port. */
  case Refused

  /** No answer within the timeout: no host there, or a firewall drops the packets. */
  case Timeout

  /** Any other failure, e.g. no route to the host. */
  case Error(msg: String)

  /** True if the host answered, which proves it is alive. */
  def isAlive: Boolean = this == Open || this == Refused

/** Tries TCP connects; called from many threads at once. */
trait PortProber:
  /** Connects to `ip:port`, waiting at most `timeoutMs` milliseconds. Never throws. */
  def probe(ip: Ipv4, port: Int, timeoutMs: Int): ProbeResult

/** Probes with a TCP socket of its own, which is closed again in every case; see [[Posix.tcpConnect]] for why it is no
  * `java.net.Socket`.
  */
object SocketProber extends PortProber:
  def probe(ip: Ipv4, port: Int, timeoutMs: Int): ProbeResult =
    try outcome(Posix.tcpConnect(ip.bits, port, timeoutMs.max(1)))
    catch case NonFatal(e) => ProbeResult.Error(Option(e.getMessage).filter(_.nonEmpty).getOrElse(e.toString))

  /** The result of a connect that was made, or that failed with the error number on the left. */
  private[net] def outcome(result: Either[Int, Unit]): ProbeResult = result match
    case Right(())                               => ProbeResult.Open
    case Left(c) if c == Posix.ConnectionRefused => ProbeResult.Refused
    case Left(c) if c == Posix.TimedOut          => ProbeResult.Timeout
    case Left(c)                                 => ProbeResult.Error(Posix.errorText(c))
