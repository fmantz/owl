// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.sys.Posix

/** Looks up host names; called from many threads at once. */
trait Resolver:
  /** The name of `ip` by reverse DNS, or None if it has none. Never throws. */
  def reverse(ip: Ipv4): Option[String]

/** Resolves with the system resolver (`/etc/hosts`, DNS). */
object InetResolver extends Resolver:
  def reverse(ip: Ipv4): Option[String] =
    Posix.hostName(ip.bits).map(_.stripSuffix(".")).filter(name => name.nonEmpty && name != ip.format)
