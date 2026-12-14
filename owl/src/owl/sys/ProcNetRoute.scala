// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import owl.net.{Cidr, Ipv4}

/** A line of `/proc/net/route`; `flags` holds the kernel's `RTF_*` bits. */
final case class Route(iface: String, dest: Ipv4, gateway: Ipv4, mask: Ipv4, flags: Int, metric: Int = 0):
  def isUp: Boolean = (flags & Route.Up) != 0

  /** True for a default route (destination and mask 0.0.0.0). */
  def isDefault: Boolean = dest.bits == 0 && mask.bits == 0

  /** True for a route to a directly connected subnet: no gateway and a non-zero mask. */
  def isConnected: Boolean = gateway.bits == 0 && mask.bits != 0

object Route:
  /** `RTF_UP`: the route is usable. */
  val Up = 0x1

/** Parses `/proc/net/route`, whose addresses are little-endian hex. */
object ProcNetRoute:
  private val Zero = Ipv4(0)

  /** The routes in table order; the header and malformed lines are skipped. */
  def parse(text: String): Vector[Route] =
    ProcNet.rows(text).flatMap {
      case Vector(iface, dest, gateway, flags, _, _, metric, mask, _*) =>
        for
          d <- ProcNet.ipv4(dest)
          g <- ProcNet.ipv4(gateway)
          f <- ProcNet.hex32(flags)
          m <- metric.toIntOption
          k <- ProcNet.ipv4(mask)
        yield Route(iface, d, g, k, f, m)
      case _ => None
    }

  /** The usable default route with the lowest metric; the first of equals. */
  def defaultRoute(routes: Vector[Route]): Option[Route] =
    routes.filter(r => r.isUp && r.isDefault).minByOption(_.metric)

  /** The subnet `iface` is connected to. With several, the largest one that holds `gateway`, else the first. */
  def connectedSubnet(routes: Vector[Route], iface: String, gateway: Ipv4 = Zero): Option[Cidr] =
    val subnets = routes
      .filter(r => r.iface == iface && r.isUp && r.isConnected)
      .flatMap(r => Cidr.withMask(r.dest, r.mask).toOption)
    subnets.filter(c => gateway != Zero && c.contains(gateway)).minByOption(_.prefix).orElse(subnets.headOption)

  /** The primary interface, the one of the [[defaultRoute]], and its [[connectedSubnet]]. */
  def primarySubnet(routes: Vector[Route]): Option[(String, Cidr)] =
    for
      default <- defaultRoute(routes)
      subnet <- connectedSubnet(routes, default.iface, default.gateway)
    yield (default.iface, subnet)
