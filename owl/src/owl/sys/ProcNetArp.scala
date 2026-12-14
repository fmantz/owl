// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import owl.net.Ipv4

/** A complete neighbour from the ARP cache; `mac` is lower case, e.g. `aa:bb:cc:00:11:22`. */
final case class ArpEntry(ip: Ipv4, mac: String, device: String)

/** A read of the ARP cache: its complete `entries`, and the `unresolved` IPs, whose MAC the kernel has asked for on the
  * link without getting an answer (flags `0x0`).
  */
final case class ArpCache(entries: Vector[ArpEntry], unresolved: Set[Ipv4] = Set.empty)

/** Parses `/proc/net/arp`. */
object ProcNetArp:
  private val NoMac = "00:00:00:00:00:00"

  /** The complete entries in table order. The header, incomplete entries (flags `0x0` or an all-zero MAC) and malformed
    * lines are skipped.
    */
  def parse(text: String): Vector[ArpEntry] = parseCache(text).entries

  /** The complete entries in table order, as [[parse]] gives them, and the IPs of the entries with flags `0x0`. */
  def parseCache(text: String): ArpCache =
    val rows = ProcNet.rows(text).flatMap {
      case Vector(ip, _, flags, mac, _, device, _*) =>
        for
          addr <- Ipv4.parse(ip).toOption
          f <- ProcNet.hex32(flags)
        yield (addr, f, mac.toLowerCase, device)
      case _ => None
    }
    ArpCache(
      rows.collect { case (addr, f, hw, device) if f != 0 && hw != NoMac => ArpEntry(addr, hw, device) },
      rows.collect { case (addr, 0, _, _) => addr }.toSet
    )
