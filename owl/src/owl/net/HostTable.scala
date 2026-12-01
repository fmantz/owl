// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import scala.collection.Searching
import scala.collection.immutable.TreeMap

import owl.sys.ArpEntry
import owl.util.Text

/** A live host as a scan reports it: `openPorts` ascending, `mac` from the ARP cache. */
final case class HostInfo(ip: Ipv4, hostname: Option[String], mac: Option[String], openPorts: Vector[Int])

/** The hosts a scan found, one per IP, merged from its [[ScanMsg.HostFound]] updates. `macs` are the ARP cache's MACs
  * seen so far. `ipWidth`, `hasMac` and `nameWidths` (the number of hostnames per display width) are kept up to date
  * per merged host, so the host list's columns need no pass over all hosts.
  */
final case class HostTable private (
    hosts: TreeMap[Ipv4, HostInfo],
    macs: Map[Ipv4, String],
    ipWidth: Int,
    hasMac: Boolean,
    nameWidths: TreeMap[Int, Int]
):
  /** The hosts sorted by numeric IP, so 10.0.0.9 comes before 10.0.0.10. */
  lazy val rows: Vector[HostInfo] = hosts.valuesIterator.toVector

  def size: Int = hosts.size

  def isEmpty: Boolean = hosts.isEmpty

  def get(ip: Ipv4): Option[HostInfo] = hosts.get(ip)

  /** The host at `index` in [[rows]], found in O(log n) without building them. */
  def at(index: Int): Option[HostInfo] =
    Option.when(index >= 0 && index < size)(hosts.drop(index).head._2)

  /** The index of `ip` in [[rows]], if it is in the table, found in O(log n). */
  def indexOf(ip: Ipv4): Option[Int] = Option.when(hosts.contains(ip))(hosts.rangeUntil(ip).size)

  /** The hosts in [[rows]] from `index` on. */
  def from(index: Int): Iterator[HostInfo] = hosts.drop(index).valuesIterator

  /** The display width of the longest hostname, 0 without any. */
  def nameWidth: Int = nameWidths.lastOption.fold(0)(_._1)

  /** Adds what `info` tells about its host. Its open ports join the known ones; its hostname and MAC replace the known
    * ones only where it has them. A host without a MAC gets the one from the ARP cache, if [[withArp]] saw it.
    */
  def merge(info: HostInfo): HostTable =
    val old = hosts.get(info.ip)
    val merged = old match
      case None    => info.copy(openPorts = info.openPorts.distinct.sorted)
      case Some(o) =>
        HostInfo(
          info.ip,
          info.hostname.orElse(o.hostname),
          info.mac.orElse(o.mac),
          withPorts(o.openPorts, info.openPorts)
        )
    val host = merged.copy(mac = merged.mac.orElse(macs.get(info.ip)))
    val before = old.flatMap(_.hostname)
    val names =
      if before == host.hostname then nameWidths
      else
        val removed = before.fold(nameWidths)(count(nameWidths, _, -1))
        host.hostname.fold(removed)(count(removed, _, 1))
    copy(
      hosts = hosts.updated(info.ip, host),
      ipWidth = ipWidth.max(Text.width(info.ip.format)),
      hasMac = hasMac || host.mac.isDefined,
      nameWidths = names
    )

  /** Sets the MACs of the ARP cache `entries` on the hosts, and keeps them for hosts merged later. Entries without a
    * host add none.
    */
  def withArp(entries: Seq[ArpEntry]): HostTable =
    val updated = entries.foldLeft(hosts) { (acc, e) =>
      acc.get(e.ip).fold(acc)(h => acc.updated(e.ip, h.copy(mac = Some(e.mac))))
    }
    copy(
      hosts = updated,
      macs = macs ++ entries.map(e => e.ip -> e.mac),
      hasMac = hasMac || entries.exists(e => hosts.contains(e.ip))
    )

  /** The ascending `ports` with `more` added. Only the known ports from the first new one on are sorted again, so the
    * few ports a scan reports at a time, about in ascending order, join many known ones in about O(k log p). Without
    * new ports, as in a host's last message, `ports` itself is kept, so what is cached by its identity stays valid.
    */
  private def withPorts(ports: Vector[Int], more: Vector[Int]): Vector[Int] =
    val added = more.filterNot(p => ports.search(p).isInstanceOf[Searching.Found])
    if added.isEmpty then ports
    else
      val from = ports.search(added.min).insertionPoint
      ports.take(from) ++ (ports.drop(from) ++ added).distinct.sorted

  /** `counts` with `by` more hostnames as wide as `name`. */
  private def count(counts: TreeMap[Int, Int], name: String, by: Int): TreeMap[Int, Int] =
    val w = Text.width(Text.sanitize(name))
    val n = counts.getOrElse(w, 0) + by
    if n > 0 then counts.updated(w, n) else counts.removed(w)

object HostTable:
  val empty: HostTable = HostTable(TreeMap.empty, Map.empty, 0, false, TreeMap.empty)

  /** The table of `infos`, merged in order. */
  def of(infos: Seq[HostInfo]): HostTable = infos.foldLeft(empty)(_.merge(_))
