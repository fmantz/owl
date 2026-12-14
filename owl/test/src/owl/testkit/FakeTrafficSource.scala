// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import owl.net.TrafficSource
import owl.sys.Proto

/** A [[TrafficSource]] that returns fixed table texts; all default to the `proc/net_*` fixtures. A table missing from
  * `tables` can't be read.
  */
final case class FakeTrafficSource(
    devText: Either[String, String] = Right(Fixtures.read("proc/net_dev")),
    tables: Map[Proto, Either[String, String]] = FakeTrafficSource.fixtureTables
) extends TrafficSource:
  def dev(): Either[String, String] = devText

  def sockets(p: Proto): Either[String, String] = tables.getOrElse(p, Left(s"cannot read ${p.table}"))

object FakeTrafficSource:
  /** The `proc/net_tcp`, `net_tcp6`, `net_udp` and `net_udp6` fixtures. */
  def fixtureTables: Map[Proto, Either[String, String]] =
    Proto.values.map(p => p -> Right(Fixtures.read(s"proc/net_${p.table}"))).toMap

  /** A `/proc/net/tcp` text with a socket in LISTEN for each `(address in kernel hex, port)`, e.g. `("0100007F", 8080)`
    * for 127.0.0.1:8080.
    */
  def tcpTable(listening: (String, Int)*): String =
    val header = "  sl  local_address rem_address   st tx_queue rx_queue tr tm->when retrnsmt   uid  timeout inode"
    val rows = listening.zipWithIndex.map { case ((addr, port), i) =>
      s"   $i: $addr:${"%04X".format(port)} 00000000:0000 0A 00000000:00000000 00:00000000 00000000  1000        0 " +
        s"${1000 + i} 1 0000000000000000 100 0 0 10 0"
    }
    (header +: rows).mkString("", "\n", "\n")

  /** A source with only a TCP table, which has `listening` sockets as in [[tcpTable]]. */
  def tcp(listening: (String, Int)*): FakeTrafficSource =
    FakeTrafficSource(tables = Map(Proto.Tcp -> Right(tcpTable(listening*))))
